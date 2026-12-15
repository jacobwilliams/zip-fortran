!> Zstandard decompression (RFC 8878).
!>
!> Streaming: compressed bytes are pulled from a `byte_source` and the
!> output is pushed to a `byte_sink` after every block, so memory use is
!> bounded by the frame's window (at most 128 MiB, the reference decoder's
!> default limit) plus one block. The output buffer grows with the output
!> actually produced, never from a size claimed in a header.
!>
!> Supported: any number of concatenated frames, skippable frames, raw, RLE
!> and compressed blocks, Huffman-coded literals (1 or 4 streams, new or
!> repeated tables), FSE-coded sequences (predefined, RLE, new or repeated
!> tables), and the optional XXH64 content checksum. Frames that need a
!> dictionary are reported as unsupported.
!>
!> Every input is validated: malformed tables, bit streams that are not
!> consumed exactly, literals or matches that overrun their block, and
!> offsets reaching before the start of the frame or the window all give
!> ZIP_ERR_FORMAT, never an out-of-bounds access.
!>
!> The structure follows the reference decoder (`zstd_decompress.c`,
!> `zstd_decompress_block.c`, `huf_decompress.c`; https://github.com/facebook/zstd,
!> BSD licence, Copyright (c) Meta Platforms, Inc. and affiliates).
module zip_zstd_decode
    use zip_kinds, only: int8, int16, int32, int64
    use zip_errors, only: zip_error, ZIP_ERR_FORMAT, ZIP_ERR_UNSUPPORTED, ZIP_ERR_CRC
    use zip_stream, only: byte_source, byte_sink
    use zip_xxhash64, only: xxh64_state
    use zip_fse, only: fse_dtable, fse_read_ncount, fse_build_dtable, fse_max_log
    use zip_zstd_tables
    implicit none
    private

    public :: zstd_decompress

    !> Input buffer: holds the largest block plus its header, with slack so
    !> 8-byte loads near the end of a bit stream stay inside the array.
    integer, parameter :: in_cap = 2 * zstd_block_max + 64
    !> Spare bytes after the output and literals buffers, for 8-byte copies
    !> that run past the end of what they copy.
    integer, parameter :: pad = 32
    !> First output buffer size; it grows as needed up to the window's needs.
    integer, parameter :: out_initial = 1048576
    !> True on little-endian machines, where 8 input bytes can be loaded at once.
    logical, parameter :: little_endian = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1
    !> Sizes of the dictionary ID field (by flag) and frame content size field (by flag 1..3).
    integer, parameter :: did_bytes(0:3) = [0, 1, 2, 4]
    integer, parameter :: fcs_bytes(1:3) = [2, 4, 8]
    !> Per sequence code kind (0 literal lengths, 1 offsets, 2 match lengths):
    !> largest code and largest accuracy log.
    integer, parameter :: kind_max_code(0:2) = [max_ll, max_of, max_ml]
    integer, parameter :: kind_max_log(0:2) = [ll_log_max, of_log_max, ml_log_max]

    !> One state of a sequence decoding table, packed into 8 bytes so that
    !> decoding a code touches one place in memory (as the reference's
    !> `ZSTD_seqSymbol`).
    type :: seq_entry
        integer(int32) :: base = 0       !! the value's base (0 for offsets)
        integer(int16) :: new_state = 0  !! base of the next state
        integer(int8) :: nbits = 0       !! bits read for the next state
        integer(int8) :: xbits = 0       !! the value's extra bits (offsets: the code)
    end type seq_entry

    !> Decoding table for one kind of sequence code (literal length, match
    !> length or offset).
    type :: seq_table
        integer :: table_log = -1                     !! -1: no table yet in this frame
        type(seq_entry) :: e(0:2**fse_max_log - 1)   !! the states
    end type seq_table

    !> Largest number of bits the fast sequence loop reads between two
    !> reloads of its 64-bit container: an offset's (at most 31) and a match
    !> length's (16) extra bits, or a literal length's extra bits (16) and
    !> the three state updates (9 + 9 + 8).
    integer, parameter :: seq_bits_first = 47, seq_bits_second = 42
    !> Bits a sequence can need in all: with this many unread, the fast loop
    !> never reads before the stream's start.
    integer, parameter :: seq_bits_max = 31 + 16 + 16 + 9 + 9 + 8

contains

    !> Decompress every Zstandard frame in `source` into `sink`.
    subroutine zstd_decompress(source, sink, err, total_out)
        class(byte_source), intent(inout) :: source  !! compressed data: zero or more frames
        class(byte_sink), intent(inout) :: sink  !! receives the decompressed data
        type(zip_error), intent(inout) :: err  !! set on failure
        integer(int64), intent(out), optional :: total_out  !! number of bytes written to sink

        integer(int8), allocatable :: inbuf(:), out(:), lits(:)
        integer :: in_pos, in_len
        logical :: in_eof, failed
        integer :: op, flushed, fstart     ! output position, flushed up to, first retained byte of the frame
        integer :: out_cap_max             ! largest the output buffer may grow for this frame
        integer(int64) :: window_size, fcs, frame_total, total
        integer :: block_cap               ! largest block of this frame
        logical :: has_fcs, has_checksum
        type(xxh64_state) :: xxh
        ! entropy state, kept between the blocks of a frame
        type(seq_table) :: ll_t, of_t, ml_t
        integer(int8) :: hsym(0:2**huf_max_bits_decode - 1)
        integer :: hnb(0:2**huf_max_bits_decode - 1)
        integer :: hlog                    ! Huffman table log, 0 if none yet in this frame
        integer :: hx2(0:2**huf_max_bits_decode - 1)  ! two-symbol decoding table (when hx2_used)
        logical :: hx2_used                ! decode 4-stream literals with hx2
        integer(int64) :: rep(3)
        integer :: nlit

        allocate(inbuf(in_cap + 16), lits(zstd_block_max + pad))
        inbuf = 0
        lits = 0
        in_pos = 1
        in_len = 0
        in_eof = .false.
        failed = .false.
        total = 0
        op = 0
        do
            if (.not. have(1)) exit       ! no more frames
            call frame()
            if (failed .or. .not. err%ok()) exit
        end do
        if (present(total_out)) total_out = total

    contains

        !> Record a decoding error (only the first one is kept).
        subroutine fail(message, code)
            character(len=*), intent(in) :: message  !! what is wrong with the data
            integer, intent(in), optional :: code  !! error code (default ZIP_ERR_FORMAT)
            failed = .true.
            if (.not. err%ok()) return
            if (present(code)) then
                call err%set(code, 'zstd data: '//message)
            else
                call err%set(ZIP_ERR_FORMAT, 'invalid zstd data: '//message)
            end if
        end subroutine fail

        ! --------------------------------------------------------------
        ! input
        ! --------------------------------------------------------------

        !> True if at least n bytes are buffered at inbuf(in_pos:), reading
        !> more input as needed (n <= in_cap).
        logical function have(n)
            integer, intent(in) :: n  !! number of bytes needed
            integer :: k, got
            if (in_len - in_pos + 1 >= n) then
                have = .true.
                return
            end if
            if (in_pos > 1) then
                k = in_len - in_pos + 1
                if (k > 0) inbuf(1:k) = inbuf(in_pos:in_len)
                in_len = k
                in_pos = 1
            end if
            do while (in_len < n .and. .not. in_eof)
                call source%read(inbuf(in_len + 1:in_cap), got, err)
                if (.not. err%ok()) then
                    failed = .true.
                    exit
                end if
                if (got == 0) in_eof = .true.
                in_len = in_len + got
            end do
            have = in_len - in_pos + 1 >= n
        end function have

        !> Unsigned byte at inbuf(i).
        integer function ub(i)
            integer, intent(in) :: i  !! index into inbuf
            ub = iand(int(inbuf(i)), 255)
        end function ub

        !> Little-endian value of the n <= 4 bytes at inbuf(i).
        integer(int64) function le(i, n)
            integer, intent(in) :: i  !! index of the first byte
            integer, intent(in) :: n  !! number of bytes
            integer :: k
            le = 0
            do k = n - 1, 0, -1
                le = ior(shiftl(le, 8), int(ub(i + k), int64))
            end do
        end function le

        !> The 8 bytes at inbuf(i) as a little-endian integer.
        integer(int64) function load64(i)
            integer, intent(in) :: i  !! index of the first byte
            load64 = load_le64(inbuf, i)
        end function load64

        ! --------------------------------------------------------------
        ! output
        ! --------------------------------------------------------------

        !> Make room for one more block: grow the output buffer, or slide
        !> the retained history down to its start.
        subroutine reserve()
            integer(int8), allocatable :: tmp(:)
            integer :: need, cap, keep, k
            need = op + block_cap + pad
            if (need <= size(out)) return
            if (size(out) < out_cap_max) then
                cap = int(min(int(out_cap_max, int64), max(int(need, int64), 2 * size(out, kind=int64))))
                allocate(tmp(0:cap - 1))
                if (op > 0) tmp(0:op - 1) = out(0:op - 1)
                call move_alloc(tmp, out)
                if (op + block_cap + pad <= size(out)) return
            end if
            ! Keep the last window_size bytes of the frame (all flushed already).
            keep = int(min(int(op - fstart, int64), window_size))
            do k = 0, keep - 1
                out(k) = out(op - keep + k)
            end do
            fstart = max(0, fstart - (op - keep))
            op = keep
            flushed = op
        end subroutine reserve

        !> Send the output not yet written to the sink.
        subroutine flush()
            if (op == flushed) return
            if (has_checksum) call xxh%update(out(flushed:op - 1))
            call sink%put(out(flushed:op - 1), err)
            if (.not. err%ok()) failed = .true.
            frame_total = frame_total + (op - flushed)
            total = total + (op - flushed)
            flushed = op
        end subroutine flush

        ! --------------------------------------------------------------
        ! frames
        ! --------------------------------------------------------------

        !> Decode one frame (or skip one skippable frame).
        subroutine frame()
            integer(int64) :: magic, skip
            integer :: fhd, fcs_flag, did_flag, hsize, p, wd, k, btype, bsize
            integer(int64) :: dict_id, wbase
            logical :: single, last

            if (.not. have(4)) then
                call fail('truncated frame header')
                return
            end if
            magic = le(in_pos, 4)
            in_pos = in_pos + 4
            if (iand(magic, not(15_int64)) == zstd_skippable_magic) then
                if (.not. have(4)) then
                    call fail('truncated skippable frame')
                    return
                end if
                skip = le(in_pos, 4)
                in_pos = in_pos + 4
                do while (skip > 0)
                    if (.not. have(1)) then
                        call fail('truncated skippable frame')
                        return
                    end if
                    k = int(min(skip, int(in_len - in_pos + 1, int64)))
                    in_pos = in_pos + k
                    skip = skip - k
                end do
                return
            end if
            if (magic /= zstd_magic) then
                call fail('bad magic number')
                return
            end if

            ! Frame header.
            if (.not. have(1)) then
                call fail('truncated frame header')
                return
            end if
            fhd = ub(in_pos)
            fcs_flag = shiftr(fhd, 6)
            single = btest(fhd, 5)
            has_checksum = btest(fhd, 2)
            did_flag = iand(fhd, 3)
            if (btest(fhd, 3)) then
                call fail('reserved frame header bit is set')
                return
            end if
            hsize = 1 + merge(0, 1, single) + did_bytes(did_flag)
            if (fcs_flag == 0) then
                hsize = hsize + merge(1, 0, single)
            else
                hsize = hsize + fcs_bytes(fcs_flag)
            end if
            if (.not. have(hsize)) then
                call fail('truncated frame header')
                return
            end if
            p = in_pos + 1
            window_size = 0
            if (.not. single) then
                wd = ub(p)
                p = p + 1
                wbase = shiftl(1_int64, zstd_window_log_min + shiftr(wd, 3))
                window_size = wbase + (wbase / 8) * iand(wd, 7)
            end if
            dict_id = 0
            if (did_flag > 0) then
                k = did_bytes(did_flag)
                dict_id = le(p, k)
                p = p + k
            end if
            has_fcs = fcs_flag > 0 .or. single
            fcs = 0
            select case (fcs_flag)
            case (0)
                if (single) fcs = ub(p)
            case (1)
                fcs = le(p, 2) + 256
            case (2)
                fcs = le(p, 4)
            case (3)
                fcs = ior(le(p, 4), shiftl(le(p + 4, 4), 32))
                if (fcs < 0) then
                    call fail('frame content size too large')
                    return
                end if
            end select
            in_pos = in_pos + hsize
            if (single) window_size = fcs
            if (dict_id /= 0) then
                call err%set(ZIP_ERR_UNSUPPORTED, 'zstd frame needs a dictionary')
                failed = .true.
                return
            end if
            if (window_size > shiftl(1_int64, zstd_window_log_max)) then
                call err%set(ZIP_ERR_UNSUPPORTED, 'zstd window is larger than 128 MiB')
                failed = .true.
                return
            end if

            ! Per-frame state.
            block_cap = int(min(window_size, int(zstd_block_max, int64)))
            if (has_fcs) then
                out_cap_max = int(min(fcs, window_size + max(window_size, 4194304_int64))) + block_cap + pad
            else
                out_cap_max = int(window_size + max(window_size, 4194304_int64)) + block_cap + pad
            end if
            if (.not. allocated(out)) then
                allocate(out(0:min(out_initial, out_cap_max) - 1))
            else if (size(out) > out_cap_max) then
                deallocate(out)
                allocate(out(0:out_cap_max - 1))
            end if
            op = 0
            flushed = 0
            fstart = 0
            frame_total = 0
            if (has_checksum) call xxh%reset()
            ll_t%table_log = -1
            of_t%table_log = -1
            ml_t%table_log = -1
            hlog = 0
            hx2_used = .false.
            rep = [1_int64, 4_int64, 8_int64]

            ! Blocks.
            do
                if (.not. have(3)) then
                    call fail('truncated block header')
                    return
                end if
                k = int(le(in_pos, 3))
                in_pos = in_pos + 3
                last = btest(k, 0)
                btype = iand(shiftr(k, 1), 3)
                bsize = shiftr(k, 3)
                if (bsize > block_cap) then
                    call fail('block larger than the maximum block size')
                    return
                end if
                call reserve()
                select case (btype)
                case (block_raw)
                    if (.not. have(bsize)) then
                        call fail('truncated raw block')
                        return
                    end if
                    out(op:op + bsize - 1) = inbuf(in_pos:in_pos + bsize - 1)
                    in_pos = in_pos + bsize
                    op = op + bsize
                case (block_rle)
                    if (.not. have(1)) then
                        call fail('truncated RLE block')
                        return
                    end if
                    out(op:op + bsize - 1) = inbuf(in_pos)
                    in_pos = in_pos + 1
                    op = op + bsize
                case (block_compressed)
                    if (.not. have(bsize)) then
                        call fail('truncated compressed block')
                        return
                    end if
                    call compressed_block(in_pos, bsize)
                    in_pos = in_pos + bsize
                case default
                    call fail('reserved block type')
                end select
                if (failed) return
                call flush()
                if (failed) return
                if (has_fcs .and. frame_total > fcs) then
                    call fail('frame is longer than its declared content size')
                    return
                end if
                if (last) exit
            end do
            if (has_fcs .and. frame_total /= fcs) then
                call fail('frame is shorter than its declared content size')
                return
            end if
            if (has_checksum) then
                if (.not. have(4)) then
                    call fail('truncated content checksum')
                    return
                end if
                if (le(in_pos, 4) /= iand(xxh%digest(), int(z'FFFFFFFF', int64))) then
                    call fail('content checksum mismatch', ZIP_ERR_CRC)
                    return
                end if
                in_pos = in_pos + 4
            end if
        end subroutine frame

        ! --------------------------------------------------------------
        ! compressed blocks
        ! --------------------------------------------------------------

        !> Decode a compressed block held in inbuf(p0:p0+n-1).
        subroutine compressed_block(p0, n)
            integer, intent(in) :: p0  !! index of the block's first byte
            integer, intent(in) :: n  !! size of the block content
            integer :: used
            call literals_section(p0, n, used)
            if (failed) return
            call sequences_section(p0 + used, n - used)
        end subroutine compressed_block

        !> Decode the literals section into lits(1:nlit); `used` is its size.
        subroutine literals_section(p0, n, used)
            integer, intent(in) :: p0  !! index of the section's first byte
            integer, intent(in) :: n  !! bytes available in the block
            integer, intent(out) :: used  !! size of the literals section
            integer :: ltype, sf, lhsize, csize, hdr_used
            integer(int64) :: h
            logical :: one_stream

            used = 0
            nlit = 0
            if (n < 1) then
                call fail('empty compressed block')
                return
            end if
            ltype = iand(ub(p0), 3)
            sf = iand(shiftr(ub(p0), 2), 3)
            select case (ltype)
            case (set_basic, set_rle)
                select case (sf)
                case (0, 2)
                    lhsize = 1
                    nlit = shiftr(ub(p0), 3)
                case (1)
                    lhsize = 2
                    if (n < 2) then
                        call fail('truncated literals header')
                        return
                    end if
                    nlit = int(shiftr(le(p0, 2), 4))
                case default
                    lhsize = 3
                    if (n < 3) then
                        call fail('truncated literals header')
                        return
                    end if
                    nlit = int(shiftr(le(p0, 3), 4))
                end select
                if (nlit > block_cap) then
                    call fail('too many literals')
                    return
                end if
                if (ltype == set_basic) then
                    if (lhsize + nlit > n) then
                        call fail('truncated raw literals')
                        return
                    end if
                    lits(1:nlit) = inbuf(p0 + lhsize:p0 + lhsize + nlit - 1)
                    used = lhsize + nlit
                else
                    if (lhsize + 1 > n) then
                        call fail('truncated RLE literals')
                        return
                    end if
                    lits(1:nlit) = inbuf(p0 + lhsize)
                    used = lhsize + 1
                end if
            case default   ! compressed or treeless (repeat)
                if (n < 5) then
                    call fail('truncated literals header')
                    return
                end if
                h = le(p0, 4)
                one_stream = sf == 0
                select case (sf)
                case (0, 1)
                    lhsize = 3
                    nlit = int(iand(shiftr(h, 4), 1023_int64))
                    csize = int(iand(shiftr(h, 14), 1023_int64))
                case (2)
                    lhsize = 4
                    nlit = int(iand(shiftr(h, 4), 16383_int64))
                    csize = int(shiftr(h, 18))
                case default
                    lhsize = 5
                    nlit = int(iand(shiftr(h, 4), 262143_int64))
                    csize = int(shiftr(h, 22)) + shiftl(ub(p0 + 4), 10)
                end select
                if (nlit > block_cap) then
                    call fail('too many literals')
                    return
                end if
                if (.not. one_stream .and. nlit < min_literals_4_streams) then
                    call fail('too few literals for 4 streams')
                    return
                end if
                if (lhsize + csize > n) then
                    call fail('truncated compressed literals')
                    return
                end if
                hdr_used = 0
                if (ltype == set_compressed) then
                    call read_huffman_table(p0 + lhsize, csize, hdr_used)
                    if (failed) return
                    ! As the reference, the choice of decoder is made with
                    ! the table and kept for blocks that repeat it.
                    hx2_used = huf_select_x2(nlit, csize)
                    if (hx2_used) call huf_build_x2(hsym, hnb, hlog, hx2)
                else if (hlog == 0) then
                    call fail('repeated Huffman table without a previous one')
                    return
                end if
                if (one_stream) then
                    call huf_stream(p0 + lhsize + hdr_used, csize - hdr_used, 0, nlit)
                else
                    call huf_4_streams(p0 + lhsize + hdr_used, csize - hdr_used)
                end if
                used = lhsize + csize
            end select
            lits(nlit + 1:nlit + pad) = 0
        end subroutine literals_section

        !> Read a Huffman tree description at inbuf(p0:p0+n-1) and build the
        !> decoding table (hsym, hnb, hlog). `used` is its size.
        subroutine read_huffman_table(p0, n, used)
            integer, intent(in) :: p0  !! index of the description's first byte
            integer, intent(in) :: n  !! bytes available
            integer, intent(out) :: used  !! size of the description
            integer :: weights(0:huf_max_symbol), rank_count(0:huf_max_bits_decode)
            integer :: rank_start(0:huf_max_bits_decode + 1)
            integer :: hdr, nw, k, wtotal, tl, rest, w, s, length, nb, i
            integer(int8) :: sym8

            used = 0
            hdr = ub(p0)
            weights = 0
            if (hdr >= 128) then
                ! Weights stored directly, 4 bits each.
                nw = hdr - 127
                used = 1 + (nw + 1) / 2
                if (used > n) then
                    call fail('truncated Huffman weights')
                    return
                end if
                do k = 0, nw - 1
                    if (mod(k, 2) == 0) then
                        weights(k) = shiftr(ub(p0 + 1 + k / 2), 4)
                    else
                        weights(k) = iand(ub(p0 + 1 + k / 2), 15)
                    end if
                end do
            else
                used = 1 + hdr
                if (used > n .or. hdr == 0) then
                    call fail('truncated Huffman weights')
                    return
                end if
                call fse_weights(p0 + 1, hdr, weights, nw)
                if (failed) return
            end if
            ! The last weight is implied: it brings the total to a power of 2.
            rank_count = 0
            wtotal = 0
            do k = 0, nw - 1
                if (weights(k) > huf_max_bits_decode) then
                    call fail('Huffman weight too large')
                    return
                end if
                rank_count(weights(k)) = rank_count(weights(k)) + 1
                if (weights(k) > 0) wtotal = wtotal + 2**(weights(k) - 1)
            end do
            if (wtotal == 0) then
                call fail('Huffman weights are all zero')
                return
            end if
            tl = highbit(wtotal) + 1
            if (tl > huf_max_bits_decode) then
                call fail('Huffman code too long')
                return
            end if
            rest = 2**tl - wtotal
            if (rest /= 2**highbit(rest)) then
                call fail('Huffman weights do not sum to a power of 2')
                return
            end if
            weights(nw) = highbit(rest) + 1
            rank_count(weights(nw)) = rank_count(weights(nw)) + 1
            if (rank_count(1) < 2 .or. mod(rank_count(1), 2) /= 0) then
                call fail('invalid Huffman tree')
                return
            end if
            ! Codes of weight 1 (longest) first, then 2, ..., symbols in order.
            rank_start(1) = 0
            do w = 1, tl
                rank_start(w + 1) = rank_start(w) + rank_count(w) * 2**(w - 1)
            end do
            do s = 0, nw
                w = weights(s)
                if (w == 0) cycle
                length = 2**(w - 1)
                nb = tl + 1 - w
                sym8 = int(s - shiftl(shiftr(s, 7), 8), int8)
                do i = rank_start(w), rank_start(w) + length - 1
                    hsym(i) = sym8
                    hnb(i) = nb
                end do
                rank_start(w) = rank_start(w) + length
            end do
            hlog = tl
        end subroutine read_huffman_table

        !> Decode FSE-compressed Huffman weights at inbuf(p0:p0+n-1): two
        !> interleaved states share one table and decoding stops when the
        !> bit stream is overrun (FSE_decompress_usingDTable).
        subroutine fse_weights(p0, n, weights, nw)
            integer, intent(in) :: p0  !! index of the first byte
            integer, intent(in) :: n  !! size in bytes
            integer, intent(out) :: weights(0:)  !! the decoded weights
            integer, intent(out) :: nw  !! number of weights decoded
            type(fse_dtable) :: dt
            integer :: norm(0:15), max_sym, tl, hb, s1, s2, bitpos, sp, sn
            logical :: ok, over

            nw = 0
            max_sym = 15
            call fse_read_ncount(inbuf, p0, n, huf_weights_log_max, norm, max_sym, tl, hb, ok)
            if (ok) call fse_build_dtable(norm, max_sym, tl, dt, ok)
            if (.not. ok) then
                call fail('invalid Huffman weight table')
                return
            end if
            sp = p0 + hb
            sn = n - hb
            call stream_start(sp, sn, bitpos)
            if (failed) return
            over = .false.
            s1 = bits(sp, bitpos, tl, over)
            s2 = bits(sp, bitpos, tl, over)
            if (over) then
                call fail('truncated Huffman weights')
                return
            end if
            do
                if (nw > huf_max_symbol - 2) then
                    call fail('too many Huffman weights')
                    return
                end if
                weights(nw) = dt%symbol(s1)
                nw = nw + 1
                s1 = dt%new_state(s1) + bits(sp, bitpos, dt%nbits(s1), over)
                if (over) then
                    weights(nw) = dt%symbol(s2)
                    nw = nw + 1
                    exit
                end if
                if (nw > huf_max_symbol - 2) then
                    call fail('too many Huffman weights')
                    return
                end if
                weights(nw) = dt%symbol(s2)
                nw = nw + 1
                s2 = dt%new_state(s2) + bits(sp, bitpos, dt%nbits(s2), over)
                if (over) then
                    weights(nw) = dt%symbol(s1)
                    nw = nw + 1
                    exit
                end if
            end do
        end subroutine fse_weights

        !> Start a backward bit stream in inbuf(p0:p0+n-1): `bitpos` is the
        !> number of bits before the end-of-stream marker (the highest set
        !> bit of the last byte).
        subroutine stream_start(p0, n, bitpos)
            integer, intent(in) :: p0  !! index of the stream's first byte
            integer, intent(in) :: n  !! size in bytes
            integer, intent(out) :: bitpos  !! bits available
            bitpos = 0
            if (n < 1) then
                call fail('empty bit stream')
                return
            end if
            if (inbuf(p0 + n - 1) == 0) then
                call fail('bit stream has no end marker')
                return
            end if
            bitpos = 8 * (n - 1) + highbit(ub(p0 + n - 1))
        end subroutine stream_start

        !> Read the next k bits (k <= 31) of the backward stream starting at
        !> inbuf(p0); see read_bits.
        integer function bits(p0, bitpos, k, over)
            integer, intent(in) :: p0  !! index of the stream's first byte
            integer, intent(inout) :: bitpos  !! bits still unread
            integer, intent(in) :: k  !! number of bits
            logical, intent(inout) :: over  !! set if the stream is overrun
            bits = read_bits(inbuf, p0, bitpos, k, over)
        end function bits

        !> Decode `cnt` literals from the Huffman stream inbuf(p0:p0+n-1)
        !> into lits(d0+1:d0+cnt); the stream must be used up exactly.
        subroutine huf_stream(p0, n, d0, cnt)
            integer, intent(in) :: p0  !! index of the stream's first byte
            integer, intent(in) :: n  !! size in bytes
            integer, intent(in) :: d0  !! literals already in lits before this stream
            integer, intent(in) :: cnt  !! number of literals to decode
            integer :: bitpos
            character(len=:), allocatable :: msg
            call stream_start(p0, n, bitpos)
            if (failed) return
            call huf_decode(inbuf, p0, bitpos, hsym, hnb, hlog, lits, d0, cnt, msg)
            if (allocated(msg)) call fail(msg)
        end subroutine huf_stream

        !> Decode nlit literals from four Huffman streams at inbuf(p0:p0+n-1).
        subroutine huf_4_streams(p0, n)
            integer, intent(in) :: p0  !! index of the jump table
            integer, intent(in) :: n  !! size of jump table and streams
            integer :: sz(4), ps(4), bp(4), ds(4), cnts(4), seg, k
            character(len=:), allocatable :: msg
            if (n < 10) then
                call fail('truncated Huffman streams')
                return
            end if
            sz(1) = int(le(p0, 2))
            sz(2) = int(le(p0 + 2, 2))
            sz(3) = int(le(p0 + 4, 2))
            sz(4) = n - 6 - sz(1) - sz(2) - sz(3)
            if (any(sz < 1)) then
                call fail('invalid Huffman jump table')
                return
            end if
            seg = (nlit + 3) / 4
            ps(1) = p0 + 6
            do k = 1, 4
                if (k > 1) ps(k) = ps(k - 1) + sz(k - 1)
                call stream_start(ps(k), sz(k), bp(k))
                if (failed) return
                ds(k) = (k - 1) * seg
                cnts(k) = seg
            end do
            cnts(4) = nlit - 3 * seg
            if (hx2_used) then
                call huf_decode_4x2(inbuf, ps, bp, hsym, hnb, hx2, hlog, lits, ds, cnts, msg)
            else
                call huf_decode_4(inbuf, ps, bp, hsym, hnb, hlog, lits, ds, cnts, msg)
            end if
            if (allocated(msg)) call fail(msg)
        end subroutine huf_4_streams

        !> Decode the sequences section at inbuf(p0:p0+n-1) and execute the
        !> sequences, writing the block's output.
        subroutine sequences_section(p0, n)
            integer, intent(in) :: p0  !! index of the section's first byte
            integer, intent(in) :: n  !! size of the section
            integer :: nseq, p, modes, bitpos, used, block_end
            character(len=:), allocatable :: msg

            if (n < 1) then
                call fail('missing sequences section')
                return
            end if
            p = p0
            nseq = ub(p)
            if (nseq < 128) then
                p = p + 1
            else if (nseq < 255) then
                if (n < 2) then
                    call fail('truncated sequences header')
                    return
                end if
                nseq = shiftl(nseq - 128, 8) + ub(p + 1)
                p = p + 2
            else
                if (n < 3) then
                    call fail('truncated sequences header')
                    return
                end if
                nseq = int(le(p + 1, 2)) + 32512
                p = p + 3
            end if
            block_end = op + block_cap
            if (nseq == 0) then
                if (p /= p0 + n) then
                    call fail('data after an empty sequences section')
                    return
                end if
                call copy_literals(1, nlit, block_end)
                return
            end if
            if (p >= p0 + n) then
                call fail('truncated sequences header')
                return
            end if
            modes = ub(p)
            p = p + 1
            if (iand(modes, 3) /= 0) then
                call fail('reserved sequence mode bits are set')
                return
            end if
            call seq_table_for(ll_t, shiftr(modes, 6), p, p0 + n - p, 0, used)
            if (failed) return
            p = p + used
            call seq_table_for(of_t, iand(shiftr(modes, 4), 3), p, p0 + n - p, 1, used)
            if (failed) return
            p = p + used
            call seq_table_for(ml_t, iand(shiftr(modes, 2), 3), p, p0 + n - p, 2, used)
            if (failed) return
            p = p + used

            ! The bit stream fills the rest of the block.
            call stream_start(p, p0 + n - p, bitpos)
            if (failed) return
            call execute_sequences(inbuf, p, bitpos, nseq, ll_t, of_t, ml_t, lits, nlit, &
                                   out, op, fstart, window_size, block_end, rep, msg)
            if (allocated(msg)) call fail(msg)
        end subroutine sequences_section

        !> Set up `t` for one sequence code kind from its mode, reading a
        !> table description at inbuf(p:p+n-1) if there is one.
        subroutine seq_table_for(t, mode, p, n, kind, used)
            type(seq_table), intent(inout) :: t  !! the table
            integer, intent(in) :: mode  !! set_basic, set_rle, set_compressed or set_repeat
            integer, intent(in) :: p  !! index of the description
            integer, intent(in) :: n  !! bytes available
            integer, intent(in) :: kind  !! 0 literal lengths, 1 offsets, 2 match lengths
            integer, intent(out) :: used  !! bytes used
            integer :: norm(0:max_ml), max_sym, tl, max_log, sym
            logical :: ok
            used = 0
            select case (mode)
            case (set_basic)
                select case (kind)
                case (0)
                    call build_seq_table(t, ll_default_norm, max_ll, ll_default_log, kind, ok)
                case (1)
                    call build_seq_table(t, of_default_norm, of_default_max, of_default_log, kind, ok)
                case default
                    call build_seq_table(t, ml_default_norm, max_ml, ml_default_log, kind, ok)
                end select
            case (set_rle)
                if (n < 1) then
                    call fail('truncated RLE sequence table')
                    return
                end if
                sym = ub(p)
                used = 1
                if (sym > kind_max_code(kind)) then
                    call fail('RLE sequence code out of range')
                    return
                end if
                t%table_log = 0
                t%e(0)%nbits = 0
                t%e(0)%new_state = 0
                call set_value(t, 0, sym, kind)
                ok = .true.
            case (set_compressed)
                max_sym = kind_max_code(kind)
                max_log = kind_max_log(kind)
                call fse_read_ncount(inbuf, p, n, max_log, norm, max_sym, tl, used, ok)
                if (ok) call build_seq_table(t, norm, max_sym, tl, kind, ok)
            case default
                ok = t%table_log >= 0
                if (.not. ok) then
                    call fail('repeated sequence table without a previous one')
                    return
                end if
            end select
            if (.not. ok) call fail('invalid sequence table')
        end subroutine seq_table_for

        !> Copy cnt literals starting at lits(first) to the output.
        subroutine copy_literals(first, cnt, block_end)
            integer, intent(in) :: first  !! index of the first literal
            integer, intent(in) :: cnt  !! number of literals
            integer, intent(in) :: block_end  !! the block may not write past here
            integer :: k
            integer(int8) :: b8(8)
            if (cnt <= 0) return
            if (op + cnt > block_end) then
                call fail('block output larger than the maximum block size')
                return
            end if
            do k = 0, cnt - 1, 8
                b8 = lits(first + k:first + k + 7)
                out(op + k:op + k + 7) = b8
            end do
            op = op + cnt
        end subroutine copy_literals

    end subroutine zstd_decompress

    !> Decode the sequences of a block from the backward bit stream at
    !> inbuf(p0:), whose unread bits are the lowest `bitpos`, and execute
    !> them: each copies literals from `lits`, then a match from earlier
    !> output, to out(op:). The block's remaining literals follow.
    !>
    !> While enough bits remain, 8 bytes are loaded into a container that
    !> serves several fields (two loads per sequence at most); the last
    !> sequences of the stream read field by field with `read_bits`, which
    !> detects an overrun. Copies move 8 bytes at a time and may write up
    !> to 7 bytes past their end, into the next copy's place or the
    !> buffer's padding. (Module level, with contiguous arrays, so that the
    !> compiler keeps it all in registers.)
    subroutine execute_sequences(inbuf, p0, bitpos, nseq, ll_t, of_t, ml_t, lits, nlit, &
                                 out, op, fstart, window_size, block_end, rep, msg)
        integer(int8), intent(in), contiguous :: inbuf(:)  !! the input buffer (8 bytes of padding after the stream)
        integer, intent(in) :: p0  !! index of the bit stream's first byte
        integer, intent(inout) :: bitpos  !! bits of the stream still unread
        integer, intent(in) :: nseq  !! number of sequences (at least 1)
        type(seq_table), intent(in) :: ll_t, of_t, ml_t  !! literal length, offset and match length tables
        integer(int8), intent(in), contiguous :: lits(:)  !! the block's literals (with padding)
        integer, intent(in) :: nlit  !! number of literals
        integer(int8), intent(inout), contiguous :: out(0:)  !! the output buffer (with padding)
        integer, intent(inout) :: op  !! output position
        integer, intent(in) :: fstart  !! first retained byte of the frame
        integer(int64), intent(in) :: window_size  !! the frame's window size
        integer, intent(in) :: block_end  !! the block may not write past here
        integer(int64), intent(inout) :: rep(3)  !! repeat offsets
        character(len=:), allocatable, intent(out) :: msg  !! allocated on error
        integer :: i, k, b, avail, lls, ofs, mls, ll, ml, ofc, nb, lpos, d, dd, first, s
        integer(int64) :: v, ofv, off, r1, r2, r3
        integer(int8) :: b8(8), b16(16)
        logical :: over

        over = .false.
        r1 = rep(1)
        r2 = rep(2)
        r3 = rep(3)
        lls = read_bits(inbuf, p0, bitpos, ll_t%table_log, over)
        ofs = read_bits(inbuf, p0, bitpos, of_t%table_log, over)
        mls = read_bits(inbuf, p0, bitpos, ml_t%table_log, over)
        lpos = 0
        do i = 1, nseq
            if (bitpos >= seq_bits_max + 56) then
                ! Fast path: the container holds the 64 bits from byte b of
                ! the stream, of which the lowest `avail` (56 to 63) are unread.
                b = shiftr(bitpos - 56, 3)
                v = load_le64(inbuf, p0 + b)
                avail = bitpos - 8 * b
                ofc = int(of_t%e(ofs)%xbits)
                avail = avail - ofc
                ofv = shiftl(1_int64, ofc) + iand(shiftr(v, avail), shiftl(1_int64, ofc) - 1)
                nb = int(ml_t%e(mls)%xbits)
                avail = avail - nb
                ml = ml_t%e(mls)%base + int(iand(shiftr(v, avail), shiftl(1_int64, nb) - 1))
                if (avail < seq_bits_second) then
                    bitpos = 8 * b + avail
                    b = shiftr(bitpos - 56, 3)
                    v = load_le64(inbuf, p0 + b)
                    avail = bitpos - 8 * b
                end if
                nb = int(ll_t%e(lls)%xbits)
                avail = avail - nb
                ll = ll_t%e(lls)%base + int(iand(shiftr(v, avail), shiftl(1_int64, nb) - 1))
                if (i < nseq) then
                    nb = int(ll_t%e(lls)%nbits)
                    avail = avail - nb
                    lls = ll_t%e(lls)%new_state + int(iand(shiftr(v, avail), shiftl(1_int64, nb) - 1))
                    nb = int(ml_t%e(mls)%nbits)
                    avail = avail - nb
                    mls = ml_t%e(mls)%new_state + int(iand(shiftr(v, avail), shiftl(1_int64, nb) - 1))
                    nb = int(of_t%e(ofs)%nbits)
                    avail = avail - nb
                    ofs = of_t%e(ofs)%new_state + int(iand(shiftr(v, avail), shiftl(1_int64, nb) - 1))
                end if
                bitpos = 8 * b + avail
            else
                ! Near the start of the stream: field by field, checked.
                ofc = int(of_t%e(ofs)%xbits)
                ofv = shiftl(1_int64, ofc) + read_bits(inbuf, p0, bitpos, ofc, over)
                ml = ml_t%e(mls)%base + read_bits(inbuf, p0, bitpos, int(ml_t%e(mls)%xbits), over)
                ll = ll_t%e(lls)%base + read_bits(inbuf, p0, bitpos, int(ll_t%e(lls)%xbits), over)
                if (i < nseq) then
                    lls = ll_t%e(lls)%new_state + read_bits(inbuf, p0, bitpos, int(ll_t%e(lls)%nbits), over)
                    mls = ml_t%e(mls)%new_state + read_bits(inbuf, p0, bitpos, int(ml_t%e(mls)%nbits), over)
                    ofs = of_t%e(ofs)%new_state + read_bits(inbuf, p0, bitpos, int(of_t%e(ofs)%nbits), over)
                end if
                if (over) then
                    msg = 'sequence bit stream overrun'
                    return
                end if
            end if

            ! Repeat offsets (RFC 8878, 3.1.2.5).
            if (ofv > 3) then
                off = ofv - 3
                r3 = r2
                r2 = r1
                r1 = off
            else
                if (ll == 0) ofv = ofv + 1
                select case (int(ofv))
                case (1)
                    off = r1
                case (2)
                    off = r2
                    r2 = r1
                    r1 = off
                case (3)
                    off = r3
                    r3 = r2
                    r2 = r1
                    r1 = off
                case default
                    off = r1 - 1
                    if (off == 0) then
                        msg = 'repeat offset of zero'
                        return
                    end if
                    r3 = r2
                    r2 = r1
                    r1 = off
                end select
            end if

            ! Execute: literals, then the match.
            if (ll > nlit - lpos) then
                msg = 'sequence uses more literals than the block has'
                return
            end if
            if (op + ll + ml > block_end) then
                msg = 'block output larger than the maximum block size'
                return
            end if
            ! 16 bytes at once, almost always all of them (lits and out
            ! have room past their ends).
            b16 = lits(lpos + 1:lpos + 16)
            out(op:op + 15) = b16
            do k = 16, ll - 1, 16
                b16 = lits(lpos + 1 + k:lpos + 16 + k)
                out(op + k:op + k + 15) = b16
            end do
            op = op + ll
            lpos = lpos + ll
            if (off > op - fstart .or. off > window_size) then
                msg = 'offset reaches before the start of the window'
                return
            end if
            d = int(off)
            s = op
            if (d >= 16) then
                ! With d >= 16 (or 8, below) every byte read was written
                ! before, even when the ranges overlap.
                do k = 0, ml - 1, 16
                    b16 = out(s - d + k:s - d + k + 15)
                    out(s + k:s + k + 15) = b16
                end do
            else if (d >= 8) then
                do k = 0, ml - 1, 8
                    b8 = out(s - d + k:s - d + k + 7)
                    out(s + k:s + k + 7) = b8
                end do
            else
                ! Short distance: byte by byte until the distance dd (the
                ! first multiple of d that is at least 8) reaches only bytes
                ! already written, then 8 at a time from dd back.
                dd = d * ((7 + d) / d)
                first = min(ml, dd - d)
                do k = 0, first - 1
                    out(s + k) = out(s + k - d)
                end do
                do k = first, ml - 1, 8
                    b8 = out(s + k - dd:s + k - dd + 7)
                    out(s + k:s + k + 7) = b8
                end do
            end if
            op = op + ml
        end do
        rep = [r1, r2, r3]
        if (bitpos /= 0) then
            msg = 'sequence bit stream not fully used'
            return
        end if
        ! The literals after the last sequence.
        ll = nlit - lpos
        if (op + ll > block_end) then
            msg = 'block output larger than the maximum block size'
            return
        end if
        do k = 0, ll - 1, 16
            b16 = lits(lpos + 1 + k:lpos + 16 + k)
            out(op + k:op + k + 15) = b16
        end do
        op = op + ll
    end subroutine execute_sequences

    !> Decode `cnt` literals from the backward Huffman stream at inbuf(p0:),
    !> whose unread bits are the lowest `bitpos`, into lits(d0+1:d0+cnt);
    !> the stream must then be used up exactly. Each 8-byte load serves
    !> several symbols while enough bits remain; the last ones are read one
    !> at a time, checked against the start of the stream.
    subroutine huf_decode(inbuf, p0, bitpos, hsym, hnb, hlog, lits, d0, cnt, msg)
        integer(int8), intent(in), contiguous :: inbuf(:)  !! the input buffer (8 bytes of padding after the stream)
        integer, intent(in) :: p0  !! index of the stream's first byte
        integer, intent(inout) :: bitpos  !! bits of the stream still unread
        integer(int8), intent(in), contiguous :: hsym(0:)  !! decoding table: symbol of each hlog-bit prefix
        integer, intent(in), contiguous :: hnb(0:)  !! decoding table: its code length
        integer, intent(in) :: hlog  !! table log (longest code)
        integer(int8), intent(inout), contiguous :: lits(:)  !! receives the literals
        integer, intent(in) :: d0  !! literals already in lits before these
        integer, intent(in) :: cnt  !! number of literals to decode
        character(len=:), allocatable, intent(out) :: msg  !! allocated on error
        integer :: k, b, avail, idx, nb
        integer(int64) :: v, mask
        mask = shiftl(1_int64, hlog) - 1
        k = 0
        do while (k < cnt)
            if (bitpos >= 57) then
                ! One 8-byte load serves several symbols.
                b = shiftr(bitpos - 57, 3)
                v = load_le64(inbuf, p0 + b)
                avail = bitpos - 8 * b
                do while (avail >= hlog .and. k < cnt)
                    idx = int(iand(shiftr(v, avail - hlog), mask))
                    k = k + 1
                    lits(d0 + k) = hsym(idx)
                    avail = avail - hnb(idx)
                end do
                bitpos = 8 * b + avail
            else
                if (bitpos >= hlog) then
                    idx = int(iand(shiftr(load_le64(inbuf, p0 + shiftr(bitpos - hlog, 3)), iand(bitpos - hlog, 7)), mask))
                else
                    idx = int(shiftl(iand(load_le64(inbuf, p0), shiftl(1_int64, bitpos) - 1), hlog - bitpos))
                end if
                nb = hnb(idx)
                if (nb > bitpos) then
                    msg = 'Huffman stream overrun'
                    return
                end if
                k = k + 1
                lits(d0 + k) = hsym(idx)
                bitpos = bitpos - nb
            end if
        end do
        if (bitpos /= 0) msg = 'Huffman stream not fully used'
    end subroutine huf_decode

    !> Decode the four Huffman streams of a literals section: stream s
    !> starts at inbuf(p(s)), has bitpos(s) unread bits and fills
    !> lits(d(s)+1:d(s)+cnt(s)) (cnt(4) is the smallest count). While every
    !> stream has at least 57 bits left, the four are decoded in turns of
    !> five symbols (four if codes may have 12 bits), so that the processor
    !> can work on them in parallel; huf_decode then finishes each one.
    subroutine huf_decode_4(inbuf, p, bitpos, hsym, hnb, hlog, lits, d, cnt, msg)
        integer(int8), intent(in), contiguous :: inbuf(:)  !! the input buffer (8 bytes of padding after the streams)
        integer, intent(in) :: p(4)  !! index of each stream's first byte
        integer, intent(inout) :: bitpos(4)  !! bits of each stream still unread
        integer(int8), intent(in), contiguous :: hsym(0:)  !! decoding table: symbol of each hlog-bit prefix
        integer, intent(in), contiguous :: hnb(0:)  !! decoding table: its code length
        integer, intent(in) :: hlog  !! table log (longest code, at most 12)
        integer(int8), intent(inout), contiguous :: lits(:)  !! receives the literals
        integer, intent(in) :: d(4)  !! where each stream's literals start in lits (minus one)
        integer, intent(in) :: cnt(4)  !! number of literals in each stream
        character(len=:), allocatable, intent(out) :: msg  !! allocated on error
        integer :: k, s, b1, b2, b3, b4, ns, i, q1, q2, q3, q4, a1, a2, a3, a4, i1, i2, i3, i4
        integer :: d1, d2, d3, d4, rs, n1, n2, n3, n4
        integer(int64) :: v1, v2, v3, v4
        ! Five codes of at most 11 bits fit in the 57 bits of one load.
        ns = merge(5, 4, hlog <= 11)
        rs = 64 - hlog
        b1 = bitpos(1)
        b2 = bitpos(2)
        b3 = bitpos(3)
        b4 = bitpos(4)
        d1 = d(1)
        d2 = d(2)
        d3 = d(3)
        d4 = d(4)
        k = 0
        ! The four streams advance together in one loop body, each in its
        ! own container, so that their table lookups overlap. A container
        ! holds the unread bits at its top: the next code is its top hlog
        ! bits, and shifting it left by the code's length consumes it.
        do while (k + ns <= cnt(4) .and. min(b1, b2, b3, b4) >= 57)
            q1 = shiftr(b1 - 57, 3)
            q2 = shiftr(b2 - 57, 3)
            q3 = shiftr(b3 - 57, 3)
            q4 = shiftr(b4 - 57, 3)
            v1 = load_le64(inbuf, p(1) + q1)
            v2 = load_le64(inbuf, p(2) + q2)
            v3 = load_le64(inbuf, p(3) + q3)
            v4 = load_le64(inbuf, p(4) + q4)
            a1 = b1 - 8 * q1
            a2 = b2 - 8 * q2
            a3 = b3 - 8 * q3
            a4 = b4 - 8 * q4
            v1 = shiftl(v1, 64 - a1)
            v2 = shiftl(v2, 64 - a2)
            v3 = shiftl(v3, 64 - a3)
            v4 = shiftl(v4, 64 - a4)
            do i = 1, ns
                i1 = int(shiftr(v1, rs))
                i2 = int(shiftr(v2, rs))
                i3 = int(shiftr(v3, rs))
                i4 = int(shiftr(v4, rs))
                lits(d1 + k + i) = hsym(i1)
                lits(d2 + k + i) = hsym(i2)
                lits(d3 + k + i) = hsym(i3)
                lits(d4 + k + i) = hsym(i4)
                n1 = hnb(i1)
                n2 = hnb(i2)
                n3 = hnb(i3)
                n4 = hnb(i4)
                v1 = shiftl(v1, n1)
                v2 = shiftl(v2, n2)
                v3 = shiftl(v3, n3)
                v4 = shiftl(v4, n4)
                a1 = a1 - n1
                a2 = a2 - n2
                a3 = a3 - n3
                a4 = a4 - n4
            end do
            b1 = 8 * q1 + a1
            b2 = 8 * q2 + a2
            b3 = 8 * q3 + a3
            b4 = 8 * q4 + a4
            k = k + ns
        end do
        bitpos = [b1, b2, b3, b4]
        do s = 1, 4
            call huf_decode(inbuf, p(s), bitpos(s), hsym, hnb, hlog, lits, d(s) + k, cnt(s) - k, msg)
            if (allocated(msg)) return
        end do
    end subroutine huf_decode_4

    !> Whether a literals section of `nlit` literals in `csize` bytes
    !> decodes faster with the two-symbol table, from the reference's
    !> timings (HUF_selectDecoder): building that table costs more, and
    !> it pays when codes are short.
    pure logical function huf_select_x2(nlit, csize)
        integer, intent(in) :: nlit  !! number of literals (1 .. 128 Ki)
        integer, intent(in) :: csize  !! compressed size of the literals
        !> Per compression ratio class q: table build time, and time per 256
        !> symbols, of the one-symbol (1) and two-symbol (2) decoders.
        integer, parameter :: table1(0:15) = [0, 0, 150, 170, 177, 197, 221, 256, 359, 582, 688, 825, 976, &
                                              1180, 1377, 1412]
        integer, parameter :: per256_1(0:15) = [0, 0, 216, 205, 199, 194, 192, 189, 188, 187, 187, 186, 185, &
                                                186, 185, 185]
        integer, parameter :: table2(0:15) = [1, 1, 381, 514, 539, 644, 735, 881, 1167, 1570, 1712, 1965, 2131, &
                                              2070, 1731, 1695]
        integer, parameter :: per256_2(0:15) = [1, 1, 119, 112, 110, 107, 107, 106, 109, 114, 122, 136, 150, &
                                                175, 202, 202]
        integer :: q, n256, t1, t2
        q = 15
        if (csize < nlit) q = 16 * csize / nlit
        n256 = shiftr(nlit, 8)
        t1 = table1(q) + per256_1(q) * n256
        t2 = table2(q) + per256_2(q) * n256
        ! A small advantage to the smaller table (less cache eviction).
        t2 = t2 + shiftr(t2, 5)
        huf_select_x2 = t2 < t1
    end function huf_select_x2

    !> Build the two-symbol decoding table from the one-symbol table: entry
    !> idx holds the symbol coded by the leading bits of idx and, when its
    !> code is short enough that the next code also fits in hlog bits, the
    !> following symbol too (the reference's HUF_readDTableX2, with a table
    !> of the same size as the one-symbol table). Each entry packs the
    !> first symbol (bits 0-7), the second (8-15), the bits used (16-23)
    !> and the number of symbols, 1 or 2 (24-25).
    pure subroutine huf_build_x2(hsym, hnb, hlog, hx2)
        integer(int8), intent(in) :: hsym(0:)  !! one-symbol table: symbols
        integer, intent(in) :: hnb(0:)  !! one-symbol table: code lengths
        integer, intent(in) :: hlog  !! table log
        integer, intent(out) :: hx2(0:)  !! the two-symbol table
        integer :: idx, mask, n1, n2, t2
        mask = 2**hlog - 1
        do idx = 0, mask
            n1 = hnb(idx)
            ! The bits after the first code, with zeros for those not known.
            t2 = iand(shiftl(idx, n1), mask)
            n2 = hnb(t2)
            if (n1 + n2 <= hlog) then
                hx2(idx) = iand(int(hsym(idx)), 255) + shiftl(iand(int(hsym(t2)), 255), 8) &
                           + shiftl(n1 + n2, 16) + shiftl(2, 24)
            else
                hx2(idx) = iand(int(hsym(idx)), 255) + shiftl(n1, 16) + shiftl(1, 24)
            end if
        end do
    end subroutine huf_build_x2

    !> As huf_decode_4, with the two-symbol table: each lookup decodes one
    !> or two symbols, so the streams advance unevenly. Turns run while every
    !> stream has room for two symbols per lookup, so that no stream writes
    !> into the next one's literals; huf_decode then finishes each stream.
    subroutine huf_decode_4x2(inbuf, p, bitpos, hsym, hnb, hx2, hlog, lits, d, cnt, msg)
        integer(int8), intent(in), contiguous :: inbuf(:)  !! the input buffer (8 bytes of padding after the streams)
        integer, intent(in) :: p(4)  !! index of each stream's first byte
        integer, intent(inout) :: bitpos(4)  !! bits of each stream still unread
        integer(int8), intent(in), contiguous :: hsym(0:)  !! one-symbol table: symbols
        integer, intent(in), contiguous :: hnb(0:)  !! one-symbol table: code lengths
        integer, intent(in), contiguous :: hx2(0:)  !! two-symbol table
        integer, intent(in) :: hlog  !! table log (longest code, at most 12)
        integer(int8), intent(inout), contiguous :: lits(:)  !! receives the literals
        integer, intent(in) :: d(4)  !! where each stream's literals start in lits (minus one)
        integer, intent(in) :: cnt(4)  !! number of literals in each stream
        character(len=:), allocatable, intent(out) :: msg  !! allocated on error
        integer :: s, b1, b2, b3, b4, k1, k2, k3, k4, ns, k(4), i, rs
        integer :: q1, q2, q3, q4, a1, a2, a3, a4, e1, e2, e3, e4, n1, n2, n3, n4, d1, d2, d3, d4
        integer(int64) :: v1, v2, v3, v4
        ns = merge(5, 4, hlog <= 11)
        rs = 64 - hlog
        b1 = bitpos(1)
        b2 = bitpos(2)
        b3 = bitpos(3)
        b4 = bitpos(4)
        d1 = d(1)
        d2 = d(2)
        d3 = d(3)
        d4 = d(4)
        k1 = 0
        k2 = 0
        k3 = 0
        k4 = 0
        ! As in huf_decode_4: one loop body for the four streams, with the
        ! unread bits at the top of each container.
        do while (min(b1, b2, b3, b4) >= 57 .and. &
                  min(cnt(1) - k1, cnt(2) - k2, cnt(3) - k3, cnt(4) - k4) >= 2 * ns)
            q1 = shiftr(b1 - 57, 3)
            q2 = shiftr(b2 - 57, 3)
            q3 = shiftr(b3 - 57, 3)
            q4 = shiftr(b4 - 57, 3)
            a1 = b1 - 8 * q1
            a2 = b2 - 8 * q2
            a3 = b3 - 8 * q3
            a4 = b4 - 8 * q4
            v1 = shiftl(load_le64(inbuf, p(1) + q1), 64 - a1)
            v2 = shiftl(load_le64(inbuf, p(2) + q2), 64 - a2)
            v3 = shiftl(load_le64(inbuf, p(3) + q3), 64 - a3)
            v4 = shiftl(load_le64(inbuf, p(4) + q4), 64 - a4)
            do i = 1, ns
                e1 = hx2(int(shiftr(v1, rs)))
                e2 = hx2(int(shiftr(v2, rs)))
                e3 = hx2(int(shiftr(v3, rs)))
                e4 = hx2(int(shiftr(v4, rs)))
                n1 = iand(shiftr(e1, 16), 255)
                n2 = iand(shiftr(e2, 16), 255)
                n3 = iand(shiftr(e3, 16), 255)
                n4 = iand(shiftr(e4, 16), 255)
                v1 = shiftl(v1, n1)
                v2 = shiftl(v2, n2)
                v3 = shiftl(v3, n3)
                v4 = shiftl(v4, n4)
                a1 = a1 - n1
                a2 = a2 - n2
                a3 = a3 - n3
                a4 = a4 - n4
                call put2(d1 + k1, e1)
                call put2(d2 + k2, e2)
                call put2(d3 + k3, e3)
                call put2(d4 + k4, e4)
                k1 = k1 + shiftr(e1, 24)
                k2 = k2 + shiftr(e2, 24)
                k3 = k3 + shiftr(e3, 24)
                k4 = k4 + shiftr(e4, 24)
            end do
            b1 = 8 * q1 + a1
            b2 = 8 * q2 + a2
            b3 = 8 * q3 + a3
            b4 = 8 * q4 + a4
        end do
        bitpos = [b1, b2, b3, b4]
        k = [k1, k2, k3, k4]
        do s = 1, 4
            call huf_decode(inbuf, p(s), bitpos(s), hsym, hnb, hlog, lits, d(s) + k(s), cnt(s) - k(s), msg)
            if (allocated(msg)) return
        end do
    contains
        !> Write the two symbols of table entry e to lits(j+1:j+2) (the
        !> second is overwritten next when the entry has only one).
        subroutine put2(j, e)
            integer, intent(in) :: j  !! literals before these
            integer, intent(in) :: e  !! the table entry
            integer :: c
            ! Bytes 0..255 as int8 values (two's complement).
            c = iand(e, 255)
            lits(j + 1) = int(c - shiftl(iand(c, 128), 1), int8)
            c = iand(shiftr(e, 8), 255)
            lits(j + 2) = int(c - shiftl(iand(c, 128), 1), int8)
        end subroutine put2
    end subroutine huf_decode_4x2

    !> The 8 bytes at buf(i) as a little-endian integer.
    pure integer(int64) function load_le64(buf, i)
        integer(int8), intent(in), contiguous :: buf(:)  !! the buffer
        integer, intent(in) :: i  !! index of the first byte
        integer(int8) :: b8(8)
        integer :: j
        if (little_endian) then
            ! Through a fixed-size array: `transfer` of the slice itself
            ! compiled to a memcpy call.
            b8 = buf(i:i + 7)
            load_le64 = transfer(b8, 0_int64)
        else
            load_le64 = 0
            do j = 7, 0, -1
                load_le64 = ior(shiftl(load_le64, 8), iand(int(buf(i + j), int64), 255_int64))
            end do
        end if
    end function load_le64

    !> Read the next k bits (k <= 31) of a backward bit stream starting at
    !> buf(p0), whose unread bits are the lowest `bitpos` bits from p0.
    !> Bits before the start read as zeros and set `over`. (Module level,
    !> so that the compiler can inline it in the sequence loop.)
    integer function read_bits(buf, p0, bitpos, k, over)
        integer(int8), intent(in), contiguous :: buf(:)  !! the input (8 bytes of padding after the stream)
        integer, intent(in) :: p0  !! index of the stream's first byte
        integer, intent(inout) :: bitpos  !! bits still unread
        integer, intent(in) :: k  !! number of bits
        logical, intent(inout) :: over  !! set if the stream is overrun
        integer(int8) :: b8(8)
        integer(int64) :: x
        integer :: q, i, j
        q = bitpos - k
        if (q >= 0) then
            i = p0 + shiftr(q, 3)
        else
            i = p0
        end if
        if (little_endian) then
            b8 = buf(i:i + 7)
            x = transfer(b8, 0_int64)
        else
            x = 0
            do j = 7, 0, -1
                x = ior(shiftl(x, 8), iand(int(buf(i + j), int64), 255_int64))
            end do
        end if
        if (q >= 0) then
            read_bits = int(iand(shiftr(x, iand(q, 7)), shiftl(1_int64, k) - 1))
        else
            if (bitpos > 0) then
                read_bits = int(shiftl(iand(x, shiftl(1_int64, bitpos) - 1), -q))
            else
                read_bits = 0
            end if
            over = .true.
        end if
        bitpos = q
    end function read_bits

    !> Build a sequence decoding table from a normalized distribution.
    pure subroutine build_seq_table(t, norm, max_symbol, table_log, kind, ok)
        type(seq_table), intent(inout) :: t  !! the table
        integer, intent(in) :: norm(0:)  !! normalized counts
        integer, intent(in) :: max_symbol  !! largest code
        integer, intent(in) :: table_log  !! accuracy log
        integer, intent(in) :: kind  !! 0 literal lengths, 1 offsets, 2 match lengths
        logical, intent(out) :: ok  !! false if the distribution is invalid
        type(fse_dtable) :: dt
        integer :: u
        call fse_build_dtable(norm, max_symbol, table_log, dt, ok)
        if (.not. ok) return
        t%table_log = table_log
        do u = 0, 2**table_log - 1
            t%e(u)%nbits = int(dt%nbits(u), int8)
            t%e(u)%new_state = int(dt%new_state(u), int16)
            call set_value(t, u, dt%symbol(u), kind)
        end do
    end subroutine build_seq_table

    !> Fill in the value base and extra bits of state u for code `sym`.
    !> Offsets store the code itself in xbits (the base is 2**code).
    pure subroutine set_value(t, u, sym, kind)
        type(seq_table), intent(inout) :: t  !! the table
        integer, intent(in) :: u  !! the state
        integer, intent(in) :: sym  !! the code
        integer, intent(in) :: kind  !! 0 literal lengths, 1 offsets, 2 match lengths
        select case (kind)
        case (0)
            t%e(u)%base = ll_base(sym)
            t%e(u)%xbits = int(ll_bits(sym), int8)
        case (1)
            t%e(u)%base = 0
            t%e(u)%xbits = int(sym, int8)
        case default
            t%e(u)%base = ml_base(sym)
            t%e(u)%xbits = int(ml_bits(sym), int8)
        end select
    end subroutine set_value

end module zip_zstd_decode
