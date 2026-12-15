!> Zstandard compression (RFC 8878).
!>
!> Streaming: input is pulled from a `byte_source` into a sliding window
!> and each block of up to 128 KiB is compressed and pushed to a
!> `byte_sink` as soon as it is done, so memory use is fixed by the level's
!> window and tables, whatever the size of the data.
!>
!> Full blocks may first be cut shorter where the data's statistics change
!> (`zip_zstd_split`, as the reference does). Each block's
!> sequences come from the level's match finder
!> (`zip_zstd_match`, `zip_zstd_opt`). Literals are Huffman-coded (one or
!> four streams, a new table or the previous block's), and literal lengths,
!> offsets and match lengths are FSE-coded with the predefined, an RLE, a
!> new or the previous table, whichever the reference's cost estimates
!> favour. A block that does not shrink enough is stored raw, or as RLE if
!> it is one repeated byte.
!>
!> Frames carry the content size when it is known, and optionally an XXH64
!> checksum. No dictionaries.
!>
!> Ported from the reference implementation (`zstd_compress.c`,
!> `zstd_compress_literals.c`, `zstd_compress_sequences.c`, `huf_compress.c`;
!> https://github.com/facebook/zstd, BSD licence,
!> Copyright (c) Meta Platforms, Inc. and affiliates).
module zip_zstd_encode
    use zip_kinds, only: int8, int32, int64
    use zip_errors, only: zip_error, ZIP_ERR_ARGUMENT
    use zip_stream, only: byte_source, byte_sink
    use zip_xxhash64, only: xxh64_state
    use zip_huffman, only: huffman_lengths
    use zip_fse, only: fse_ctable, fse_optimal_table_log, fse_normalize, fse_write_ncount, fse_build_ctable, &
                       fse_bit_cost, fse_ncount_bound
    use zip_zstd_tables
    use zip_zstd_match, only: zstd_params, zstd_level_params, zstd_max_level, seq_store, match_state, &
                              ms_init, ms_slide, ms_block, strat_fast, strat_lazy, strat_btopt, strat_btultra
    use zip_zstd_opt, only: opt_state, opt_block
    use zip_zstd_split, only: pre_split
    implicit none
    private

    public :: zstd_compress

    integer, parameter :: rep_none = 0, rep_check = 1   !! can a table be repeated?
    integer, parameter :: out_size = 65536              !! output buffer
    !> Most sequences a block can hold (every match is at least 3 bytes).
    integer, parameter :: max_seqs = 43691
    !> Room for one compressed block: never more than about 4 bytes per input byte.
    integer, parameter :: cbuf_size = 5 * zstd_block_max + 4096

    !> -log2(x/256) * 256, for costing distributions (the reference's
    !> kInverseProbabilityLog256).
    integer, parameter :: inv_log256(0:255) = [ &
        0, 2048, 1792, 1642, 1536, 1453, 1386, 1329, 1280, 1236, 1197, 1162, &
        1130, 1100, 1073, 1047, 1024, 1001, 980, 960, 941, 923, 906, 889, &
        874, 859, 844, 830, 817, 804, 791, 779, 768, 756, 745, 734, &
        724, 714, 704, 694, 685, 676, 667, 658, 650, 642, 633, 626, &
        618, 610, 603, 595, 588, 581, 574, 567, 561, 554, 548, 542, &
        535, 529, 523, 517, 512, 506, 500, 495, 489, 484, 478, 473, &
        468, 463, 458, 453, 448, 443, 438, 434, 429, 424, 420, 415, &
        411, 407, 402, 398, 394, 390, 386, 382, 377, 373, 370, 366, &
        362, 358, 354, 350, 347, 343, 339, 336, 332, 329, 325, 322, &
        318, 315, 311, 308, 305, 302, 298, 295, 292, 289, 286, 282, &
        279, 276, 273, 270, 267, 264, 261, 258, 256, 253, 250, 247, &
        244, 241, 239, 236, 233, 230, 228, 225, 222, 220, 217, 215, &
        212, 209, 207, 204, 202, 199, 197, 194, 192, 190, 187, 185, &
        182, 180, 178, 175, 173, 171, 168, 166, 164, 162, 159, 157, &
        155, 153, 151, 149, 146, 144, 142, 140, 138, 136, 134, 132, &
        130, 128, 126, 123, 121, 119, 117, 115, 114, 112, 110, 108, &
        106, 104, 102, 100, 98, 96, 94, 93, 91, 89, 87, 85, &
        83, 82, 80, 78, 76, 74, 73, 71, 69, 67, 66, 64, &
        62, 61, 59, 57, 55, 54, 52, 50, 49, 47, 46, 44, &
        42, 41, 39, 37, 36, 34, 33, 31, 30, 28, 26, 25, &
        23, 22, 20, 19, 17, 16, 14, 13, 11, 10, 8, 7, &
        5, 4, 2, 1]

    !> True on little-endian machines (the bit writer stores 8 bytes at once).
    logical, parameter :: little_endian = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1

    !> A bit stream being written: bits are appended above the ones before,
    !> and whole bytes go out little-endian (the decoder reads backwards).
    type :: bit_writer
        integer(int64) :: acc = 0  !! bits not yet written, oldest lowest
        integer :: cnt = 0         !! number of bits in acc (at most 63)
    end type bit_writer

    !> A Huffman code for literals.
    type :: huf_table
        logical :: valid = .false.          !! a table the decoder has (can be repeated)
        integer :: max_bits = 0             !! longest code
        integer :: nbits(0:255) = 0         !! code length per symbol (0: no code)
        integer :: code(0:255) = 0          !! code value per symbol
    end type huf_table

    !> Entropy tables the decoder will hold after a block.
    type :: entropy_tables
        type(huf_table) :: huf
        type(fse_ctable) :: ct(3)           !! 1 literal lengths, 2 offsets, 3 match lengths
        integer :: mode(3) = rep_none       !! whether each table may be repeated
    end type entropy_tables

contains

    !> Compress everything from `source` into one Zstandard frame in `sink`.
    !>
    !> If `content_size` is given it is written in the frame header (and the
    !> level's tables are sized for it); the source must then deliver exactly
    !> that many bytes. `checksum` adds the XXH64 content checksum.
    subroutine zstd_compress(source, sink, level, err, content_size, checksum)
        class(byte_source), intent(inout) :: source  !! uncompressed data
        class(byte_sink), intent(inout) :: sink  !! receives the compressed frame
        integer, intent(in) :: level  !! 1 (fastest) .. zstd_max_level (smallest)
        type(zip_error), intent(inout) :: err  !! set on failure
        integer(int64), intent(in), optional :: content_size  !! exact input size, if known
        logical, intent(in), optional :: checksum  !! add a content checksum (default .false.)

        type(zstd_params) :: p
        type(match_state) :: ms
        type(opt_state) :: os
        type(seq_store) :: ss
        type(entropy_tables) :: prev, next
        type(xxh64_state) :: xxh
        integer(int8), allocatable :: outbuf(:), cbuf(:)
        integer :: out_n, cn, pos, data_end, wsize, n, cap
        integer(int64) :: known, total_in, savings
        type(bit_writer) :: bw
        logical :: eof, last, with_checksum, first_block

        if (level < 1 .or. level > zstd_max_level) then
            call err%set(ZIP_ERR_ARGUMENT, 'zstd compression level must be 1..19')
            return
        end if
        known = -1
        if (present(content_size)) known = content_size
        with_checksum = .false.
        if (present(checksum)) with_checksum = checksum
        p = zstd_level_params(level, known)
        wsize = 2**p%window_log
        cap = wsize + max(wsize, 1048576) + zstd_block_max
        if (known >= 0) cap = int(min(int(cap, int64), known + 1))
        cap = max(cap, 1)
        call ms_init(ms, p, cap)
        allocate(ss%ll(max_seqs), ss%ml(max_seqs), ss%ofb(max_seqs), ss%lits(zstd_block_max + 8))
        allocate(outbuf(out_size), cbuf(cbuf_size))
        out_n = 0
        if (with_checksum) call xxh%reset()

        call frame_header()
        pos = 0
        data_end = 0
        eof = .false.
        total_in = 0
        first_block = .true.
        savings = 0
        do
            call fill()
            if (.not. err%ok()) return
            n = pre_split(ms%win, pos, data_end - pos, p%strategy, savings)
            last = eof .and. pos + n == data_end
            if (with_checksum .and. n > 0) call xxh%update(ms%win(pos:pos + n - 1))
            call compress_block(pos, n, last)
            if (.not. err%ok()) return
            first_block = .false.
            pos = pos + n
            if (last) exit
        end do
        if (known >= 0 .and. total_in /= known) then
            call err%set(ZIP_ERR_ARGUMENT, 'zstd input size differs from the declared content size')
            return
        end if
        if (with_checksum) call put_le(iand(xxh%digest(), int(z'FFFFFFFF', int64)), 4)
        call flush_out()

    contains

        ! --------------------------------------------------------------
        ! input
        ! --------------------------------------------------------------

        !> Read input until a whole block (plus one byte, to know whether it
        !> is the last) is available or the input ends, sliding the window
        !> down first if the buffer is full.
        subroutine fill()
            integer :: got, shift
            if (eof .or. data_end - pos > zstd_block_max) return
            if (data_end + zstd_block_max + 1 > ms%cap .and. pos > wsize) then
                shift = pos - wsize
                call ms_slide(ms, shift, data_end)
                pos = pos - shift
                data_end = data_end - shift
            end if
            do while (data_end - pos <= zstd_block_max .and. data_end < ms%cap)
                call source%read(ms%win(data_end:ms%cap - 1), got, err)
                if (.not. err%ok()) return
                if (got == 0) then
                    eof = .true.
                    exit
                end if
                data_end = data_end + got
                total_in = total_in + got
            end do
            ! The buffer holds one byte more than a declared size, to catch longer input.
            if (known >= 0 .and. total_in > known) &
                call err%set(ZIP_ERR_ARGUMENT, 'zstd input is longer than the declared content size')
        end subroutine fill

        ! --------------------------------------------------------------
        ! output
        ! --------------------------------------------------------------

        !> Append bytes to the output.
        subroutine put_bytes(b)
            integer(int8), intent(in) :: b(:)  !! the bytes
            integer :: k, m
            k = 1
            do while (k <= size(b))
                if (out_n == out_size) call flush_out()
                m = min(size(b) - k + 1, out_size - out_n)
                outbuf(out_n + 1:out_n + m) = b(k:k + m - 1)
                out_n = out_n + m
                k = k + m
            end do
        end subroutine put_bytes

        !> Append the n low bytes of v, little-endian.
        subroutine put_le(v, n)
            integer(int64), intent(in) :: v  !! the value
            integer, intent(in) :: n  !! number of bytes
            integer(int8) :: b(8)
            integer :: k
            do k = 1, n
                b(k) = i8(int(iand(shiftr(v, 8 * (k - 1)), 255_int64)))
            end do
            call put_bytes(b(1:n))
        end subroutine put_le

        !> Send the output buffer to the sink.
        subroutine flush_out()
            if (out_n > 0 .and. err%ok()) call sink%put(outbuf(1:out_n), err)
            out_n = 0
        end subroutine flush_out

        !> Magic number and frame header.
        subroutine frame_header()
            integer :: fcs_code, fhd
            logical :: single
            fcs_code = 0
            single = .false.
            if (known >= 0) then
                fcs_code = merge(1, 0, known >= 256) + merge(1, 0, known >= 65536 + 256) &
                           + merge(1, 0, known >= 4294967295_int64)
                single = int(wsize, int64) >= known
            end if
            fhd = shiftl(fcs_code, 6) + merge(32, 0, single) + merge(4, 0, with_checksum)
            call put_le(zstd_magic, 4)
            call put_le(int(fhd, int64), 1)
            if (.not. single) call put_le(int(shiftl(p%window_log - zstd_window_log_min, 3), int64), 1)
            if (known >= 0) then
                select case (fcs_code)
                case (0)
                    if (single) call put_le(known, 1)
                case (1)
                    call put_le(known - 256, 2)
                case (2)
                    call put_le(known, 4)
                case default
                    call put_le(known, 8)
                end select
            end if
        end subroutine frame_header

        ! --------------------------------------------------------------
        ! blocks
        ! --------------------------------------------------------------

        !> Compress win(start:start+n-1) as one block.
        subroutine compress_block(start, n, last)
            integer, intent(in) :: start  !! first position
            integer, intent(in) :: n  !! size (0..zstd_block_max)
            logical, intent(in) :: last  !! last block of the frame
            integer :: saved_rep(3), min_gain, hdr
            logical :: ok
            integer(int8) :: b0

            if (n == 0) then
                call put_le(int(merge(1, 0, last), int64), 3)
                return
            end if
            saved_rep = ss%rep
            ss%n = 0
            ss%nlits = 0
            if (p%strategy >= strat_btopt) then
                call opt_block(ms, os, start, start + n, ss)
            else
                call ms_block(ms, start, start + n, ss)
            end if
            b0 = ms%win(start)
            ! A block of one repeated byte (found as a few long matches)
            ! is smallest as an RLE block (not allowed as the first block,
            ! for old decoders).
            if (.not. first_block .and. ss%n < 4 .and. ss%nlits < 10) then
                if (all(ms%win(start:start + n - 1) == b0)) then
                    ss%rep = saved_rep
                    hdr = merge(1, 0, last) + shiftl(block_rle, 1) + shiftl(n, 3)
                    call put_le(int(hdr, int64), 3)
                    call put_bytes([b0])
                    savings = savings + n - 4
                    return
                end if
            end if
            next = prev
            cn = 0
            call literals_section(ok)
            if (ok) call sequences_section(ok)
            if (p%strategy >= strat_btultra) then
                min_gain = shiftr(n, p%strategy - 1) + 2
            else
                min_gain = shiftr(n, 6) + 2
            end if
            if (ok .and. cn < n - min_gain) then
                hdr = merge(1, 0, last) + shiftl(block_compressed, 1) + shiftl(cn, 3)
                call put_le(int(hdr, int64), 3)
                call put_bytes(cbuf(1:cn))
                prev = next
                savings = savings + n - (cn + 3)
                return
            end if
            ! Not worth compressing: the decoder's repeat offsets and tables
            ! stay as they were.
            ss%rep = saved_rep
            if (.not. first_block .and. n > 1 .and. all(ms%win(start:start + n - 1) == b0)) then
                hdr = merge(1, 0, last) + shiftl(block_rle, 1) + shiftl(n, 3)
                call put_le(int(hdr, int64), 3)
                call put_bytes([b0])
                savings = savings + n - 4
            else
                hdr = merge(1, 0, last) + shiftl(block_raw, 1) + shiftl(n, 3)
                call put_le(int(hdr, int64), 3)
                call put_bytes(ms%win(start:start + n - 1))
                savings = savings - 3
            end if
        end subroutine compress_block

        ! --------------------------------------------------------------
        ! literals (ZSTD_compressLiterals, HUF_compress)
        ! --------------------------------------------------------------

        !> Write the literals section: raw, RLE or Huffman-coded.
        subroutine literals_section(ok)
            logical, intent(out) :: ok  !! false on failure (never: literals can always be raw)
            integer :: nl, count(0:255), max_sym, max_count, s, lh_size, csize, min_lit, h_start, hsize
            integer :: tl, lengths(0:255), est_new, est_old, ltype, hdr
            logical :: one_stream, use_old, old_ok, prefer_repeat
            type(huf_table) :: newt

            ok = .true.
            nl = ss%nlits
            min_lit = shiftl(8, min(9 - p%strategy, 3))
            if (nl <= min_lit) then
                call raw_literals()
                return
            end if
            count = 0
            do s = 1, nl
                count(iand(int(ss%lits(s)), 255)) = count(iand(int(ss%lits(s)), 255)) + 1
            end do
            max_sym = 255
            do while (count(max_sym) == 0)
                max_sym = max_sym - 1
            end do
            max_count = maxval(count)
            if (max_count == nl) then
                call rle_literals()
                return
            end if
            if (max_count <= shiftr(nl, 7) + 4) then
                call raw_literals()   ! probably not compressible
                return
            end if
            one_stream = nl < 256
            lh_size = 3 + merge(1, 0, nl >= 1024) + merge(1, 0, nl >= 16384)

            ! Can the previous table code every symbol present?
            old_ok = prev%huf%valid
            if (old_ok) then
                do s = 0, max_sym
                    if (count(s) > 0 .and. prev%huf%nbits(s) == 0) then
                        old_ok = .false.
                        exit
                    end if
                end do
            end if
            prefer_repeat = p%strategy < strat_lazy .and. nl <= 1024

            h_start = cn + lh_size        ! literals data starts after the header
            use_old = old_ok .and. prefer_repeat
            hsize = 0
            if (.not. use_old) then
                tl = huf_table_log(nl, max_sym)
                call huffman_lengths(count(0:max_sym), tl, lengths(0:max_sym))
                lengths(max_sym + 1:) = 0
                call make_huf_table(lengths, max_sym, newt)
                cn = h_start
                call write_huf_header(newt, max_sym, hsize)
                if (hsize == 0) then
                    cn = h_start - lh_size
                    if (old_ok) then
                        use_old = .true.
                    else
                        call raw_literals()
                        return
                    end if
                end if
                if (.not. use_old .and. old_ok) then
                    est_new = huf_estimate(newt, count, max_sym)
                    est_old = huf_estimate(prev%huf, count, max_sym)
                    if (est_old <= hsize + est_new .or. hsize + 12 >= nl) use_old = .true.
                end if
                if (.not. use_old .and. hsize + 12 >= nl) then
                    cn = h_start - lh_size
                    call raw_literals()
                    return
                end if
            end if
            if (use_old) then
                cn = h_start
                hsize = 0
                call huf_streams(prev%huf, one_stream)
                ltype = set_repeat
            else
                cn = h_start + hsize
                call huf_streams(newt, one_stream)
                ltype = set_compressed
            end if
            csize = cn - h_start
            if (csize >= nl - (shiftr(nl, 6) + 2)) then
                cn = h_start - lh_size
                call raw_literals()
                return
            end if
            if (ltype == set_compressed) then
                next%huf = newt
                next%huf%valid = .true.
            end if
            ! Header: type, size format, regenerated and compressed sizes.
            select case (lh_size)
            case (3)
                hdr = ltype + shiftl(merge(0, 1, one_stream), 2) + shiftl(nl, 4) + shiftl(csize, 14)
                call put_at(h_start - lh_size, int(hdr, int64), 3)
            case (4)
                call put_at(h_start - lh_size, int(ltype + shiftl(2, 2), int64) + shiftl(int(nl, int64), 4) &
                            + shiftl(int(csize, int64), 18), 4)
            case default
                call put_at(h_start - lh_size, int(ltype + shiftl(3, 2), int64) + shiftl(int(nl, int64), 4) &
                            + shiftl(int(iand(csize, 1023), int64), 22), 4)
                cbuf(h_start - lh_size + 5) = i8(shiftr(csize, 10))
            end select
        end subroutine literals_section

        !> Literals stored as they are.
        subroutine raw_literals()
            integer :: nl
            nl = ss%nlits
            call lit_header(set_basic, nl)
            cbuf(cn + 1:cn + nl) = ss%lits(1:nl)
            cn = cn + nl
        end subroutine raw_literals

        !> Literals that are one repeated byte.
        subroutine rle_literals()
            call lit_header(set_rle, ss%nlits)
            cn = cn + 1
            cbuf(cn) = ss%lits(1)
        end subroutine rle_literals

        !> Header of raw or RLE literals (1, 2 or 3 bytes).
        subroutine lit_header(ltype, nl)
            integer, intent(in) :: ltype  !! set_basic or set_rle
            integer, intent(in) :: nl  !! number of literals
            if (nl <= 31) then
                call put_at(cn, int(ltype + shiftl(nl, 3), int64), 1)
                cn = cn + 1
            else if (nl <= 4095) then
                call put_at(cn, int(ltype + shiftl(1, 2) + shiftl(nl, 4), int64), 2)
                cn = cn + 2
            else
                call put_at(cn, int(ltype + shiftl(3, 2) + shiftl(nl, 4), int64), 3)
                cn = cn + 3
            end if
        end subroutine lit_header

        !> Write v little-endian into cbuf(at+1:at+n).
        subroutine put_at(at, v, n)
            integer, intent(in) :: at  !! bytes before the value
            integer(int64), intent(in) :: v  !! the value
            integer, intent(in) :: n  !! number of bytes
            integer :: k
            do k = 1, n
                cbuf(at + k) = i8(int(iand(shiftr(v, 8 * (k - 1)), 255_int64)))
            end do
        end subroutine put_at

        !> Write the Huffman tree description (weights) at cbuf(cn+1);
        !> `hsize` is its size, 0 if the table cannot be described.
        subroutine write_huf_header(t, max_sym, hsize)
            type(huf_table), intent(in) :: t  !! the code
            integer, intent(in) :: max_sym  !! largest symbol (its weight is implied)
            integer, intent(out) :: hsize  !! size written
            integer :: w(0:255), s, fse_size
            do s = 0, max_sym
                if (t%nbits(s) > 0) then
                    w(s) = t%max_bits + 1 - t%nbits(s)
                else
                    w(s) = 0
                end if
            end do
            ! FSE-compressed weights, if they are worth it.
            call compress_weights(w(0:max_sym - 1), max_sym, cn + 1, fse_size)
            if (fse_size > 1 .and. fse_size < max_sym / 2) then
                cbuf(cn + 1) = i8(fse_size)
                hsize = fse_size + 1
                cn = cn + hsize
                return
            end if
            ! Otherwise 4 bits per weight (at most 128 weights).
            hsize = 0
            if (max_sym > 128) return
            cbuf(cn + 1) = i8(127 + max_sym)
            w(max_sym) = 0
            do s = 0, max_sym - 1, 2
                cbuf(cn + 2 + s / 2) = i8(shiftl(w(s), 4) + w(s + 1))
            end do
            hsize = 1 + (max_sym + 1) / 2
            cn = cn + hsize
        end subroutine write_huf_header

        !> FSE-compress Huffman weights into cbuf(at+1:) with two interleaved
        !> states (HUF_compressWeights); `size_out` is 0 if not compressible,
        !> 1 if all weights are equal.
        subroutine compress_weights(w, nw, at, size_out)
            integer, intent(in) :: w(0:)  !! the weights
            integer, intent(in) :: nw  !! number of weights
            integer, intent(in) :: at  !! cbuf(at) is the header byte; data goes after it
            integer, intent(out) :: size_out  !! bytes written after the header byte
            integer :: count(0:huf_max_bits), norm(0:huf_max_bits), max_w, tl, nb, i, s1, s2, saved
            integer(int8) :: desc(fse_ncount_bound)
            type(fse_ctable) :: ct
            logical :: ok
            size_out = 0
            if (nw <= 1) return
            count = 0
            do i = 0, nw - 1
                count(w(i)) = count(w(i)) + 1
            end do
            max_w = huf_max_bits
            do while (count(max_w) == 0)
                max_w = max_w - 1
            end do
            if (maxval(count) == nw) then
                size_out = 1
                return
            end if
            if (maxval(count) == 1) return
            tl = fse_optimal_table_log(huf_weights_log_max, nw, max_w)
            call fse_normalize(count, nw, tl, max_w, .false., norm, ok)
            if (.not. ok) return
            call fse_write_ncount(norm, max_w, tl, desc, nb)
            call fse_build_ctable(norm, max_w, tl, ct)
            saved = cn
            cn = at
            cbuf(cn + 1:cn + nb) = desc(1:nb)
            cn = cn + nb
            bw = bit_writer()
            i = nw
            if (mod(nw, 2) == 1) then
                s1 = fse_init(ct, w(i - 1))
                s2 = fse_init(ct, w(i - 2))
                call fse_encode(bw, ct, s1, w(i - 3))
                i = i - 3
            else
                s2 = fse_init(ct, w(i - 1))
                s1 = fse_init(ct, w(i - 2))
                i = i - 2
            end if
            do while (i > 0)
                call fse_encode(bw, ct, s2, w(i - 1))
                call fse_encode(bw, ct, s1, w(i - 2))
                call flush_bits(bw, cbuf, cn)
                i = i - 2
            end do
            call put_bits(bw, s2, ct%table_log)
            call put_bits(bw, s1, ct%table_log)
            call close_bits(bw, cbuf, cn)
            size_out = cn - at
            cn = saved
        end subroutine compress_weights

        !> Huffman-code the literals with table t: one stream, or four with a
        !> jump table of their sizes.
        subroutine huf_streams(t, one_stream)
            type(huf_table), intent(in) :: t  !! the code
            logical, intent(in) :: one_stream  !! one stream instead of four
            integer :: seg, jt, k, sizes(4), b
            if (one_stream) then
                call huf_stream(t, 1, ss%nlits)
                return
            end if
            seg = (ss%nlits + 3) / 4
            jt = cn
            cn = cn + 6
            do k = 1, 4
                b = cn
                call huf_stream(t, (k - 1) * seg + 1, min(k * seg, ss%nlits))
                sizes(k) = cn - b
            end do
            do k = 1, 3
                call put_at(jt + 2 * (k - 1), int(sizes(k), int64), 2)
            end do
        end subroutine huf_streams

        !> One Huffman stream of lits(first:last), appended to cbuf.
        subroutine huf_stream(t, first, last)
            type(huf_table), intent(in) :: t  !! the code
            integer, intent(in) :: first  !! first literal
            integer, intent(in) :: last  !! last literal
            call huf_encode(t%code, t%nbits, ss%lits(first:last), cbuf, cn)
        end subroutine huf_stream

        ! --------------------------------------------------------------
        ! sequences (ZSTD_compressSequences)
        ! --------------------------------------------------------------

        !> Write the sequences section: count, table modes and descriptions,
        !> and the FSE-coded bit stream.
        subroutine sequences_section(ok)
            logical, intent(out) :: ok  !! false if the block must be stored
            integer :: nseq, kind, modes_at, last_ncount, bs_start
            integer, allocatable :: codes(:, :)
            integer :: mode(3), s_ll, s_of, s_ml, ncount_size, count(0:max_ml, 3)

            ok = .true.
            nseq = ss%n
            if (nseq < 128) then
                call put_at(cn, int(nseq, int64), 1)
                cn = cn + 1
            else if (nseq < 32512) then
                call put_at(cn, int(shiftr(nseq, 8) + 128, int64), 1)
                call put_at(cn + 1, int(iand(nseq, 255), int64), 1)
                cn = cn + 2
            else
                call put_at(cn, 255_int64, 1)
                call put_at(cn + 1, int(nseq - 32512, int64), 2)
                cn = cn + 3
            end if
            if (nseq == 0) return

            allocate(codes(nseq, 3))
            call seq_codes(ss%ll, ss%ml, ss%ofb, nseq, codes, count)
            modes_at = cn
            cn = cn + 1
            last_ncount = 0
            do kind = 1, 3
                call choose_table(kind, count(:, kind), codes(1, kind), codes(nseq, kind), nseq, &
                                  mode(kind), ncount_size)
                if (mode(kind) == set_compressed) last_ncount = ncount_size
            end do
            ! Modes byte: literal lengths, offsets, match lengths.
            cbuf(modes_at + 1) = i8(shiftl(mode(1), 6) + shiftl(mode(2), 4) + shiftl(mode(3), 2))

            ! The bit stream, last sequence first.
            bs_start = cn
            associate (ll_ct => next%ct(1), of_ct => next%ct(2), ml_ct => next%ct(3))
                s_ml = state_init(ml_ct, mode(3), codes(nseq, 3))
                s_of = state_init(of_ct, mode(2), codes(nseq, 2))
                s_ll = state_init(ll_ct, mode(1), codes(nseq, 1))
                call seq_encode(ll_ct, of_ct, ml_ct, mode /= set_rle, s_ll, s_of, s_ml, codes, &
                                ss%ll, ss%ml, ss%ofb, nseq, cbuf, cn)
            end associate
            ! Decoders up to 1.3.4 reject an FSE table description followed by
            ! fewer than 4 bytes in total: store such a block instead.
            if (last_ncount > 0 .and. last_ncount + (cn - bs_start) < 4) ok = .false.
        end subroutine sequences_section

        !> Choose the table for one kind of code (1 literal lengths, 2 offsets,
        !> 3 match lengths), write its description, and set next%ct(kind).
        subroutine choose_table(kind, code_count, first_code, last_code, nseq, mode, ncount_size)
            integer, intent(in) :: kind  !! which code
            integer, intent(in) :: code_count(0:max_ml)  !! number of sequences with each code
            integer, intent(in) :: first_code  !! code of the first sequence
            integer, intent(in) :: last_code  !! code of the last sequence
            integer, intent(in) :: nseq  !! number of sequences
            integer, intent(out) :: mode  !! chosen encoding type
            integer, intent(out) :: ncount_size  !! size of a written table description (0 if none)
            integer :: count(0:max_ml), max_code, most, tl, nseq1, max_log, def_log, nb
            integer :: norm(0:max_ml)
            integer(int64) :: basic_cost, repeat_cost, compressed_cost
            integer(int8) :: desc(fse_ncount_bound)
            logical :: default_ok, ok

            ncount_size = 0
            count = code_count
            max_code = max_ml
            do while (count(max_code) == 0)
                max_code = max_code - 1
            end do
            most = maxval(count)
            select case (kind)
            case (1)
                max_log = ll_log_max
                def_log = ll_default_log
            case (2)
                max_log = of_log_max
                def_log = of_default_log
            case default
                max_log = ml_log_max
                def_log = ml_default_log
            end select
            default_ok = kind /= 2 .or. max_code <= of_default_max

            ! ZSTD_selectEncodingType.
            if (most == nseq) then
                if (default_ok .and. nseq <= 2) then
                    mode = set_basic
                else
                    mode = set_rle
                end if
            else if (p%strategy < strat_lazy) then
                mode = set_compressed
                if (default_ok) then
                    if (nseq < shiftr(2**def_log * (10 - p%strategy), 3) &
                        .or. most < shiftr(nseq, def_log - 1)) mode = set_basic
                end if
            else
                basic_cost = huge(0_int64)
                if (default_ok) basic_cost = cross_entropy_cost(kind, count, max_code)
                repeat_cost = huge(0_int64)
                if (prev%mode(kind) /= rep_none) repeat_cost = fse_table_cost(prev%ct(kind), count, max_code)
                compressed_cost = 8 * ncount_cost(count, max_code, nseq, max_log) + entropy_cost(count, max_code, nseq)
                if (basic_cost <= repeat_cost .and. basic_cost <= compressed_cost) then
                    mode = set_basic
                else if (repeat_cost <= compressed_cost) then
                    mode = set_repeat
                else
                    mode = set_compressed
                end if
            end if

            if (mode == set_compressed) then
                ! The last sequence's code is coded by the initial state,
                ! so it need not be counted (ZSTD_buildCTable).
                nseq1 = nseq
                if (count(last_code) > 1) then
                    count(last_code) = count(last_code) - 1
                    nseq1 = nseq1 - 1
                end if
                tl = fse_optimal_table_log(max_log, nseq1, max_code)
                call fse_normalize(count, nseq1, tl, max_code, nseq1 >= 2048, norm, ok)
                if (.not. ok .and. default_ok) mode = set_basic
            end if
            select case (mode)
            case (set_basic)
                select case (kind)
                case (1)
                    call fse_build_ctable(ll_default_norm, max_ll, ll_default_log, next%ct(kind))
                case (2)
                    call fse_build_ctable(of_default_norm, of_default_max, of_default_log, next%ct(kind))
                case default
                    call fse_build_ctable(ml_default_norm, max_ml, ml_default_log, next%ct(kind))
                end select
                next%mode(kind) = rep_none
            case (set_rle)
                cn = cn + 1
                cbuf(cn) = i8(first_code)
                next%ct(kind)%table_log = 0
                next%mode(kind) = rep_none
            case (set_repeat)
                next%ct(kind) = prev%ct(kind)
            case default
                call fse_write_ncount(norm, max_code, tl, desc, nb)
                cbuf(cn + 1:cn + nb) = desc(1:nb)
                cn = cn + nb
                ncount_size = nb
                call fse_build_ctable(norm, max_code, tl, next%ct(kind))
                next%mode(kind) = rep_check
            end select
        end subroutine choose_table

        !> Cost in bits of coding `count` with the predefined distribution.
        integer(int64) function cross_entropy_cost(kind, count, max_code)
            integer, intent(in) :: kind  !! 1, 2 or 3
            integer, intent(in) :: count(0:)  !! code counts
            integer, intent(in) :: max_code  !! largest code present
            integer :: s, nrm, shift
            cross_entropy_cost = 0
            do s = 0, max_code
                select case (kind)
                case (1)
                    nrm = ll_default_norm(s)
                    shift = 8 - ll_default_log
                case (2)
                    nrm = of_default_norm(s)
                    shift = 8 - of_default_log
                case default
                    nrm = ml_default_norm(s)
                    shift = 8 - ml_default_log
                end select
                if (nrm == -1) nrm = 1
                cross_entropy_cost = cross_entropy_cost + int(count(s), int64) * inv_log256(shiftl(nrm, shift))
            end do
            cross_entropy_cost = shiftr(cross_entropy_cost, 8)
        end function cross_entropy_cost

        !> Cost in bits of coding `count` with an existing table (huge if it
        !> cannot code some symbol present).
        integer(int64) function fse_table_cost(ct, count, max_code)
            type(fse_ctable), intent(in) :: ct  !! the table
            integer, intent(in) :: count(0:)  !! code counts
            integer, intent(in) :: max_code  !! largest code present
            integer :: s, c
            fse_table_cost = huge(0_int64)
            if (ct%table_log == 0 .or. ct%max_symbol < max_code) return
            fse_table_cost = 0
            do s = 0, max_code
                if (count(s) == 0) cycle
                c = fse_bit_cost(ct, s)
                if (c >= shiftl(ct%table_log + 1, 8)) then
                    fse_table_cost = huge(0_int64)
                    return
                end if
                fse_table_cost = fse_table_cost + int(count(s), int64) * c
            end do
            fse_table_cost = shiftr(fse_table_cost, 8)
        end function fse_table_cost

        !> Size in bytes of the description of a new table for `count`.
        integer(int64) function ncount_cost(count, max_code, nseq, max_log)
            integer, intent(in) :: count(0:)  !! code counts
            integer, intent(in) :: max_code  !! largest code present
            integer, intent(in) :: nseq  !! number of codes
            integer, intent(in) :: max_log  !! largest accuracy log
            integer :: norm(0:max_ml), tl, nb
            integer(int8) :: desc(fse_ncount_bound)
            logical :: ok
            tl = fse_optimal_table_log(max_log, nseq, max_code)
            call fse_normalize(count, nseq, tl, max_code, nseq >= 2048, norm, ok)
            call fse_write_ncount(norm, max_code, tl, desc, nb)
            ncount_cost = nb
        end function ncount_cost

        !> Entropy bound, in bits, of coding `count`.
        integer(int64) function entropy_cost(count, max_code, total)
            integer, intent(in) :: count(0:)  !! code counts
            integer, intent(in) :: max_code  !! largest code present
            integer, intent(in) :: total  !! sum of the counts
            integer :: s, nrm
            entropy_cost = 0
            do s = 0, max_code
                nrm = int(256_int64 * count(s) / total)
                if (count(s) /= 0 .and. nrm == 0) nrm = 1
                entropy_cost = entropy_cost + int(count(s), int64) * inv_log256(nrm)
            end do
            entropy_cost = shiftr(entropy_cost, 8)
        end function entropy_cost

        ! --------------------------------------------------------------
        ! FSE encoding (FSE_initCState2, FSE_encodeSymbol)
        ! --------------------------------------------------------------

        !> Initial state for the first symbol coded (the last one decoded).
        integer function fse_init(ct, sym)
            type(fse_ctable), intent(in) :: ct  !! the table
            integer, intent(in) :: sym  !! the symbol
            integer :: nb, v
            nb = shiftr(ct%delta_nbbits(sym) + 32768, 16)
            v = shiftl(nb, 16) - ct%delta_nbbits(sym)
            fse_init = ct%state_table(shiftr(v, nb) + ct%delta_find_state(sym))
        end function fse_init

        !> Initial state of a sequence table (none for RLE tables).
        integer function state_init(ct, mode, sym)
            type(fse_ctable), intent(in) :: ct  !! the table
            integer, intent(in) :: mode  !! the table's encoding type
            integer, intent(in) :: sym  !! the symbol
            state_init = 0
            if (mode /= set_rle) state_init = fse_init(ct, sym)
        end function state_init


    end subroutine zstd_compress

    ! ------------------------------------------------------------------
    ! bit streams
    ! ------------------------------------------------------------------

    !> Append the low k bits of v (k <= 31; the caller keeps cnt + k <= 63).
    pure subroutine put_bits(w, v, k)
        type(bit_writer), intent(inout) :: w  !! the stream
        integer, intent(in) :: v  !! the value (only its low k bits are used)
        integer, intent(in) :: k  !! number of bits
        w%acc = ior(w%acc, shiftl(iand(int(v, int64), shiftl(1_int64, k) - 1), w%cnt))
        w%cnt = w%cnt + k
    end subroutine put_bits

    !> Move the whole bytes of the stream to out(n+1:), advancing n. Eight
    !> bytes are stored at once, so out needs 8 bytes of room past n.
    pure subroutine flush_bits(w, out, n)
        type(bit_writer), intent(inout) :: w  !! the stream
        integer(int8), intent(inout), contiguous :: out(:)  !! the output
        integer, intent(inout) :: n  !! bytes in out
        integer(int8) :: b8(8)
        integer :: nb, k
        nb = shiftr(w%cnt, 3)
        if (little_endian) then
            b8 = transfer(w%acc, b8)
            out(n + 1:n + 8) = b8
        else
            do k = 1, nb
                out(n + k) = i8(int(iand(shiftr(w%acc, 8 * (k - 1)), 255_int64)))
            end do
        end if
        n = n + nb
        w%acc = shiftr(w%acc, 8 * nb)
        w%cnt = w%cnt - 8 * nb
    end subroutine flush_bits

    !> End the stream: a 1 bit marks its end, then the last byte is padded.
    pure subroutine close_bits(w, out, n)
        type(bit_writer), intent(inout) :: w  !! the stream
        integer(int8), intent(inout), contiguous :: out(:)  !! the output
        integer, intent(inout) :: n  !! bytes in out
        call put_bits(w, 1, 1)
        call flush_bits(w, out, n)
        if (w%cnt > 0) then
            n = n + 1
            out(n) = i8(int(w%acc))
        end if
        w = bit_writer()
    end subroutine close_bits

    !> One Huffman stream: the literals, last one first, appended to
    !> out(n+1:) (HUF_compress1X). Codes are at most 11 bits, so five fit
    !> beside the up to 7 bits left after a flush. The container is kept
    !> in local variables, and codes need no mask: each fits its length.
    pure subroutine huf_encode(code, nbits, lits, out, n)
        integer, intent(in) :: code(0:255)  !! code value per symbol (less than 2**nbits)
        integer, intent(in) :: nbits(0:255)  !! code length per symbol (at most 11)
        integer(int8), intent(in), contiguous :: lits(:)  !! the literals
        integer(int8), intent(inout), contiguous :: out(:)  !! the output (8 bytes of room past the stream)
        integer, intent(inout) :: n  !! bytes in out
        type(bit_writer) :: w
        integer(int64) :: acc
        integer :: k, s1, s2, s3, s4, s5, cnt, nb
        integer(int8) :: b8(8)
        k = size(lits)
        if (little_endian) then
            acc = 0
            cnt = 0
            do while (k >= 5)
                s1 = iand(int(lits(k)), 255)
                s2 = iand(int(lits(k - 1)), 255)
                s3 = iand(int(lits(k - 2)), 255)
                s4 = iand(int(lits(k - 3)), 255)
                s5 = iand(int(lits(k - 4)), 255)
                acc = ior(acc, shiftl(int(code(s1), int64), cnt))
                cnt = cnt + nbits(s1)
                acc = ior(acc, shiftl(int(code(s2), int64), cnt))
                cnt = cnt + nbits(s2)
                acc = ior(acc, shiftl(int(code(s3), int64), cnt))
                cnt = cnt + nbits(s3)
                acc = ior(acc, shiftl(int(code(s4), int64), cnt))
                cnt = cnt + nbits(s4)
                acc = ior(acc, shiftl(int(code(s5), int64), cnt))
                cnt = cnt + nbits(s5)
                ! Store all 8 bytes; only the whole ones count.
                b8 = transfer(acc, b8)
                out(n + 1:n + 8) = b8
                nb = shiftr(cnt, 3)
                n = n + nb
                acc = shiftr(acc, 8 * nb)
                cnt = iand(cnt, 7)
                k = k - 5
            end do
            w%acc = acc
            w%cnt = cnt
        end if
        ! Four codes (44 bits) fit between flushes.
        do while (k >= 4)
            s1 = iand(int(lits(k)), 255)
            call put_bits(w, code(s1), nbits(s1))
            s1 = iand(int(lits(k - 1)), 255)
            call put_bits(w, code(s1), nbits(s1))
            s1 = iand(int(lits(k - 2)), 255)
            call put_bits(w, code(s1), nbits(s1))
            s1 = iand(int(lits(k - 3)), 255)
            call put_bits(w, code(s1), nbits(s1))
            call flush_bits(w, out, n)
            k = k - 4
        end do
        do while (k >= 1)
            s1 = iand(int(lits(k)), 255)
            call put_bits(w, code(s1), nbits(s1))
            k = k - 1
        end do
        call close_bits(w, out, n)
    end subroutine huf_encode

    !> Encode a symbol with an FSE table: write the state's low bits and
    !> move to the next state (FSE_encodeSymbol).
    pure subroutine fse_encode(w, ct, state, sym)
        type(bit_writer), intent(inout) :: w  !! the stream
        type(fse_ctable), intent(in) :: ct  !! the table
        integer, intent(inout) :: state  !! the state
        integer, intent(in) :: sym  !! the symbol
        integer :: nb
        nb = shiftr(state + ct%delta_nbbits(sym), 16)
        call put_bits(w, state, nb)
        state = ct%state_table(shiftr(state, nb) + ct%delta_find_state(sym))
    end subroutine fse_encode

    !> The sequences' bit stream, last sequence first (ZSTD_encodeSequences):
    !> per sequence the offset, match-length and literal-length states, then
    !> the literal-length, match-length and offset extra bits; the final
    !> states close it. Appended to out(n+1:).
    pure subroutine seq_encode(ll_ct, of_ct, ml_ct, coded, s_ll, s_of, s_ml, codes, ll, ml, ofb, nseq, out, n)
        type(fse_ctable), intent(in) :: ll_ct, of_ct, ml_ct  !! the tables
        logical, intent(in) :: coded(3)  !! false for a code sent as RLE (no state bits)
        integer, intent(inout) :: s_ll, s_of, s_ml  !! states, initialized with the last sequence's codes
        integer, intent(in), contiguous :: codes(:, :)  !! codes(i, 1:3): literal-length, offset, match-length code
        integer, intent(in), contiguous :: ll(:), ml(:), ofb(:)  !! the sequences
        integer, intent(in) :: nseq  !! number of sequences
        integer(int8), intent(inout), contiguous :: out(:)  !! the output
        integer, intent(inout) :: n  !! bytes in out
        type(bit_writer) :: w
        integer :: i, llb, mlb, ofb_bits, extra
        call put_bits(w, ll(nseq), ll_bits(codes(nseq, 1)))
        call put_bits(w, ml(nseq) - min_match, ml_bits(codes(nseq, 3)))
        call flush_bits(w, out, n)
        call put_bits(w, ofb(nseq), codes(nseq, 2))
        call flush_bits(w, out, n)
        do i = nseq - 1, 1, -1
            llb = ll_bits(codes(i, 1))
            mlb = ml_bits(codes(i, 3))
            ofb_bits = codes(i, 2)
            extra = llb + mlb + ofb_bits
            ! After a flush at most 7 bits wait; then at most 8 + 9 + 9
            ! state bits. Usually the extra bits fit too (7 + 26 + 30 = 63)
            ! and one flush per sequence is enough.
            if (coded(2)) call fse_encode(w, of_ct, s_of, codes(i, 2))
            if (coded(3)) call fse_encode(w, ml_ct, s_ml, codes(i, 3))
            if (coded(1)) call fse_encode(w, ll_ct, s_ll, codes(i, 1))
            if (extra >= 31) call flush_bits(w, out, n)
            call put_bits(w, ll(i), llb)
            call put_bits(w, ml(i) - min_match, mlb)
            if (extra > 56) call flush_bits(w, out, n)
            call put_bits(w, ofb(i), ofb_bits)
            call flush_bits(w, out, n)
        end do
        if (coded(3)) call put_bits(w, s_ml, ml_ct%table_log)
        if (coded(2)) call put_bits(w, s_of, of_ct%table_log)
        if (coded(1)) call put_bits(w, s_ll, ll_ct%table_log)
        call close_bits(w, out, n)
    end subroutine seq_encode

    !> Byte value 0..255 as an int8 (two's complement).
    elemental integer(int8) function i8(v)
        integer, intent(in) :: v  !! value 0..255
        i8 = int(v - shiftl(shiftr(iand(v, 255), 7), 8), int8)
    end function i8

    !> Longest Huffman code to allow for `n` literals with largest symbol
    !> `max_sym` (HUF_optimalTableLog: FSE_optimalTableLog with minus 1).
    pure integer function huf_table_log(n, max_sym) result(tl)
        integer, intent(in) :: n  !! number of literals
        integer, intent(in) :: max_sym  !! largest symbol
        integer :: max_bits_src, min_bits
        max_bits_src = highbit(max(n - 1, 1)) - 1
        min_bits = min(highbit(n) + 1, highbit(max(max_sym, 1)) + 2)
        tl = huf_max_bits
        if (max_bits_src < tl) tl = max_bits_src
        if (min_bits > tl) tl = min_bits
        tl = max(5, min(tl, huf_max_bits))
    end function huf_table_log

    !> Canonical code values for the code lengths, in the order the
    !> decoder's table assigns them: longest codes first, and within a
    !> length, symbols in increasing order.
    pure subroutine make_huf_table(lengths, max_sym, t)
        integer, intent(in) :: lengths(0:)  !! code length per symbol (0: unused)
        integer, intent(in) :: max_sym  !! largest symbol
        type(huf_table), intent(out) :: t  !! the code
        integer :: rank_count(0:huf_max_bits + 1), rank_start(0:huf_max_bits + 1), s, w, mb
        mb = maxval(lengths(0:max_sym))
        t%max_bits = mb
        t%nbits = 0
        t%code = 0
        rank_count = 0
        do s = 0, max_sym
            if (lengths(s) > 0) then
                w = mb + 1 - lengths(s)
                rank_count(w) = rank_count(w) + 1
            end if
        end do
        rank_start(1) = 0
        do w = 1, mb
            rank_start(w + 1) = rank_start(w) + rank_count(w) * 2**(w - 1)
        end do
        do s = 0, max_sym
            if (lengths(s) == 0) cycle
            w = mb + 1 - lengths(s)
            t%nbits(s) = lengths(s)
            t%code(s) = shiftr(rank_start(w), w - 1)
            rank_start(w) = rank_start(w) + 2**(w - 1)
        end do
        t%valid = .true.
    end subroutine make_huf_table

    !> Approximate size in bytes of the literals coded with table t.
    pure integer function huf_estimate(t, count, max_sym)
        type(huf_table), intent(in) :: t  !! the code
        integer, intent(in) :: count(0:)  !! literal counts
        integer, intent(in) :: max_sym  !! largest symbol present
        integer(int64) :: bits
        integer :: s
        bits = 0
        do s = 0, max_sym
            bits = bits + int(count(s), int64) * t%nbits(s)
        end do
        huf_estimate = int(shiftr(bits, 3))
    end function huf_estimate

end module zip_zstd_encode
