!> DEFLATE decompression (RFC 1951).
!>
!> Streaming: compressed bytes are pulled from a `byte_source` in chunks and
!> output is pushed to a `byte_sink` in pieces of at most 32 KiB, so memory
!> use is fixed (a 64 KiB circular window plus an input buffer) whatever the
!> size of the data.
!>
!> Huffman codes are decoded with a 2**10-entry lookup table; the few longer
!> codes fall back to canonical decoding. Every input is validated: invalid
!> or over-subscribed codes, bad lengths, distances reaching before the start
!> of the output, and truncated input all give ZIP_ERR_FORMAT, never an
!> out-of-bounds access.
module zip_inflate
    use zip_kinds, only: int8, int32, int64
    use zip_errors, only: zip_error, ZIP_ERR_FORMAT
    use zip_stream, only: byte_source, byte_sink
    use zip_huffman, only: len_base, len_extra, dist_base, dist_extra, clen_order
    implicit none
    private

    public :: inflate

    integer, parameter :: max_bits = 15                    !! longest Huffman code
    integer, parameter :: fast_bits = 10                   !! lookup-table index width
    integer, parameter :: fast_size = 2**fast_bits
    integer, parameter :: win_size = 65536                 !! circular output window
    integer(int64), parameter :: win_mask = win_size - 1
    integer, parameter :: max_dist = 32768                 !! largest back-reference distance
    integer, parameter :: in_chunk = 65536                 !! input read size
    !> Kinds of combined (`op`) table entries, stored in bits 24 and up.
    integer, parameter :: op_literal = 0, op_base = 1, op_end = 2, op_invalid = 3
    !> Tables to build with `build`: plain symbols only, literal/length, distance.
    integer, parameter :: code_plain = 0, code_litlen = 1, code_dist = 2
    !> True on little-endian machines, where 8 input bytes can be loaded at once.
    logical, parameter :: little_endian = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1


    !> A canonical Huffman code.
    type :: huffman
        !> Lookup by the next fast_bits input bits (bit-reversed): symbol*16 + length,
        !> or 0 if the code is longer than fast_bits or the bit pattern is invalid.
        integer(int32) :: fast(0:fast_size - 1) = 0
        !> Literal/length and distance codes only: the same lookup giving a
        !> combined entry, kind*2**24 + value*2**8 + extra_bits*16 + length
        !> (see `op_entry`), or 0 if the code is longer than fast_bits.
        integer(int32) :: op(0:fast_size - 1) = 0
        integer :: count(0:max_bits) = 0       !! number of codes of each length
        integer :: symbol(0:287) = 0           !! symbols ordered by code
    end type huffman

contains

    !> Decompress a raw DEFLATE stream from `source` into `sink`.
    subroutine inflate(source, sink, err, total_out)
        class(byte_source), intent(inout) :: source  !! compressed data
        class(byte_sink), intent(inout) :: sink  !! receives the decompressed data
        type(zip_error), intent(inout) :: err  !! set on failure
        integer(int64), intent(out), optional :: total_out  !! number of bytes written to sink

        integer(int8), allocatable :: inbuf(:), win(:)
        integer :: in_pos, in_len
        logical :: in_eof
        logical :: failed  ! set by fail(); cheaper to test than err%ok() per symbol
        integer(int64) :: bitbuf
        integer :: bitcnt, padded
        integer(int64) :: total, flushed
        type(huffman) :: lit, dist
        logical :: last, have_fixed
        type(huffman) :: fixed_lit, fixed_dist

        allocate(inbuf(in_chunk), win(0:win_size - 1))
        in_pos = 1
        in_len = 0
        in_eof = .false.
        failed = .false.
        bitbuf = 0
        bitcnt = 0
        padded = 0
        total = 0
        flushed = 0
        have_fixed = .false.

        do
            last = getbits(1) == 1
            select case (getbits(2))
            case (0)
                call stored_block()
            case (1)
                if (.not. have_fixed) then
                    call build_fixed(fixed_lit, fixed_dist)
                    have_fixed = .true.
                end if
                call codes_block(fixed_lit, fixed_dist)
            case (2)
                call dynamic_header()
                if (err%ok()) call codes_block(lit, dist)
            case default
                call fail('invalid block type')
            end select
            if (.not. err%ok()) exit
            if (last) exit
        end do
        if (err%ok()) call flush()
        if (present(total_out)) total_out = total

    contains

        !> Record a decoding error (only the first one is kept).
        subroutine fail(message)
            character(len=*), intent(in) :: message  !! what is wrong with the data
            failed = .true.
            if (err%ok()) call err%set(ZIP_ERR_FORMAT, 'invalid deflate data: '//message)
        end subroutine fail

        !> Ensure at least n bits are buffered (n <= 56). The buffer is topped
        !> up to at least 57 bits at a time, so most calls return at once.
        !> Past the end of the input, zero bits are supplied but counted in
        !> `padded`, so that consuming them can be detected as truncation.
        subroutine need(n)
            integer, intent(in) :: n  !! number of bits required
            integer :: k
            integer(int64) :: v
            do while (bitcnt < n)
                if (in_pos > in_len .and. .not. in_eof) then
                    call source%read(inbuf, in_len, err)
                    in_pos = 1
                    if (in_len == 0 .or. .not. err%ok()) then
                        in_eof = .true.
                        in_len = 0
                    end if
                end if
                if (little_endian .and. in_pos + 7 <= in_len) then
                    ! Load 8 bytes at once and keep the whole bytes that fit.
                    k = shiftr(63 - bitcnt, 3)
                    v = transfer(inbuf(in_pos:in_pos + 7), 0_int64)
                    if (k < 8) v = iand(v, shiftl(1_int64, 8*k) - 1)
                    bitbuf = ior(bitbuf, shiftl(v, bitcnt))
                    in_pos = in_pos + k
                    bitcnt = bitcnt + 8*k
                else if (in_pos <= in_len) then
                    do while (bitcnt <= 56 .and. in_pos <= in_len)
                        bitbuf = ior(bitbuf, shiftl(iand(int(inbuf(in_pos), int64), 255_int64), bitcnt))
                        in_pos = in_pos + 1
                        bitcnt = bitcnt + 8
                    end do
                else
                    padded = padded + 8
                    bitcnt = bitcnt + 8
                end if
            end do
        end subroutine need

        !> Discard n buffered bits; fails if that would consume padding.
        subroutine drop(n)
            integer, intent(in) :: n  !! number of bits to discard
            if (n > bitcnt - padded) call fail('unexpected end of data')
            bitbuf = shiftr(bitbuf, n)
            bitcnt = bitcnt - n
            if (padded > bitcnt) padded = max(bitcnt, 0)
        end subroutine drop

        !> Next n bits of input as an unsigned integer (n <= 16).
        integer function getbits(n)
            integer, intent(in) :: n  !! number of bits to read
            if (n == 0) then
                getbits = 0
                return
            end if
            if (bitcnt < n) call need(n)
            getbits = int(iand(bitbuf, shiftl(1_int64, n) - 1))
            call drop(n)
        end function getbits

        !> Decode one symbol with code `h`; returns -1 (and fails) if the bits
        !> are not a valid code.
        integer function decode(h)
            type(huffman), intent(in) :: h  !! the code to decode with
            integer :: e, code, first, idx, l, cnt
            if (bitcnt < max_bits) call need(max_bits)
            e = h%fast(int(iand(bitbuf, int(fast_size - 1, int64))))
            if (e /= 0) then
                call drop(iand(e, 15))
                decode = shiftr(e, 4)
                return
            end if
            ! Canonical decoding, one bit at a time (codes longer than fast_bits).
            code = 0
            first = 0
            idx = 0
            do l = 1, max_bits
                code = ior(code, int(iand(shiftr(bitbuf, l - 1), 1_int64)))
                cnt = h%count(l)
                if (code - cnt < first) then
                    call drop(l)
                    decode = h%symbol(idx + code - first)
                    return
                end if
                idx = idx + cnt
                first = shiftl(first + cnt, 1)
                code = shiftl(code, 1)
            end do
            call fail('invalid Huffman code')
            decode = -1
        end function decode

        !> Append one byte to the output.
        subroutine put_byte(b)
            integer, intent(in) :: b  !! byte value 0..255
            ! Inline 0..255 -> int8 (two's complement), avoiding a call per byte.
            win(iand(total, win_mask)) = int(b - shiftl(shiftr(b, 7), 8), int8)
            total = total + 1
        end subroutine put_byte

        !> Send everything not yet written to the sink.
        subroutine flush()
            integer :: s, e
            if (total == flushed) return
            s = int(iand(flushed, win_mask))
            e = int(iand(total, win_mask))
            if (s < e) then
                call sink%put(win(s:e - 1), err)
            else
                call sink%put(win(s:win_size - 1), err)
                if (err%ok() .and. e > 0) call sink%put(win(0:e - 1), err)
            end if
            flushed = total
        end subroutine flush

        !> Block type 0: LEN, NLEN and raw bytes, starting on a byte boundary.
        !> Bytes already in the bit buffer are taken first; the rest are
        !> copied straight from the input buffer in slices.
        subroutine stored_block()
            integer :: n, nlen, k, s
            call drop(mod(bitcnt, 8))
            n = getbits(16)
            nlen = getbits(16)
            if (.not. err%ok()) return
            if (n /= ieor(nlen, 65535)) then
                call fail('stored block length check failed')
                return
            end if
            do while (n > 0 .and. bitcnt >= 8)
                call put_byte(getbits(8))
                if (.not. err%ok()) return
                n = n - 1
            end do
            do while (n > 0)
                if (total - flushed >= max_dist) then
                    call flush()
                    if (.not. err%ok()) return
                end if
                if (in_pos > in_len) then
                    if (.not. in_eof) then
                        call source%read(inbuf, in_len, err)
                        in_pos = 1
                        if (.not. err%ok()) return
                    end if
                    if (in_eof .or. in_len == 0) then
                        in_eof = .true.
                        in_len = 0
                        call fail('unexpected end of data')
                        return
                    end if
                end if
                s = int(iand(total, win_mask))
                k = min(n, in_len - in_pos + 1, win_size - s, max_dist - int(total - flushed))
                win(s : s + k - 1) = inbuf(in_pos : in_pos + k - 1)
                in_pos = in_pos + k
                total = total + k
                n = n - k
            end do
        end subroutine stored_block

        !> Decode literals and length/distance pairs until end of block.
        subroutine codes_block(lc, dc)
            type(huffman), intent(in) :: lc  !! literal/length code
            type(huffman), intent(in) :: dc  !! distance code
            integer :: length, d, k, s, src, e, n
            integer :: dd, first
            integer(int8) :: b8(8)  ! one 8-byte chunk (a fixed-size copy compiles to one load and store)
            do
                if (bitcnt < max_bits) call need(max_bits)
                e = lc%op(int(iand(bitbuf, int(fast_size - 1, int64))))
                if (e /= 0) then
                    call drop(iand(e, 15))
                else
                    e = op_entry(decode(lc), code_litlen)
                end if
                if (failed) return
                if (e < shiftl(op_base, 24)) then
                    call put_byte(iand(shiftr(e, 8), 255))
                else if (e >= shiftl(op_end, 24)) then
                    if (e >= shiftl(op_invalid, 24)) call fail('invalid length symbol')
                    return
                else
                    ! 33 bits cover the rest of the pair: the length's extra bits
                    ! (up to 5), a distance code (15) and its extra bits (13).
                    if (bitcnt < 33) call need(33)
                    n = iand(shiftr(e, 4), 15)
                    length = iand(shiftr(e, 8), 65535) + int(iand(bitbuf, shiftl(1_int64, n) - 1))
                    call drop(n)
                    e = dc%op(int(iand(bitbuf, int(fast_size - 1, int64))))
                    if (e /= 0) then
                        call drop(iand(e, 15))
                    else
                        e = op_entry(decode(dc), code_dist)
                    end if
                    if (failed) return
                    if (shiftr(e, 24) /= op_base) then
                        call fail('invalid distance symbol')
                        return
                    end if
                    n = iand(shiftr(e, 4), 15)
                    d = iand(shiftr(e, 8), 65535) + int(iand(bitbuf, shiftl(1_int64, n) - 1))
                    call drop(n)
                    if (failed) return
                    if (d > total) then
                        call fail('distance too far back')
                        return
                    end if
                    s = int(iand(total, win_mask))
                    src = int(iand(total - d, win_mask))
                    if (d >= 8 .and. s + length + 8 <= win_size .and. src + length + 8 <= win_size) then
                        ! Copy 8 bytes at a time. With d >= 8 every byte read was
                        ! written before, even when the ranges overlap. The last
                        ! chunk may write up to 7 bytes past the match, into
                        ! window slots holding the oldest data, which is neither
                        ! unflushed nor within max_dist.
                        do k = 0, length - 1, 8
                            b8 = win(src + k:src + k + 7)
                            win(s + k:s + k + 7) = b8
                        end do
                        total = total + length
                    else if (d < 8 .and. s >= d .and. s + length + 8 <= win_size) then
                        ! Short distance: the output repeats with period d, so any
                        ! multiple of d is an equally valid distance once enough bytes
                        ! are written. Copy byte by byte until distance dd (the first
                        ! multiple of d that is at least 8) reaches only output of this
                        ! match or the d bytes it repeats, then 8 bytes at a time from
                        ! dd back.
                        dd = d * ((7 + d) / d)
                        first = min(length, dd - d)
                        do k = 0, first - 1
                            win(s + k) = win(s + k - d)
                        end do
                        do k = first, length - 1, 8
                            b8 = win(s + k - dd:s + k - dd + 7)
                            win(s + k:s + k + 7) = b8
                        end do
                        total = total + length
                    else if (s + length <= win_size .and. src + length <= win_size) then
                        ! No wrap-around: index directly. (Copying forward byte by
                        ! byte also handles overlapping runs; a slice assignment
                        ! would go through a temporary.)
                        do k = 0, length - 1
                            win(s + k) = win(src + k)
                        end do
                        total = total + length
                    else
                        do k = 1, length
                            win(iand(total, win_mask)) = win(iand(total - d, win_mask))
                            total = total + 1
                        end do
                    end if
                end if
                if (total - flushed >= max_dist) then
                    call flush()
                    if (.not. err%ok()) return
                end if
            end do
        end subroutine codes_block

        !> Read a dynamic block's code descriptions into `lit` and `dist`.
        subroutine dynamic_header()
            integer :: hlit, hdist, hclen, k, n, sym, rep, prev
            integer :: lengths(0:318)
            type(huffman) :: cl
            hlit = getbits(5) + 257
            hdist = getbits(5) + 1
            hclen = getbits(4) + 4
            if (.not. err%ok()) return
            if (hlit > 286 .or. hdist > 30) then
                call fail('too many length or distance symbols')
                return
            end if
            lengths = 0
            do k = 1, hclen
                lengths(clen_order(k)) = getbits(3)
            end do
            if (.not. err%ok()) return
            if (build(cl, lengths(0:18), .true.) /= 0) then
                call fail('invalid code-length code')
                return
            end if
            lengths = 0
            n = 0
            do while (n < hlit + hdist)
                sym = decode(cl)
                if (.not. err%ok()) return
                if (sym < 16) then
                    lengths(n) = sym
                    n = n + 1
                    cycle
                end if
                select case (sym)
                case (16)
                    if (n == 0) then
                        call fail('repeat with no previous length')
                        return
                    end if
                    prev = lengths(n - 1)
                    rep = 3 + getbits(2)
                case (17)
                    prev = 0
                    rep = 3 + getbits(3)
                case default
                    prev = 0
                    rep = 11 + getbits(7)
                end select
                if (.not. err%ok()) return
                if (n + rep > hlit + hdist) then
                    call fail('too many code lengths')
                    return
                end if
                lengths(n : n + rep - 1) = prev
                n = n + rep
            end do
            if (lengths(256) == 0) then
                call fail('no end-of-block code')
                return
            end if
            if (build(lit, lengths(0 : hlit - 1), .false., code_litlen) /= 0) then
                call fail('invalid literal/length code')
                return
            end if
            if (build(dist, lengths(hlit : hlit + hdist - 1), .false., code_dist) /= 0) then
                call fail('invalid distance code')
                return
            end if
        end subroutine dynamic_header

    end subroutine inflate

    !> Build a canonical Huffman code from code lengths.
    !>
    !> Returns 0 if the code is usable, nonzero if not. Over-subscribed codes
    !> are always rejected. Incomplete codes are rejected, except (as in zlib)
    !> a single code of length 1, or no codes at all for literal/length and
    !> distance codes (an unused code then fails when decoded).
    integer function build(h, lengths, complete, table)
        type(huffman), intent(out) :: h  !! the code
        integer, intent(in) :: lengths(0:)  !! code length of each symbol (0 = unused)
        logical, intent(in) :: complete  !! true for the code-length code, which must be complete
        integer, intent(in), optional :: table  !! code_litlen or code_dist: also fill `h%op`
        integer :: kind, entry
        integer :: offs(1:max_bits + 1), next(1:max_bits)
        integer :: s, l, left, code, r, i, c, n_codes

        h%count = 0
        do s = 0, size(lengths) - 1
            h%count(lengths(s)) = h%count(lengths(s)) + 1
        end do
        h%count(0) = 0
        n_codes = sum(h%count(1:max_bits))
        if (n_codes == 0) then
            build = merge(1, 0, complete)
            return
        end if

        left = 1
        do l = 1, max_bits
            left = 2 * left - h%count(l)
            if (left < 0) then
                build = -1
                return
            end if
        end do
        if (left > 0 .and. (complete .or. .not. (n_codes == 1 .and. h%count(1) == 1))) then
            build = 1
            return
        end if

        offs(1) = 0
        do l = 1, max_bits
            offs(l + 1) = offs(l) + h%count(l)
        end do
        do s = 0, size(lengths) - 1
            if (lengths(s) /= 0) then
                h%symbol(offs(lengths(s))) = s
                offs(lengths(s)) = offs(lengths(s)) + 1
            end if
        end do

        ! Canonical codes, then the bit-reversed fast lookup table.
        code = 0
        do l = 1, max_bits
            code = shiftl(code + h%count(l - 1), 1)
            next(l) = code
        end do
        kind = code_plain
        if (present(table)) kind = table
        h%fast = 0
        h%op = 0
        do s = 0, size(lengths) - 1
            l = lengths(s)
            if (l == 0) cycle
            c = next(l)
            next(l) = next(l) + 1
            if (l > fast_bits) cycle
            r = 0
            do i = 1, l
                r = ior(shiftl(r, 1), iand(c, 1))
                c = shiftr(c, 1)
            end do
            do i = r, fast_size - 1, shiftl(1, l)
                h%fast(i) = s * 16 + l
            end do
            if (kind /= code_plain) then
                entry = op_entry(s, kind) + l
                do i = r, fast_size - 1, shiftl(1, l)
                    h%op(i) = entry
                end do
            end if
        end do
        build = 0
    end function build

    !> Combined table entry for symbol `sym` of a literal/length or distance
    !> code, without the code length (bits 0-3, added by the caller):
    !> kind*2**24 + value*2**8 + extra_bits*16. A literal's value is the byte,
    !> a length's or distance's value is its base. Symbols that are not
    !> valid (including -1, from a failed decode) give kind op_invalid.
    pure integer(int32) function op_entry(sym, table)
        integer, intent(in) :: sym  !! the decoded symbol
        integer, intent(in) :: table  !! code_litlen or code_dist
        integer :: kind, val, extra
        kind = op_invalid
        val = 0
        extra = 0
        if (table == code_litlen) then
            if (sym >= 0 .and. sym < 256) then
                kind = op_literal
                val = sym
            else if (sym == 256) then
                kind = op_end
            else if (sym >= 257 .and. sym <= 285) then
                kind = op_base
                val = len_base(sym)
                extra = len_extra(sym)
            end if
        else if (sym >= 0 .and. sym <= 29) then
            kind = op_base
            val = dist_base(sym)
            extra = dist_extra(sym)
        end if
        op_entry = shiftl(kind, 24) + shiftl(val, 8) + shiftl(extra, 4)
    end function op_entry

    !> The fixed literal/length and distance codes of block type 1.
    subroutine build_fixed(lit, dist)
        type(huffman), intent(out) :: lit  !! fixed literal/length code
        type(huffman), intent(out) :: dist  !! fixed distance code
        integer :: lengths(0:287), status
        lengths(0:143) = 8
        lengths(144:255) = 9
        lengths(256:279) = 7
        lengths(280:287) = 8
        status = build(lit, lengths, .false., code_litlen)
        ! All 32 distance codes (30 and 31 are invalid if used), so the code is complete.
        lengths(0:31) = 5
        status = build(dist, lengths(0:31), .false., code_dist)
    end subroutine build_fixed

end module zip_inflate
