!> Finite State Entropy (tANS) tables for Zstandard (RFC 8878, section 4.1).
!>
!> FSE codes literal lengths, match lengths and offsets, and the weights of
!> Huffman codes. A code is described by its accuracy log `L` and the
!> "normalized count" of each symbol: a share of the 2**L table states (-1
!> marks a symbol rarer than 1/2**L, which still gets one state). This
!> module reads and writes those descriptions and builds the decoding and
!> encoding tables from them. The per-symbol work of encoding and decoding
!> lives in the codecs themselves, where it can be inlined.
!>
!> Ported from the reference implementation's `entropy_common.c`,
!> `fse_decompress.c` and `fse_compress.c` (https://github.com/facebook/zstd,
!> BSD licence, Copyright (c) Meta Platforms, Inc. and affiliates).
module zip_fse
    use zip_kinds, only: int8, int64
    use zip_zstd_tables, only: highbit
    implicit none
    private

    public :: fse_dtable, fse_ctable
    public :: fse_read_ncount, fse_build_dtable
    public :: fse_optimal_table_log, fse_normalize, fse_write_ncount, fse_build_ctable, fse_bit_cost

    integer, parameter, public :: fse_min_log = 5    !! smallest accuracy log
    integer, parameter, public :: fse_max_log = 9    !! largest accuracy log Zstandard uses
    integer, parameter, public :: fse_max_symbol = 63   !! table arrays hold symbols 0..63
    integer, parameter, public :: fse_ncount_bound = 512   !! largest written description, in bytes

    !> Decoding table: for each state, the symbol, how many bits to read, and
    !> the base of the next state (next = new_state + those bits).
    type :: fse_dtable
        integer :: table_log = 0
        integer :: symbol(0:2**fse_max_log - 1) = 0
        integer :: nbits(0:2**fse_max_log - 1) = 0
        integer :: new_state(0:2**fse_max_log - 1) = 0
    end type fse_dtable

    !> Encoding table (the reference's FSE_CTable). States run from
    !> 2**table_log to 2**(table_log+1)-1.
    type :: fse_ctable
        integer :: table_log = 0
        integer :: max_symbol = 0
        integer :: state_table(0:2**fse_max_log - 1) = 0   !! next state, by cumulative position
        integer :: delta_nbbits(0:fse_max_symbol) = 0      !! (bits << 16) - threshold, per symbol
        integer :: delta_find_state(0:fse_max_symbol) = 0  !! offset into state_table, per symbol
    end type fse_ctable

contains

    ! ------------------------------------------------------------------------
    ! decoding side
    ! ------------------------------------------------------------------------

    !> Read an FSE table description starting at buf(p).
    !>
    !> `max_symbol` is the largest symbol the caller allows; on return it is
    !> the largest symbol described. `ok` is false if the description is
    !> malformed, uses too large an accuracy log or symbol, or runs past
    !> buf(p + avail - 1).
    pure subroutine fse_read_ncount(buf, p, avail, max_log, norm, max_symbol, table_log, nbytes, ok)
        integer(int8), intent(in) :: buf(:)  !! the data
        integer, intent(in) :: p  !! index of the description's first byte
        integer, intent(in) :: avail  !! number of bytes available from p
        integer, intent(in) :: max_log  !! largest accuracy log allowed
        integer, intent(out) :: norm(0:)  !! normalized counts, by symbol (0 for unused symbols)
        integer, intent(inout) :: max_symbol  !! in: largest symbol allowed; out: largest symbol described
        integer, intent(out) :: table_log  !! the accuracy log
        integer, intent(out) :: nbytes  !! size of the description in bytes
        logical, intent(out) :: ok  !! false if the description is invalid
        integer :: bitpos, remaining, threshold, nbits, s, v, cnt, mx, r
        logical :: prev0

        ok = .false.
        nbytes = 0
        table_log = 0
        norm = 0
        if (avail < 1) return
        bitpos = 0
        table_log = peek(4) + fse_min_log
        bitpos = 4
        if (table_log > max_log) return
        remaining = 2**table_log + 1
        threshold = 2**table_log
        nbits = table_log + 1
        s = 0
        prev0 = .false.
        do while (remaining > 1)
            if (prev0) then
                ! Runs of zero-probability symbols: 2-bit counts, 3 meaning "and more".
                do
                    r = peek(2)
                    bitpos = bitpos + 2
                    s = s + r
                    if (r /= 3) exit
                    if (s > max_symbol) return
                end do
            end if
            if (s > max_symbol) return
            mx = 2 * threshold - 1 - remaining
            v = peek(nbits)
            if (iand(v, threshold - 1) < mx) then
                cnt = iand(v, threshold - 1)
                bitpos = bitpos + nbits - 1
            else
                cnt = iand(v, 2 * threshold - 1)
                if (cnt >= threshold) cnt = cnt - mx
                bitpos = bitpos + nbits
            end if
            cnt = cnt - 1
            remaining = remaining - abs(cnt)
            norm(s) = cnt
            s = s + 1
            prev0 = cnt == 0
            if (remaining < threshold) then
                if (remaining <= 1) exit
                nbits = highbit(remaining) + 1
                threshold = 2**(nbits - 1)
            end if
        end do
        if (remaining /= 1) return
        ! A single symbol owning the whole table is not a valid FSE code.
        if (norm(s - 1) == 2**table_log) return
        max_symbol = s - 1
        nbytes = (bitpos + 7) / 8
        ok = nbytes <= avail

    contains

        !> The next n bits (n <= 16), reading zeros past the available bytes.
        pure integer function peek(n)
            integer, intent(in) :: n  !! number of bits
            integer :: k, byte_idx, acc
            acc = 0
            byte_idx = bitpos / 8
            do k = 0, 2
                if (byte_idx + k < avail) acc = ior(acc, shiftl(iand(int(buf(p + byte_idx + k)), 255), 8 * k))
            end do
            peek = iand(shiftr(acc, mod(bitpos, 8)), 2**n - 1)
        end function peek

    end subroutine fse_read_ncount

    !> Build the decoding table of a normalized distribution.
    !>
    !> `ok` is false if the counts do not fill the table exactly.
    pure subroutine fse_build_dtable(norm, max_symbol, table_log, dt, ok)
        integer, intent(in) :: norm(0:)  !! normalized counts (sum of |count| must be 2**table_log)
        integer, intent(in) :: max_symbol  !! largest symbol
        integer, intent(in) :: table_log  !! accuracy log, at most fse_max_log
        type(fse_dtable), intent(inout) :: dt  !! the table
        logical, intent(out) :: ok  !! false if the distribution is invalid
        integer :: table_size, high, step, mask, pos, s, i, u, nxt, total
        integer :: symbol_next(0:fse_max_symbol)

        ok = .false.
        if (table_log > fse_max_log .or. max_symbol > fse_max_symbol) return
        table_size = 2**table_log
        total = 0
        do s = 0, max_symbol
            if (norm(s) < -1) return
            total = total + abs(norm(s))
        end do
        if (total /= table_size) return
        dt%table_log = table_log
        high = table_size - 1
        ! Symbols with "less than one" probability take the last states.
        do s = 0, max_symbol
            if (norm(s) == -1) then
                dt%symbol(high) = s
                high = high - 1
                symbol_next(s) = 1
            else
                symbol_next(s) = norm(s)
            end if
        end do
        ! Spread the other symbols over the table.
        step = shiftr(table_size, 1) + shiftr(table_size, 3) + 3
        mask = table_size - 1
        pos = 0
        do s = 0, max_symbol
            do i = 1, norm(s)
                dt%symbol(pos) = s
                pos = iand(pos + step, mask)
                do while (pos > high)
                    pos = iand(pos + step, mask)
                end do
            end do
        end do
        if (pos /= 0) return
        do u = 0, table_size - 1
            s = dt%symbol(u)
            nxt = symbol_next(s)
            symbol_next(s) = nxt + 1
            dt%nbits(u) = table_log - highbit(nxt)
            dt%new_state(u) = shiftl(nxt, dt%nbits(u)) - table_size
        end do
        ok = .true.
    end subroutine fse_build_dtable

    ! ------------------------------------------------------------------------
    ! encoding side
    ! ------------------------------------------------------------------------

    !> Accuracy log to use for `src_size` symbols with largest symbol
    !> `max_symbol` (the reference's FSE_optimalTableLog, minus = 2).
    pure integer function fse_optimal_table_log(max_log, src_size, max_symbol) result(tl)
        integer, intent(in) :: max_log  !! largest accuracy log allowed
        integer, intent(in) :: src_size  !! number of symbols to code (> 1)
        integer, intent(in) :: max_symbol  !! largest symbol
        integer :: max_bits_src, min_bits
        max_bits_src = highbit(max(src_size - 1, 1)) - 2
        min_bits = min(highbit(src_size) + 1, highbit(max(max_symbol, 1)) + 2)
        tl = max_log
        if (max_bits_src < tl) tl = max_bits_src
        if (min_bits > tl) tl = min_bits
        tl = max(fse_min_log, min(tl, fse_max_log))
    end function fse_optimal_table_log

    !> Normalize symbol counts to a total of 2**table_log (FSE_normalizeCount).
    !>
    !> With `use_low_prob`, very rare symbols get -1 ("less than one").
    !> `ok` is false if no valid distribution was found.
    pure subroutine fse_normalize(count, total, table_log, max_symbol, use_low_prob, norm, ok)
        integer, intent(in) :: count(0:)  !! symbol counts
        integer, intent(in) :: total  !! sum of count(0:max_symbol)
        integer, intent(in) :: table_log  !! accuracy log
        integer, intent(in) :: max_symbol  !! largest symbol
        logical, intent(in) :: use_low_prob  !! allow -1 counts
        integer, intent(out) :: norm(0:)  !! normalized counts
        logical, intent(out) :: ok  !! false on failure
        integer, parameter :: rtb(0:7) = [0, 473195, 504333, 520860, 550000, 700000, 750000, 830000]
        integer :: s, still, largest, largest_p, low_threshold, low_prob, proba, scale
        integer(int64) :: step, vstep, cs

        ok = .false.
        norm = 0
        low_prob = merge(-1, 1, use_low_prob)
        scale = 62 - table_log
        step = shiftl(1_int64, 62) / total
        vstep = shiftl(1_int64, scale - 20)
        still = 2**table_log
        largest = 0
        largest_p = 0
        low_threshold = shiftr(total, table_log)
        do s = 0, max_symbol
            if (count(s) == total) then
                ok = .true.   ! a single symbol: RLE, handled by the caller
                return
            end if
            if (count(s) == 0) cycle
            if (count(s) <= low_threshold) then
                norm(s) = low_prob
                still = still - 1
            else
                cs = count(s) * step
                proba = int(shiftr(cs, scale))
                if (proba < 8) then
                    if (cs - shiftl(int(proba, int64), scale) > vstep * rtb(proba)) proba = proba + 1
                end if
                if (proba > largest_p) then
                    largest_p = proba
                    largest = s
                end if
                norm(s) = proba
                still = still - proba
            end if
        end do
        if (-still >= shiftr(norm(largest), 1)) then
            call normalize_m2(count, total, table_log, max_symbol, low_prob, norm, ok)
        else
            norm(largest) = norm(largest) + still
            ok = .true.
        end if
    end subroutine fse_normalize

    !> Second normalization method, for distributions where the first one
    !> over-allocates (FSE_normalizeM2).
    pure subroutine normalize_m2(count, total_in, table_log, max_symbol, low_prob, norm, ok)
        integer, intent(in) :: count(0:)  !! symbol counts
        integer, intent(in) :: total_in  !! sum of the counts
        integer, intent(in) :: table_log  !! accuracy log
        integer, intent(in) :: max_symbol  !! largest symbol
        integer, intent(in) :: low_prob  !! count given to very rare symbols (-1 or 1)
        integer, intent(inout) :: norm(0:)  !! normalized counts
        logical, intent(out) :: ok  !! false on failure
        integer, parameter :: not_yet = -2
        integer :: s, distributed, to_distribute, low_threshold, max_v, max_c
        integer(int64) :: total, low_one, vstep_log, mid, rstep, tmp_total, e
        integer :: s_start, s_end

        ok = .false.
        total = total_in
        distributed = 0
        low_threshold = shiftr(total_in, table_log)
        low_one = shiftr(total * 3, table_log + 1)
        do s = 0, max_symbol
            if (count(s) == 0) then
                norm(s) = 0
            else if (count(s) <= low_threshold) then
                norm(s) = low_prob
                distributed = distributed + 1
                total = total - count(s)
            else if (count(s) <= low_one) then
                norm(s) = 1
                distributed = distributed + 1
                total = total - count(s)
            else
                norm(s) = not_yet
            end if
        end do
        to_distribute = 2**table_log - distributed
        if (to_distribute == 0) then
            ok = .true.
            return
        end if
        if (total / to_distribute > low_one) then
            low_one = (total * 3) / (to_distribute * 2)
            do s = 0, max_symbol
                if (norm(s) == not_yet .and. count(s) <= low_one) then
                    norm(s) = 1
                    distributed = distributed + 1
                    total = total - count(s)
                end if
            end do
            to_distribute = 2**table_log - distributed
        end if
        if (distributed == max_symbol + 1) then
            max_v = 0
            max_c = 0
            do s = 0, max_symbol
                if (count(s) > max_c) then
                    max_v = s
                    max_c = count(s)
                end if
            end do
            norm(max_v) = norm(max_v) + to_distribute
            ok = .true.
            return
        end if
        if (total == 0) then
            s = 0
            do while (to_distribute > 0)
                if (norm(s) > 0) then
                    to_distribute = to_distribute - 1
                    norm(s) = norm(s) + 1
                end if
                s = mod(s + 1, max_symbol + 1)
            end do
            ok = .true.
            return
        end if
        vstep_log = 62 - table_log
        mid = shiftl(1_int64, vstep_log - 1) - 1
        rstep = (shiftl(1_int64, vstep_log) * to_distribute + mid) / total
        tmp_total = mid
        do s = 0, max_symbol
            if (norm(s) == not_yet) then
                e = tmp_total + count(s) * rstep
                s_start = int(shiftr(tmp_total, vstep_log))
                s_end = int(shiftr(e, vstep_log))
                if (s_end - s_start < 1) return
                norm(s) = s_end - s_start
                tmp_total = e
            end if
        end do
        ok = .true.
    end subroutine normalize_m2

    !> Write the description of a normalized distribution (FSE_writeNCount).
    subroutine fse_write_ncount(norm, max_symbol, table_log, out, n)
        integer, intent(in) :: norm(0:)  !! normalized counts
        integer, intent(in) :: max_symbol  !! largest symbol
        integer, intent(in) :: table_log  !! accuracy log
        integer(int8), intent(out) :: out(:)  !! receives the description (fse_ncount_bound bytes suffice)
        integer, intent(out) :: n  !! its size in bytes
        integer(int64) :: bits
        integer :: bitcount, remaining, threshold, nbits, s, start, cnt, mx
        logical :: prev0

        n = 0
        bits = table_log - fse_min_log
        bitcount = 4
        remaining = 2**table_log + 1
        threshold = 2**table_log
        nbits = table_log + 1
        s = 0
        prev0 = .false.
        do while (s <= max_symbol .and. remaining > 1)
            if (prev0) then
                start = s
                do while (s <= max_symbol)
                    if (norm(s) /= 0) exit
                    s = s + 1
                end do
                if (s > max_symbol) exit
                do while (s >= start + 3)
                    start = start + 3
                    call add(3, 2)
                end do
                call add(s - start, 2)
            end if
            cnt = norm(s)
            s = s + 1
            mx = 2 * threshold - 1 - remaining
            remaining = remaining - abs(cnt)
            cnt = cnt + 1
            if (cnt >= threshold) cnt = cnt + mx
            if (cnt < mx) then
                call add(cnt, nbits - 1)
            else
                call add(cnt, nbits)
            end if
            prev0 = cnt == 1
            do while (remaining < threshold)
                nbits = nbits - 1
                threshold = shiftr(threshold, 1)
            end do
        end do
        do while (bitcount > 0)
            n = n + 1
            out(n) = int(iand(bits, 255_int64) - shiftl(shiftr(iand(bits, 255_int64), 7), 8), int8)
            bits = shiftr(bits, 8)
            bitcount = bitcount - 8
        end do

    contains

        !> Append the low k bits of v, writing whole bytes as they fill.
        subroutine add(v, k)
            integer, intent(in) :: v  !! the value
            integer, intent(in) :: k  !! number of bits
            integer :: b
            bits = ior(bits, shiftl(int(v, int64), bitcount))
            bitcount = bitcount + k
            do while (bitcount >= 8)
                b = int(iand(bits, 255_int64))
                n = n + 1
                out(n) = int(b - shiftl(shiftr(b, 7), 8), int8)
                bits = shiftr(bits, 8)
                bitcount = bitcount - 8
            end do
        end subroutine add

    end subroutine fse_write_ncount

    !> Build the encoding table of a normalized distribution (FSE_buildCTable).
    pure subroutine fse_build_ctable(norm, max_symbol, table_log, ct)
        integer, intent(in) :: norm(0:)  !! normalized counts
        integer, intent(in) :: max_symbol  !! largest symbol
        integer, intent(in) :: table_log  !! accuracy log
        type(fse_ctable), intent(inout) :: ct  !! the table
        integer :: table_size, high, step, mask, pos, s, i, u, total, max_bits_out
        integer :: cumul(0:fse_max_symbol + 1), table_symbol(0:2**fse_max_log - 1)

        table_size = 2**table_log
        ct%table_log = table_log
        ct%max_symbol = max_symbol
        high = table_size - 1
        cumul(0) = 0
        do u = 1, max_symbol + 1
            if (norm(u - 1) == -1) then
                cumul(u) = cumul(u - 1) + 1
                table_symbol(high) = u - 1
                high = high - 1
            else
                cumul(u) = cumul(u - 1) + norm(u - 1)
            end if
        end do
        step = shiftr(table_size, 1) + shiftr(table_size, 3) + 3
        mask = table_size - 1
        pos = 0
        do s = 0, max_symbol
            do i = 1, norm(s)
                table_symbol(pos) = s
                pos = iand(pos + step, mask)
                do while (pos > high)
                    pos = iand(pos + step, mask)
                end do
            end do
        end do
        do u = 0, table_size - 1
            s = table_symbol(u)
            ct%state_table(cumul(s)) = table_size + u
            cumul(s) = cumul(s) + 1
        end do
        total = 0
        do s = 0, max_symbol
            select case (norm(s))
            case (0)
                ct%delta_nbbits(s) = shiftl(table_log + 1, 16) - table_size
                ct%delta_find_state(s) = 0
            case (-1, 1)
                ct%delta_nbbits(s) = shiftl(table_log, 16) - table_size
                ct%delta_find_state(s) = total - 1
                total = total + 1
            case default
                max_bits_out = table_log - highbit(norm(s) - 1)
                ct%delta_nbbits(s) = shiftl(max_bits_out, 16) - shiftl(norm(s), max_bits_out)
                ct%delta_find_state(s) = total - norm(s)
                total = total + norm(s)
            end select
        end do
    end subroutine fse_build_ctable

    !> Approximate cost of coding `sym` with table `ct`, in 1/256 bits
    !> (FSE_bitCost); (table_log + 1) * 256 or more means "cannot code".
    pure integer function fse_bit_cost(ct, sym)
        type(fse_ctable), intent(in) :: ct  !! the table
        integer, intent(in) :: sym  !! the symbol
        integer :: min_nbits, threshold, delta
        if (sym > ct%max_symbol) then
            fse_bit_cost = shiftl(ct%table_log + 1, 8)
            return
        end if
        min_nbits = shiftr(ct%delta_nbbits(sym), 16)
        threshold = shiftl(min_nbits + 1, 16)
        delta = threshold - (ct%delta_nbbits(sym) + 2**ct%table_log)
        fse_bit_cost = (min_nbits + 1) * 256 - shiftr(shiftl(delta, 8), ct%table_log)
    end function fse_bit_cost

end module zip_fse
