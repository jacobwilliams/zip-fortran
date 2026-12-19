!> DEFLATE compression (RFC 1951).
!>
!> Streaming: input is pulled from a `byte_source` into a 64 KiB sliding
!> window and compressed output is pushed to a `byte_sink`, so memory use is
!> fixed whatever the size of the data.
!>
!> Matching follows zlib's design: hash chains over a 32 KiB history, greedy
!> matching for levels 1-3 and lazy matching for levels 4-9, with zlib's
!> per-level search limits. Strings are hashed on 4 bytes rather than zlib's
!> 3, which is faster and compresses slightly better. Level 0 writes stored
!> blocks only.
!>
!> Symbols are collected into blocks of up to 16384; each block is written
!> as stored, fixed-Huffman or dynamic-Huffman data, whichever is smallest.
!> Dynamic codes are optimal Huffman codes limited to 15 bits.
module zip_deflate
    use zip_kinds, only: int8, int32, int64
    use zip_errors, only: zip_error, ZIP_ERR_ARGUMENT
    use zip_stream, only: byte_source, byte_sink
    use zip_bytes, only: to_int8
    use zip_huffman, only: len_base, len_extra, dist_base, dist_extra, clen_order, &
                           length_symbol, distance_symbol, reversed_codes, huffman_lengths
    implicit none
    private

    public :: deflate

    integer, parameter :: wsize = 32768                     !! history size
    integer, parameter :: wmask = wsize - 1
    !> The window buffer holds 8 histories: sliding (moving the last 32 KiB
    !> down and rebasing the hash tables) then happens every 224 KiB of input
    !> instead of every 32 KiB.
    integer, parameter :: win_buf = 8 * wsize
    integer, parameter :: slide_by = win_buf - wsize        !! positions drop by this much in a slide
    integer, parameter :: min_match = 3
    integer, parameter :: max_match = 258
    integer, parameter :: min_lookahead = max_match + min_match + 1
    integer, parameter :: max_dist = wsize - min_lookahead  !! farthest match considered (as zlib)
    integer, parameter :: hash_bits = 16
    integer, parameter :: hash_size = 2**hash_bits
    !> True on little-endian machines (sets which end of a loaded word is the first byte).
    logical, parameter :: little_endian = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1
    integer, parameter :: lit_bufsize = 16384               !! symbols per block
    integer, parameter :: too_far = 4096                    !! length-3 matches farther than this are not worth it
    integer, parameter :: out_size = 65536                  !! output buffer
    integer, parameter :: max_stored = 65535                !! largest stored block

    !> zlib's tuning per level 1..9 (except level 1's chain, 2 instead of 4:
    !> with the 4-byte hash it still compresses better than zlib's level 1):
    !> reduce the search when a match of
    !> `good` is found, lazy-match only below `lazy` (levels 1-3: insert
    !> strings only for matches up to `lazy`), stop at `nice`, follow at
    !> most `chain` hash-chain links.
    integer, parameter :: cfg_good(9)  = [4, 4, 4, 4, 8, 8, 8, 32, 32]
    integer, parameter :: cfg_lazy(9)  = [4, 5, 6, 4, 16, 16, 32, 128, 258]
    integer, parameter :: cfg_nice(9)  = [8, 16, 32, 16, 32, 128, 128, 258, 258]
    integer, parameter :: cfg_chain(9) = [2, 8, 32, 16, 32, 128, 256, 1024, 4096]

contains

    !> Compress everything from `source` into a raw DEFLATE stream in `sink`.
    subroutine deflate(source, sink, level, err)
        class(byte_source), intent(inout) :: source  !! uncompressed data
        class(byte_sink), intent(inout) :: sink  !! receives the compressed stream
        integer, intent(in) :: level  !! 0 (store only) .. 9 (best compression)
        type(zip_error), intent(inout) :: err  !! set on failure

        integer(int8), allocatable :: win(:), outbuf(:)
        integer(int32), allocatable :: head(:), prev(:), sym_lit(:), sym_dist(:)
        integer :: n_sym, out_n, bitcnt
        integer(int64) :: bitbuf
        integer :: strstart, lookahead, block_start, match_start, match_length
        integer :: prev_length, prev_match
        integer :: good, lazy, nice, chain
        logical :: eof, match_available
        integer :: fixed_ll(0:287), fixed_dl(0:29), fixed_lc(0:287), fixed_dc(0:29)
        integer :: len_sym(3:258)  ! length symbol of each match length
        integer :: dist_sym(0:511)  ! distance symbol of d-1 (0..255), then of 256 + (d-1)/128
        integer :: k0

        if (level < 0 .or. level > 9) then
            call err%set(ZIP_ERR_ARGUMENT, 'compression level must be 0..9')
            return
        end if
        allocate(outbuf(out_size))
        out_n = 0
        bitbuf = 0
        bitcnt = 0

        if (level == 0) then
            call store_all()
        else
            ! 8 bytes of padding past the window: the hash reads pos+3 and is
            ! never filled by input.
            allocate(win(0:win_buf + 7), head(0:hash_size - 1), prev(0:wsize - 1), &
                     sym_lit(lit_bufsize), sym_dist(lit_bufsize))
            win = 0
            head = -1
            prev = -1
            good = cfg_good(level)
            lazy = cfg_lazy(level)
            nice = cfg_nice(level)
            chain = cfg_chain(level)
            fixed_ll(0:143) = 8
            fixed_ll(144:255) = 9
            fixed_ll(256:279) = 7
            fixed_ll(280:287) = 8
            fixed_dl = 5
            fixed_lc = reversed_codes(fixed_ll)
            fixed_dc = reversed_codes(fixed_dl)
            len_sym = length_symbol([(k0, k0 = 3, 258)])
            dist_sym(0:255) = distance_symbol([(k0, k0 = 1, 256)])
            dist_sym(256:257) = 0
            dist_sym(258:511) = distance_symbol([(128 * k0 + 1, k0 = 2, 255)])

            strstart = 0
            lookahead = 0
            block_start = 0
            n_sym = 0
            eof = .false.
            match_start = 0
            match_length = min_match - 1
            prev_length = min_match - 1
            match_available = .false.
            call fill_window()
            if (err%ok()) then
                if (level <= 3) then
                    call deflate_fast()
                else
                    call deflate_slow()
                end if
            end if
            if (err%ok()) call flush_block(.true.)
        end if
        if (err%ok()) then
            call align_bits()
            call flush_out()
        end if

    contains

        !> Unsigned value of a byte.
        elemental integer function u(b)
            integer(int8), intent(in) :: b  !! the byte
            u = iand(int(b), 255)
        end function u

        ! ------------------------------------------------------------------
        ! output
        ! ------------------------------------------------------------------

        !> Append one byte to the output buffer.
        subroutine out_byte(b)
            integer, intent(in) :: b  !! value 0..255
            if (out_n == out_size) call flush_out()    ! put_bits can leave it full
            out_n = out_n + 1
            outbuf(out_n) = to_int8(int(b, int32))
        end subroutine out_byte

        !> Send the output buffer to the sink.
        subroutine flush_out()
            if (out_n > 0 .and. err%ok()) call sink%put(outbuf(1:out_n), err)
            out_n = 0
        end subroutine flush_out

        !> Write the low n bits of `value`, least significant first.
        subroutine put_bits(value, n)
            integer, intent(in) :: value  !! bits to write
            integer, intent(in) :: n  !! number of bits (0..28)
            bitbuf = ior(bitbuf, shiftl(int(value, int64), bitcnt))
            bitcnt = bitcnt + n
            if (bitcnt < 32) return
            ! Four whole bytes at a time; at most 31 + 28 bits are ever buffered.
            if (out_n + 4 > out_size) call flush_out()
            outbuf(out_n + 1) = to_int8(int(iand(bitbuf, 255_int64), int32))
            outbuf(out_n + 2) = to_int8(int(iand(shiftr(bitbuf, 8), 255_int64), int32))
            outbuf(out_n + 3) = to_int8(int(iand(shiftr(bitbuf, 16), 255_int64), int32))
            outbuf(out_n + 4) = to_int8(int(iand(shiftr(bitbuf, 24), 255_int64), int32))
            out_n = out_n + 4
            bitbuf = shiftr(bitbuf, 32)
            bitcnt = bitcnt - 32
        end subroutine put_bits

        !> Pad the bit buffer with zeros to a byte boundary and write it out.
        subroutine align_bits()
            if (iand(bitcnt, 7) /= 0) bitcnt = bitcnt + 8 - iand(bitcnt, 7)
            do while (bitcnt >= 8)
                call out_byte(int(iand(bitbuf, 255_int64)))
                bitbuf = shiftr(bitbuf, 8)
                bitcnt = bitcnt - 8
            end do
        end subroutine align_bits

        !> Write stored blocks holding `data` (split at 65535 bytes).
        subroutine put_stored(data, last)
            integer(int8), intent(in) :: data(:)  !! raw bytes
            logical, intent(in) :: last  !! whether the final block of the stream ends here
            integer :: p, n, k, m
            p = 1
            do
                n = min(max_stored, size(data) - p + 1)
                call put_bits(merge(1, 0, last .and. p + n > size(data)), 1)
                call put_bits(0, 2)
                call align_bits()
                call out_byte(iand(n, 255))
                call out_byte(shiftr(n, 8))
                call out_byte(iand(ieor(n, 65535), 255))
                call out_byte(shiftr(ieor(n, 65535), 8))
                k = p
                do while (k < p + n)
                    if (out_n == out_size) call flush_out()
                    m = min(p + n - k, out_size - out_n)
                    outbuf(out_n + 1 : out_n + m) = data(k : k + m - 1)
                    out_n = out_n + m
                    k = k + m
                end do
                p = p + n
                if (p > size(data)) exit
            end do
        end subroutine put_stored

        !> Level 0: copy the input into stored blocks.
        subroutine store_all()
            integer(int8), allocatable :: cur(:), nxt(:)
            integer :: n_cur, n_nxt
            allocate(cur(max_stored), nxt(max_stored))
            call read_full(cur, n_cur)
            do
                if (.not. err%ok()) return
                if (n_cur < max_stored) then
                    n_nxt = 0
                else
                    call read_full(nxt, n_nxt)
                    if (.not. err%ok()) return
                end if
                call put_stored(cur(1:n_cur), n_nxt == 0)
                if (n_nxt == 0) exit
                cur(1:n_nxt) = nxt(1:n_nxt)
                n_cur = n_nxt
            end do
        end subroutine store_all

        !> Fill `buf` as far as the source allows.
        subroutine read_full(buf, n)
            integer(int8), intent(out) :: buf(:)  !! receives the bytes
            integer, intent(out) :: n  !! number of bytes read
            integer :: got
            n = 0
            do while (n < size(buf))
                call source%read(buf(n + 1:), got, err)
                if (got == 0 .or. .not. err%ok()) exit
                n = n + got
            end do
        end subroutine read_full

        ! ------------------------------------------------------------------
        ! window and hashing
        ! ------------------------------------------------------------------

        !> Read input until there is enough lookahead (or the input ends),
        !> sliding the window down when it is full.
        subroutine fill_window()
            integer :: n, room
            do while (lookahead < min_lookahead .and. .not. eof)
                if (strstart >= slide_by + max_dist) call slide()
                room = win_buf - (strstart + lookahead)
                call source%read(win(strstart + lookahead : strstart + lookahead + room - 1), n, err)
                if (.not. err%ok()) return
                if (n == 0) eof = .true.
                lookahead = lookahead + n
            end do
        end subroutine fill_window

        !> Move the upper half of the window down and rebase all positions.
        !> (Plain loops: a slice assignment within one array, or `where`,
        !> can go through a temporary.)
        subroutine slide()
            integer :: k
            do k = 0, wsize - 1
                win(k) = win(k + slide_by)
            end do
            match_start = match_start - slide_by
            strstart = strstart - slide_by
            block_start = block_start - slide_by
            do k = 0, hash_size - 1
                head(k) = merge(head(k) - slide_by, -1_int32, head(k) >= slide_by)
            end do
            do k = 0, wsize - 1
                prev(k) = merge(prev(k) - slide_by, -1_int32, prev(k) >= slide_by)
            end do
        end subroutine slide

        !> Add the string starting at `pos` to the hash chains; return the
        !> previous head of its chain (-1 if none).
        !>
        !> The hash is multiplicative (Knuth's constant) over the 4 bytes at
        !> pos, not zlib's rolling 3-byte hash: it spreads strings more evenly,
        !> so chains hold fewer false candidates. A 3-byte match is then found
        !> only if the 4th byte also matches. Near the end of the input the 4th
        !> byte may be stale, which can only cost a match, never produce a wrong one.
        integer function insert_string(pos)
            integer, intent(in) :: pos  !! window position (needs 3 valid bytes; reads pos+3)
            integer :: h
            integer(int64) :: v
            v = int(ior(ior(u(win(pos)), shiftl(u(win(pos + 1)), 8)), &
                        ior(shiftl(u(win(pos + 2)), 16), shiftl(u(win(pos + 3)), 24))), int64)
            h = int(shiftr(iand(v * 2654435761_int64, 4294967295_int64), 32 - hash_bits))
            insert_string = head(h)
            prev(iand(pos, wmask)) = insert_string
            head(h) = pos
        end function insert_string

        !> Longest match for the string at strstart, following the chain from
        !> `cur`; sets match_start. Returns at most `lookahead`.
        integer function longest_match(cur_in)
            integer, intent(in) :: cur_in  !! first candidate position
            integer :: chain_len
            chain_len = chain
            if (prev_length >= good) chain_len = shiftr(chain_len, 2)
            call find_match(win, prev, strstart, cur_in, prev_length, min(nice, lookahead), &
                            min(max_match, lookahead), chain_len, longest_match, match_start)
            longest_match = min(longest_match, lookahead)
        end function longest_match

        ! ------------------------------------------------------------------
        ! matching strategies (as zlib's deflate_fast / deflate_slow)
        ! ------------------------------------------------------------------

        !> Distance symbol (0..29) of a distance of 1..32768, from `dist_sym`.
        integer function dsym(dist)
            integer, intent(in) :: dist  !! the distance
            if (dist <= 256) then
                dsym = dist_sym(dist - 1)
            else
                dsym = dist_sym(256 + shiftr(dist - 1, 7))
            end if
        end function dsym

        !> Record a literal; true if the symbol buffer is now full.
        logical function tally_lit(c)
            integer, intent(in) :: c  !! byte value
            n_sym = n_sym + 1
            sym_lit(n_sym) = c
            sym_dist(n_sym) = 0
            tally_lit = n_sym == lit_bufsize
        end function tally_lit

        !> Record a match; true if the symbol buffer is now full.
        logical function tally_match(dist, length)
            integer, intent(in) :: dist  !! distance back, 1..32768
            integer, intent(in) :: length  !! match length, 3..258
            n_sym = n_sym + 1
            sym_lit(n_sym) = length
            sym_dist(n_sym) = dist
            tally_match = n_sym == lit_bufsize
        end function tally_match

        !> Greedy matching (levels 1-3).
        subroutine deflate_fast()
            integer :: hash_head, h
            logical :: full
            do
                if (lookahead < min_lookahead) then
                    call fill_window()
                    if (.not. err%ok()) return
                    if (lookahead == 0) exit
                end if
                hash_head = -1
                if (lookahead >= min_match) hash_head = insert_string(strstart)
                if (hash_head >= 0 .and. strstart - hash_head <= max_dist) then
                    prev_length = min_match - 1
                    match_length = longest_match(hash_head)
                end if
                if (match_length >= min_match) then
                    full = tally_match(strstart - match_start, match_length)
                    lookahead = lookahead - match_length
                    if (match_length <= lazy .and. lookahead >= min_match) then
                        match_length = match_length - 1
                        do
                            strstart = strstart + 1
                            h = insert_string(strstart)
                            match_length = match_length - 1
                            if (match_length == 0) exit
                        end do
                        strstart = strstart + 1
                    else
                        strstart = strstart + match_length
                        match_length = 0
                    end if
                else
                    full = tally_lit(u(win(strstart)))
                    lookahead = lookahead - 1
                    strstart = strstart + 1
                end if
                if (full) then
                    call flush_block(.false.)
                    if (.not. err%ok()) return
                end if
            end do
        end subroutine deflate_fast

        !> Lazy matching (levels 4-9): a match is only taken if the next
        !> position does not start a longer one.
        subroutine deflate_slow()
            integer :: hash_head, h, max_insert
            logical :: full
            do
                if (lookahead < min_lookahead) then
                    call fill_window()
                    if (.not. err%ok()) return
                    if (lookahead == 0) exit
                end if
                hash_head = -1
                if (lookahead >= min_match) hash_head = insert_string(strstart)
                prev_length = match_length
                prev_match = match_start
                match_length = min_match - 1
                if (hash_head >= 0 .and. prev_length < lazy .and. strstart - hash_head <= max_dist) then
                    match_length = longest_match(hash_head)
                    if (match_length == min_match .and. strstart - match_start > too_far) match_length = min_match - 1
                end if
                if (prev_length >= min_match .and. match_length <= prev_length) then
                    max_insert = strstart + lookahead - min_match
                    full = tally_match(strstart - 1 - prev_match, prev_length)
                    lookahead = lookahead - (prev_length - 1)
                    prev_length = prev_length - 2
                    do
                        strstart = strstart + 1
                        if (strstart <= max_insert) h = insert_string(strstart)
                        prev_length = prev_length - 1
                        if (prev_length == 0) exit
                    end do
                    match_available = .false.
                    match_length = min_match - 1
                    strstart = strstart + 1
                    if (full) then
                        call flush_block(.false.)
                        if (.not. err%ok()) return
                    end if
                else if (match_available) then
                    full = tally_lit(u(win(strstart - 1)))
                    if (full) then
                        call flush_block(.false.)
                        if (.not. err%ok()) return
                    end if
                    strstart = strstart + 1
                    lookahead = lookahead - 1
                else
                    match_available = .true.
                    strstart = strstart + 1
                    lookahead = lookahead - 1
                end if
            end do
            if (match_available) full = tally_lit(u(win(strstart - 1)))
        end subroutine deflate_slow

        ! ------------------------------------------------------------------
        ! blocks
        ! ------------------------------------------------------------------

        !> Write the collected symbols as one block (stored, fixed or dynamic,
        !> whichever is smallest), then start a new block.
        subroutine flush_block(last)
            logical, intent(in) :: last  !! true for the final block of the stream
            integer :: lf(0:287), df(0:29), ll(0:287), dl(0:29), lc(0:287), dc(0:29)
            integer :: clf(0:18), cll(0:18), clc(0:18)
            integer :: rle_sym(320), rle_extra(320), n_rle
            integer :: k, hlit, hdist, hclen, stored_len, s
            integer(int64) :: dyn_bits, fix_bits, sto_bits, extra_bits

            ! Frequencies.
            lf = 0
            df = 0
            do k = 1, n_sym
                if (sym_dist(k) == 0) then
                    lf(sym_lit(k)) = lf(sym_lit(k)) + 1
                else
                    s = len_sym(sym_lit(k))
                    lf(s) = lf(s) + 1
                    s = dsym(sym_dist(k))
                    df(s) = df(s) + 1
                end if
            end do
            lf(256) = 1

            ! Dynamic codes. As zlib does, make sure each code has at least
            ! two symbols so every code is complete and at least 1 bit long.
            call ensure_two(lf(0:285))
            call ensure_two(df)
            call huffman_lengths(lf(0:285), 15, ll(0:285))
            ll(286:287) = 0
            call huffman_lengths(df, 15, dl)
            hlit = 286
            do while (hlit > 257 .and. ll(hlit - 1) == 0)
                hlit = hlit - 1
            end do
            hdist = 30
            do while (hdist > 1 .and. dl(hdist - 1) == 0)
                hdist = hdist - 1
            end do
            call run_lengths([ll(0:hlit - 1), dl(0:hdist - 1)], rle_sym, rle_extra, n_rle)
            clf = 0
            do k = 1, n_rle
                clf(rle_sym(k)) = clf(rle_sym(k)) + 1
            end do
            call huffman_lengths(clf, 7, cll)
            hclen = 19
            do while (hclen > 4 .and. cll(clen_order(hclen)) == 0)
                hclen = hclen - 1
            end do

            ! Sizes of the three encodings, in bits. lf/df here still hold the
            ! true counts except for the "ensure two" padding, which only adds
            ! symbols that are never written (cost counted is an upper bound).
            extra_bits = 0
            do s = 257, 285
                extra_bits = extra_bits + int(lf(s), int64) * len_extra(s)
            end do
            do s = 0, 29
                extra_bits = extra_bits + int(df(s), int64) * dist_extra(s)
            end do
            dyn_bits = 3 + 14 + 3 * hclen + sum(int(clf, int64) * cll) &
                       + 2 * count(rle_sym(1:n_rle) == 16) + 3 * count(rle_sym(1:n_rle) == 17) &
                       + 7 * count(rle_sym(1:n_rle) == 18) &
                       + sum(int(lf(0:285), int64) * ll(0:285)) + sum(int(df, int64) * dl) + extra_bits
            fix_bits = 3 + sum(int(lf(0:285), int64) * fixed_ll(0:285)) + sum(int(df, int64) * fixed_dl) + extra_bits
            stored_len = strstart - block_start
            if (block_start >= 0) then
                sto_bits = int(max(1, (stored_len + max_stored - 1) / max_stored), int64) * (3 + 7 + 32) &
                           + 8_int64 * stored_len
            else
                sto_bits = huge(0_int64)    ! raw bytes no longer in the window
            end if

            if (sto_bits <= min(dyn_bits, fix_bits)) then
                call put_stored(win(block_start : strstart - 1), last)
            else if (fix_bits <= dyn_bits) then
                call put_bits(merge(1, 0, last), 1)
                call put_bits(1, 2)
                call put_symbols(fixed_ll, fixed_lc, fixed_dl, fixed_dc)
            else
                lc = 0
                dc = 0
                lc(0:285) = reversed_codes(ll(0:285))
                dc = reversed_codes(dl)
                clc = reversed_codes(cll)
                call put_bits(merge(1, 0, last), 1)
                call put_bits(2, 2)
                call put_bits(hlit - 257, 5)
                call put_bits(hdist - 1, 5)
                call put_bits(hclen - 4, 4)
                do k = 1, hclen
                    call put_bits(cll(clen_order(k)), 3)
                end do
                do k = 1, n_rle
                    call put_bits(clc(rle_sym(k)), cll(rle_sym(k)))
                    select case (rle_sym(k))
                    case (16); call put_bits(rle_extra(k), 2)
                    case (17); call put_bits(rle_extra(k), 3)
                    case (18); call put_bits(rle_extra(k), 7)
                    end select
                end do
                call put_symbols(ll, lc, dl, dc)
            end if
            n_sym = 0
            block_start = strstart
        end subroutine flush_block

        !> Write the block's symbols and end-of-block with the given codes.
        subroutine put_symbols(ll, lc, dl, dc)
            integer, intent(in) :: ll(0:)  !! literal/length code lengths
            integer, intent(in) :: lc(0:)  !! literal/length codes (bit-reversed)
            integer, intent(in) :: dl(0:)  !! distance code lengths
            integer, intent(in) :: dc(0:)  !! distance codes (bit-reversed)
            integer :: k, s, d
            do k = 1, n_sym
                if (sym_dist(k) == 0) then
                    call put_bits(lc(sym_lit(k)), ll(sym_lit(k)))
                else
                    ! Each code goes out together with its extra bits (at most
                    ! 15 + 5 and 15 + 13 bits).
                    s = len_sym(sym_lit(k))
                    call put_bits(ior(lc(s), shiftl(sym_lit(k) - len_base(s), ll(s))), ll(s) + len_extra(s))
                    d = dsym(sym_dist(k))
                    call put_bits(ior(dc(d), shiftl(sym_dist(k) - dist_base(d), dl(d))), dl(d) + dist_extra(d))
                end if
            end do
            call put_bits(lc(256), ll(256))
        end subroutine put_symbols

    end subroutine deflate

    !> Follow a hash chain looking for the longest match for the string at
    !> `s` (zlib's longest_match). A module procedure with explicit arguments,
    !> so the compiler knows nothing else changes the window meanwhile.
    pure subroutine find_match(win, prev, s, cur_in, prev_length, nice_len, max_len, chain_in, best, match_start)
        integer(int8), intent(in), contiguous :: win(0:)  !! the sliding window
        integer(int32), intent(in), contiguous :: prev(0:)  !! hash chain links
        integer, intent(in) :: s  !! position of the string to match
        integer, intent(in) :: cur_in  !! first candidate position
        integer, intent(in) :: prev_length  !! length to beat
        integer, intent(in) :: nice_len  !! stop once a match this long is found
        integer, intent(in) :: max_len  !! longest match allowed
        integer, intent(in) :: chain_in  !! most candidates to try
        integer, intent(out) :: best  !! length of the longest match found (prev_length if none longer)
        integer, intent(inout) :: match_start  !! set to the position of a longer match, if one is found
        integer :: cur, chain_len, limit, l
        integer :: scan_ends
        integer(int64) :: x
        cur = cur_in
        chain_len = chain_in
        best = prev_length
        if (best >= max_len) return
        ! Links always point backward and -1 ends a chain, so `cur > limit`
        ! is the only test needed.
        limit = max(s - max_dist, -1)
        scan_ends = pair(s + best - 1)
        do
            if (cur <= limit) exit
            ! A longer match must agree at positions best-1 and best: test those first.
            if (pair(cur + best - 1) == scan_ends) then
                if (win(cur) == win(s) .and. win(cur + 1) == win(s + 1)) then
                    ! Compare 8 bytes at a time; the lowest differing byte ends the match.
                    l = 2
                    do while (l + 8 <= max_len)
                        x = ieor(transfer(win(cur + l:cur + l + 7), 0_int64), transfer(win(s + l:s + l + 7), 0_int64))
                        if (x /= 0) exit
                        l = l + 8
                    end do
                    if (l + 8 <= max_len) then
                        ! (An if and a division: nvfortran 26.9 compiles neither merge nor shiftr here.)
                        if (little_endian) then
                            l = l + int(trailz(x)) / 8
                        else
                            l = l + int(leadz(x)) / 8
                        end if
                    else
                        do while (l < max_len)
                            if (win(cur + l) /= win(s + l)) exit
                            l = l + 1
                        end do
                    end if
                    if (l > best) then
                        match_start = cur
                        best = l
                        if (l >= nice_len .or. l >= max_len) exit
                        scan_ends = pair(s + best - 1)
                    end if
                end if
            end if
            cur = prev(iand(cur, wmask))
            chain_len = chain_len - 1
            if (chain_len == 0) exit
        end do
    contains

        !> The two bytes at win(k) and win(k+1) as one integer (compiles to a
        !> 16-bit load; `transfer` of a 2-byte slice became a memcpy call).
        pure integer function pair(k)
            integer, intent(in) :: k  !! position of the first byte
            pair = ior(iand(int(win(k)), 255), shiftl(iand(int(win(k + 1)), 255), 8))
        end function pair

    end subroutine find_match

    !> Make sure at least two symbols have a nonzero frequency.
    pure subroutine ensure_two(freq)
        integer, intent(inout) :: freq(0:)  !! symbol frequencies
        integer :: s
        do s = 0, size(freq) - 1
            if (count(freq > 0) >= 2) return
            if (freq(s) == 0) freq(s) = 1
        end do
    end subroutine ensure_two

    !> Run-length encode code lengths with symbols 16 (repeat previous 3-6
    !> times), 17 (3-10 zeros) and 18 (11-138 zeros).
    subroutine run_lengths(lengths, sym, extra, n)
        integer, intent(in) :: lengths(:)  !! literal/length then distance code lengths
        integer, intent(out) :: sym(:)  !! code-length symbols 0..18
        integer, intent(out) :: extra(:)  !! extra-bits value of each symbol
        integer, intent(out) :: n  !! number of symbols
        integer :: i, j, run, v, r
        n = 0
        i = 1
        do while (i <= size(lengths))
            v = lengths(i)
            j = i
            do while (j < size(lengths))
                if (lengths(j + 1) /= v) exit
                j = j + 1
            end do
            run = j - i + 1
            i = j + 1
            if (v == 0) then
                do while (run >= 11)
                    r = min(run, 138)
                    call emit(18, r - 11)
                    run = run - r
                end do
                if (run >= 3) then
                    call emit(17, run - 3)
                    run = 0
                end if
                do while (run > 0)
                    call emit(0, 0)
                    run = run - 1
                end do
            else
                call emit(v, 0)
                run = run - 1
                do while (run >= 3)
                    r = min(run, 6)
                    call emit(16, r - 3)
                    run = run - r
                end do
                do while (run > 0)
                    call emit(v, 0)
                    run = run - 1
                end do
            end if
        end do
    contains
        !> Append one code-length symbol.
        subroutine emit(s, e)
            integer, intent(in) :: s  !! symbol 0..18
            integer, intent(in) :: e  !! its extra-bits value
            n = n + 1
            sym(n) = s
            extra(n) = e
        end subroutine emit
    end subroutine run_lengths

end module zip_deflate
