!> Optimal parsing for the strongest Zstandard levels (strategies `btopt`,
!> `btultra` and `btultra2`).
!>
!> Matches are found with a binary tree: each position of the window is a
!> node whose two links point to earlier positions whose following bytes
!> sort before and after its own. Inserting a position walks the tree
!> from the newest position with the same hash and collects, on the way,
!> every match longer than the ones before it.
!>
!> The parser then prices, from one position, every way of reaching the
!> positions ahead (literals, or any of the matches found) and keeps the
!> cheapest path, like a shortest-path search. Prices are in 1/256 bits
!> and come from adaptive statistics of literals, literal lengths, match
!> lengths and offset codes, carried from block to block. `btultra2`
!> first parses the frame's first block once just to seed these
!> statistics.
!>
!> Ported from `zstd_opt.c` of https://github.com/facebook/zstd
!> (BSD licence, Copyright (c) Meta Platforms, Inc. and affiliates).
!> Dictionaries and long-distance matching are not supported.
module zip_zstd_opt
    use zip_kinds, only: int8, int64
    use zip_kinds, only: int32
    use zip_zstd_tables, only: zstd_block_max, max_ll, max_ml, max_of, ll_bits, ml_bits, ll_code_tab, ml_code_tab
    use zip_zstd_match, only: match_state, seq_store, store_seq, store_last_literals, &
                              hash_bytes, read32, strat_btopt, strat_btultra2
    implicit none
    private

    public :: opt_state, opt_block

    !> Most positions priced ahead in one search (ZSTD_OPT_NUM).
    integer, parameter :: opt_num = 4096
    !> Price of an impossible path.
    integer, parameter :: max_price = 2**30
    !> Prices are in 1/bit_mult bits.
    integer, parameter :: bit_mult = 256
    !> Weight of a literal in the literal statistics (adapts faster).
    integer, parameter :: litfreq_add = 2
    !> Blocks up to this size are priced with fixed statistics.
    integer, parameter :: predef_threshold = 8
    !> True on little-endian machines, where 8 bytes can be loaded at once.
    logical, parameter :: little_endian = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1

    !> Initial literal-length and offset-code statistics (the reference's).
    integer, parameter :: base_ll_freq(0:max_ll) = [4, 2, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, &
        1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1]
    integer, parameter :: base_of_freq(0:max_of) = [6, 2, 1, 1, 2, 3, 4, 4, 4, 3, 2, 1, 1, 1, 1, 1, &
        1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1]

    !> A position reached by the parser: the cheapest "stretch" (a match
    !> followed by `litlen` literals) that ends there.
    type :: opt_node
        integer :: price = 0     !! price of the path to here
        integer :: off = 0       !! offset value of the match (1-3 repeat code, else distance + 3)
        integer :: dist = 0      !! match distance
        integer :: mlen = 0      !! match length (0: only literals so far)
        integer :: litlen = 0    !! literals after the match
        integer :: rep(3) = 0    !! repeat offsets after the stretch
    end type opt_node

    !> State of the optimal parser, kept from block to block of a frame.
    type :: opt_state
        integer :: lit_freq(0:255) = 0       !! literal statistics
        integer :: ll_freq(0:max_ll) = 0     !! literal-length code statistics
        integer :: ml_freq(0:max_ml) = 0     !! match-length code statistics
        integer :: of_freq(0:max_of) = 0     !! offset code statistics
        integer :: lit_sum = 0, ll_sum = 0, ml_sum = 0, of_sum = 0
        integer :: lit_base = 0, ll_base = 0, ml_base = 0, of_base = 0  !! prices of the sums
        logical :: predef = .false.          !! price with fixed statistics (tiny first block)
        integer :: level = 0                 !! 0 for btopt (approximate prices), 2 for btultra(2)
        type(opt_node), allocatable :: node(:)  !! node(0:opt_num+3): positions ahead
        integer, allocatable :: m_len(:), m_off(:), m_dist(:)  !! matches found at a position
    end type opt_state

contains

    !> Find the sequences of the block win(istart:iend-1) by optimal
    !> parsing (ZSTD_compressBlock_btopt / btultra / btultra2). The
    !> literals after the last match are added too.
    subroutine opt_block(ms, os, istart, iend, ss)
        type(match_state), intent(inout) :: ms  !! the window and tables
        type(opt_state), intent(inout) :: os  !! the statistics (start of a frame: default-initialized)
        integer, intent(in) :: istart  !! first position of the block
        integer, intent(in) :: iend  !! end of the block (exclusive)
        type(seq_store), intent(inout) :: ss  !! receives the sequences
        integer :: saved_rep(3)

        if (.not. allocated(os%node)) then
            allocate(os%node(0:opt_num + 3), os%m_len(0:opt_num + 3), os%m_off(0:opt_num + 3), &
                     os%m_dist(0:opt_num + 3))
        end if
        os%level = merge(0, 2, ms%p%strategy == strat_btopt)
        if (ms%p%strategy == strat_btultra2 .and. os%ll_sum == 0 .and. istart == ms%frame_start &
            .and. iend - istart > predef_threshold) then
            ! First block of the frame: a first pass only to collect
            ! statistics, then forget its matches and sequences.
            saved_rep = ss%rep
            call parse(ms, os, istart, iend, ss)
            ss%n = 0
            ss%nlits = 0
            ss%rep = saved_rep
            ms%hash = -1
            ms%hash2 = -1
            ms%chain = -1
            ms%next_to_update = istart
        end if
        call parse(ms, os, istart, iend, ss)
    end subroutine opt_block

    ! ------------------------------------------------------------------------
    ! the parser (ZSTD_compressBlock_opt_generic)
    ! ------------------------------------------------------------------------

    !> Parse win(istart:iend-1) into sequences.
    subroutine parse(ms, os, istart, iend, ss)
        type(match_state), intent(inout) :: ms  !! the window and tables
        type(opt_state), intent(inout) :: os  !! statistics and work arrays
        integer, intent(in) :: istart  !! first position of the block
        integer, intent(in) :: iend  !! end of the block (exclusive)
        type(seq_store), intent(inout) :: ss  !! receives the sequences
        integer :: ip, anchor, ilimit, sufficient_len, min_match, mls, next3
        integer :: cur, last_pos, litlen, nm, k, pos, mlen, price, prev, store_start, store_end, stretch_pos
        integer :: with1, with_more, base_price, start_ml, longest
        logical :: ll0
        type(opt_node) :: last_stretch, prev_match, next_stretch

        associate (opt => os%node)
            ilimit = iend - 8
            sufficient_len = min(ms%p%target_length, opt_num - 1)
            min_match = merge(3, 4, ms%p%min_match == 3)
            mls = max(3, min(ms%p%min_match, 6))
            next3 = ms%next_to_update
            call rescale_freqs(os, ms%win(istart:iend - 1))
            ip = istart
            anchor = istart
            if (ip == ms%frame_start) ip = ip + 1

            main: do while (ip < ilimit)
                last_pos = 0
                ! First match.
                litlen = ip - anchor
                ll0 = litlen == 0
                nm = get_all_matches(ms, os, next3, ip, iend, ss%rep, ll0, min_match, mls)
                if (nm == 0) then
                    ip = ip + 1
                    cycle main
                end if
                opt(0)%mlen = 0
                opt(0)%litlen = litlen
                opt(0)%price = ll_price(os, litlen)
                opt(0)%rep = ss%rep
                if (os%m_len(nm - 1) > sufficient_len) then
                    ! Long enough: take it at once.
                    last_stretch = opt_node(litlen=0, mlen=os%m_len(nm - 1), off=os%m_off(nm - 1), &
                                            dist=os%m_dist(nm - 1))
                    cur = 0
                    last_pos = last_stretch%mlen
                else
                    do pos = 1, min_match - 1
                        opt(pos)%price = max_price
                        opt(pos)%mlen = 0
                        opt(pos)%litlen = litlen + pos
                    end do
                    pos = min_match
                    do k = 0, nm - 1
                        do while (pos <= os%m_len(k))
                            opt(pos)%mlen = pos
                            opt(pos)%off = os%m_off(k)
                            opt(pos)%dist = os%m_dist(k)
                            opt(pos)%litlen = 0
                            opt(pos)%price = opt(0)%price + match_price(os, os%m_off(k), pos) + ll_price(os, 0)
                            pos = pos + 1
                        end do
                    end do
                    last_pos = pos - 1
                    opt(pos)%price = max_price
                    call forward(cur)
                end if

                ! Shortest path: cur, last_pos and last_stretch are set.
                if (last_stretch%mlen == 0) then
                    ! Only literals: they start the next search.
                    ip = ip + last_pos
                    cycle main
                end if
                if (last_stretch%litlen /= 0) cur = cur - last_stretch%litlen
                ! The path is stored backwards, stretches (match then
                ! literals) becoming sequences (literals then match).
                store_end = cur + 2
                store_start = store_end
                stretch_pos = cur
                opt(store_end) = last_stretch
                do
                    next_stretch = opt(stretch_pos)
                    opt(store_start)%litlen = next_stretch%litlen
                    if (next_stretch%mlen == 0) exit
                    store_start = store_start - 1
                    opt(store_start) = next_stretch
                    stretch_pos = stretch_pos - (next_stretch%litlen + next_stretch%mlen)
                end do
                do k = store_start, store_end
                    if (opt(k)%mlen == 0) then
                        ip = anchor + opt(k)%litlen
                        cycle
                    end if
                    call update_stats(os, ms%win(anchor:anchor + opt(k)%litlen - 1), opt(k)%off, opt(k)%mlen)
                    call store_seq(ss, ms%win, anchor, opt(k)%litlen, opt(k)%dist, opt(k)%mlen)
                    anchor = anchor + opt(k)%litlen + opt(k)%mlen
                    ip = anchor
                end do
                call set_base_prices(os)
            end do main
            call store_last_literals(ss, ms%win, anchor, iend)
        end associate

    contains

        !> Price the positions after the first match, one at a time, until
        !> the last reachable one; sets cur and last_stretch for the
        !> shortest path.
        subroutine forward(cur_out)
            integer, intent(out) :: cur_out  !! start of the final stretch
            associate (opt => os%node)
                cur = 1
                do while (cur <= last_pos)
                    ! One more literal, if cheaper.
                    litlen = opt(cur - 1)%litlen + 1
                    price = opt(cur - 1)%price + lit_price(os, ms%win(ip + cur - 1)) + ll_inc_price(litlen)
                    if (price <= opt(cur)%price) then
                        prev_match = opt(cur)
                        opt(cur) = opt(cur - 1)
                        opt(cur)%litlen = litlen
                        opt(cur)%price = price
                        if (os%level >= 1 .and. prev_match%litlen == 0 .and. ip + cur < iend) then
                            if (ll_inc_price(1) < 0) then
                                ! Maybe the replaced match plus one literal wins at the next position.
                                with1 = prev_match%price + lit_price(os, ms%win(ip + cur)) + ll_inc_price(1)
                                with_more = price + lit_price(os, ms%win(ip + cur)) + ll_inc_price(litlen + 1)
                                if (with1 < with_more .and. with1 < opt(cur + 1)%price) then
                                    prev = cur - prev_match%mlen
                                    opt(cur + 1) = prev_match
                                    opt(cur + 1)%rep = new_rep(opt(prev)%rep, prev_match%dist, opt(prev)%litlen == 0)
                                    opt(cur + 1)%litlen = 1
                                    opt(cur + 1)%price = with1
                                    if (last_pos < cur + 1) last_pos = cur + 1
                                end if
                            end if
                        end if
                    end if
                    ! A match ends here: its repeat offsets are now known.
                    if (opt(cur)%litlen == 0) then
                        prev = cur - opt(cur)%mlen
                        opt(cur)%rep = new_rep(opt(prev)%rep, opt(cur)%dist, opt(prev)%litlen == 0)
                    end if
                    ! The last match must start 8 bytes or more before the end.
                    if (ip + cur > ilimit) then
                        cur = cur + 1
                        cycle
                    end if
                    if (cur == last_pos) exit
                    if (os%level == 0) then
                        if (opt(cur + 1)%price <= opt(cur)%price + 128) then  ! within half a bit
                            cur = cur + 1
                            cycle
                        end if
                    end if

                    ll0 = opt(cur)%litlen == 0
                    base_price = opt(cur)%price + ll_price(os, 0)
                    nm = get_all_matches(ms, os, next3, ip + cur, iend, opt(cur)%rep, ll0, min_match, mls)
                    if (nm > 0) then
                        longest = os%m_len(nm - 1)
                        if (longest > sufficient_len .or. cur + longest >= opt_num .or. ip + cur + longest >= iend) then
                            last_stretch = opt_node(mlen=longest, off=os%m_off(nm - 1), dist=os%m_dist(nm - 1), &
                                                    litlen=0)
                            last_pos = cur + longest
                            cur_out = cur
                            return
                        end if
                        do k = 0, nm - 1
                            start_ml = min_match
                            if (k > 0) start_ml = os%m_len(k - 1) + 1
                            do mlen = os%m_len(k), start_ml, -1
                                pos = cur + mlen
                                price = base_price + match_price(os, os%m_off(k), mlen)
                                if (pos > last_pos .or. price < opt(pos)%price) then
                                    do while (last_pos < pos)
                                        last_pos = last_pos + 1
                                        opt(last_pos)%price = max_price
                                        opt(last_pos)%litlen = 1
                                    end do
                                    opt(pos)%mlen = mlen
                                    opt(pos)%off = os%m_off(k)
                                    opt(pos)%dist = os%m_dist(k)
                                    opt(pos)%litlen = 0
                                    opt(pos)%price = price
                                else if (os%level == 0) then
                                    exit
                                end if
                            end do
                        end do
                    end if
                    opt(last_pos + 1)%price = max_price
                    cur = cur + 1
                end do
                last_stretch = opt(last_pos)
                cur_out = last_pos - last_stretch%mlen
            end associate
        end subroutine forward

        !> Change in the literal-length price from l-1 to l literals.
        integer function ll_inc_price(l)
            integer, intent(in) :: l  !! literal length (>= 1)
            ll_inc_price = ll_price(os, l) - ll_price(os, l - 1)
        end function ll_inc_price

    end subroutine parse

    !> Repeat offsets after a match at distance `dist`, the way the decoder
    !> updates them (as zip_zstd_match's store_seq codes the offset).
    pure function new_rep(rep, dist, ll0) result(r)
        integer, intent(in) :: rep(3)  !! repeat offsets before the match
        integer, intent(in) :: dist  !! match distance
        logical, intent(in) :: ll0  !! no literals before the match
        integer :: r(3)
        r = rep
        if (.not. ll0) then
            if (dist == rep(1)) then
                return
            else if (dist == rep(2)) then
                r = [dist, rep(1), rep(3)]
                return
            end if
        else if (dist == rep(2)) then
            r = [dist, rep(1), rep(3)]
            return
        end if
        r = [dist, rep(1), rep(2)]
    end function new_rep

    ! ------------------------------------------------------------------------
    ! match finding: binary tree (ZSTD_insertBt1, ZSTD_insertBtAndGetAllMatches)
    ! ------------------------------------------------------------------------

    !> Hash of the `mls` bytes at win(i) for the main hash table.
    pure integer function hash_at(ms, i, mls)
        type(match_state), intent(in) :: ms  !! the state
        integer, intent(in) :: i  !! position
        integer, intent(in) :: mls  !! bytes hashed (3..6)
        hash_at = hash_bytes(ms%win, i, mls, ms%p%hash_log)
    end function hash_at

    !> Unsigned value of win(i).
    elemental integer function ubyte(b)
        integer(int8), intent(in) :: b  !! a byte
        ubyte = iand(int(b), 255)
    end function ubyte

    !> Insert position ip into the binary tree and return how many
    !> positions may be inserted at once (more than one when the data
    !> repeats, to skip ahead).
    integer function insert_bt1(ms, ip, iend, target, mls) result(forward)
        type(match_state), intent(inout) :: ms  !! the state
        integer, intent(in) :: ip  !! position to insert (at most iend - 8)
        integer, intent(in) :: iend  !! end of the data that may be compared
        integer, intent(in) :: target  !! the tree is being filled up to this position
        integer, intent(in) :: mls  !! bytes hashed
        integer :: h, bt_mask, match_index, cs, cl, bt_low, window_low, smaller, larger, match_end, best, nb
        integer :: nxt, ml
        h = hash_at(ms, ip, mls)
        bt_mask = 2**(ms%p%chain_log - 1) - 1
        match_index = ms%hash(h)
        cs = 0
        cl = 0
        bt_low = ip - bt_mask
        window_low = max(ms%frame_start, target - 2**ms%p%window_log)
        smaller = 2 * iand(ip, bt_mask)
        larger = smaller + 1
        match_end = ip + 9
        best = 8
        nb = 2**ms%p%search_log
        ms%hash(h) = ip
        do while (nb > 0 .and. match_index >= window_low)
            nxt = 2 * iand(match_index, bt_mask)
            ml = min(cs, cl)
            ml = ml + count_match(ms%win, ip + ml, match_index + ml, iend)
            if (ml > best) then
                best = ml
                if (ml > match_end - match_index) match_end = match_index + ml
            end if
            ! Equal up to the end: no way to sort it, drop it.
            if (ip + ml == iend) exit
            if (ubyte(ms%win(match_index + ml)) < ubyte(ms%win(ip + ml))) then
                ms%chain(smaller) = match_index
                cs = ml
                if (match_index <= bt_low) then
                    smaller = -1
                    exit
                end if
                smaller = nxt + 1
                match_index = ms%chain(nxt + 1)
            else
                ms%chain(larger) = match_index
                cl = ml
                if (match_index <= bt_low) then
                    larger = -1
                    exit
                end if
                larger = nxt
                match_index = ms%chain(nxt)
            end if
            nb = nb - 1
        end do
        if (smaller >= 0) ms%chain(smaller) = -1
        if (larger >= 0) ms%chain(larger) = -1
        forward = 0
        if (best > 384) forward = min(192, best - 384)
        forward = max(forward, match_end - (ip + 8))
    end function insert_bt1

    !> Insert the positions before ip into the tree.
    subroutine update_tree(ms, ip, iend, mls)
        type(match_state), intent(inout) :: ms  !! the state
        integer, intent(in) :: ip  !! insert up to here (excluded)
        integer, intent(in) :: iend  !! end of the data that may be compared
        integer, intent(in) :: mls  !! bytes hashed
        integer :: idx
        idx = ms%next_to_update
        do while (idx < ip)
            idx = idx + insert_bt1(ms, idx, iend, ip, mls)
        end do
        ms%next_to_update = ip
    end subroutine update_tree

    !> Insert the positions up to `ip` into the 3-byte hash table and
    !> return the newest earlier position with the same hash.
    integer function find_hash3(ms, next3, ip)
        type(match_state), intent(inout) :: ms  !! the state
        integer, intent(inout) :: next3  !! first position not yet in the table
        integer, intent(in) :: ip  !! current position
        integer :: hlog3
        hlog3 = highbit(size(ms%hash2))
        do while (next3 < ip)
            ms%hash2(hash_bytes(ms%win, next3, 3, hlog3)) = next3
            next3 = next3 + 1
        end do
        find_hash3 = ms%hash2(hash_bytes(ms%win, ip, 3, hlog3))
    end function find_hash3

    !> Find the matches at ip, each longer than the one before: repeat
    !> offsets first, then the 3-byte hash table (minimum match 3), then
    !> the binary tree, into which ip is inserted. Returns their number;
    !> they are in os%m_len, m_off (offset value) and m_dist.
    integer function get_all_matches(ms, os, next3, ip, iend, rep, ll0, length_to_beat, mls) result(mnum)
        type(match_state), intent(inout) :: ms  !! the state
        type(opt_state), intent(inout) :: os  !! receives the matches
        integer, intent(inout) :: next3  !! first position not yet in the 3-byte hash table
        integer, intent(in) :: ip  !! current position
        integer, intent(in) :: iend  !! end of the block
        integer, intent(in) :: rep(3)  !! repeat offsets at ip
        logical, intent(in) :: ll0  !! no literals before ip
        integer, intent(in) :: length_to_beat  !! shortest useful match
        integer, intent(in) :: mls  !! bytes hashed
        integer :: sufficient_len, min_match, h, match_index, bt_mask, cs, cl, bt_low, window_low, smaller, larger
        integer :: match_end, nb, best, rc, rep_off, rep_len, idx3, mlen, nxt, ml, first_rc
        integer(int64) :: mmask

        mnum = 0
        if (ip < ms%next_to_update) return  ! skipped (repetitive) area
        call update_tree(ms, ip, iend, mls)

        sufficient_len = min(ms%p%target_length, opt_num - 1)
        min_match = merge(3, 4, mls == 3)
        mmask = merge(16777215_int64, 4294967295_int64, min_match == 3)
        window_low = max(ms%frame_start, ip - 2**ms%p%window_log)
        best = length_to_beat - 1

        ! Repeat offsets (with no literals before, code 1 means rep(2), and
        ! code 3 means rep(1) - 1).
        first_rc = merge(1, 0, ll0)
        do rc = first_rc, 2 + first_rc
            if (rc == 3) then
                rep_off = rep(1) - 1
            else
                rep_off = rep(rc + 1)
            end if
            rep_len = 0
            if (rep_off >= 1 .and. ip - rep_off >= window_low) then
                if (iand(read32(ms%win, ip), mmask) == iand(read32(ms%win, ip - rep_off), mmask)) then
                    rep_len = count_match(ms%win, ip + min_match, ip + min_match - rep_off, iend) + min_match
                end if
            end if
            if (rep_len > best) then
                best = rep_len
                os%m_off(mnum) = rc - first_rc + 1
                os%m_dist(mnum) = rep_off
                os%m_len(mnum) = rep_len
                mnum = mnum + 1
                if (rep_len > sufficient_len .or. ip + rep_len == iend) return
            end if
        end do

        ! Short matches from the 3-byte hash table.
        if (mls == 3 .and. best < 3) then
            idx3 = find_hash3(ms, next3, ip)
            if (idx3 >= window_low .and. ip - idx3 < 262144) then
                mlen = count_match(ms%win, ip, idx3, iend)
                if (mlen >= 3) then
                    best = mlen
                    os%m_off(0) = ip - idx3 + 3
                    os%m_dist(0) = ip - idx3
                    os%m_len(0) = mlen
                    mnum = 1
                    if (mlen > sufficient_len .or. ip + mlen == iend) then
                        ms%next_to_update = ip + 1
                        return
                    end if
                end if
            end if
        end if

        ! The binary tree.
        h = hash_at(ms, ip, mls)
        match_index = ms%hash(h)
        bt_mask = 2**(ms%p%chain_log - 1) - 1
        cs = 0
        cl = 0
        bt_low = ip - bt_mask
        smaller = 2 * iand(ip, bt_mask)
        larger = smaller + 1
        match_end = ip + 9
        nb = 2**ms%p%search_log
        ms%hash(h) = ip
        do while (nb > 0 .and. match_index >= window_low)
            nxt = 2 * iand(match_index, bt_mask)
            ml = min(cs, cl)
            ml = ml + count_match(ms%win, ip + ml, match_index + ml, iend)
            if (ml > best) then
                if (ml > match_end - match_index) match_end = match_index + ml
                best = ml
                os%m_off(mnum) = ip - match_index + 3
                os%m_dist(mnum) = ip - match_index
                os%m_len(mnum) = ml
                mnum = mnum + 1
                ! Too long, or equal up to the end: drop it to keep the tree consistent.
                if (ml > opt_num .or. ip + ml == iend) exit
            end if
            if (ubyte(ms%win(match_index + ml)) < ubyte(ms%win(ip + ml))) then
                ms%chain(smaller) = match_index
                cs = ml
                if (match_index <= bt_low) then
                    smaller = -1
                    exit
                end if
                smaller = nxt + 1
                match_index = ms%chain(nxt + 1)
            else
                ms%chain(larger) = match_index
                cl = ml
                if (match_index <= bt_low) then
                    larger = -1
                    exit
                end if
                larger = nxt
                match_index = ms%chain(nxt)
            end if
            nb = nb - 1
        end do
        if (smaller >= 0) ms%chain(smaller) = -1
        if (larger >= 0) ms%chain(larger) = -1
        ms%next_to_update = match_end - 8  ! skip repetitive patterns
    end function get_all_matches

    ! ------------------------------------------------------------------------
    ! prices (ZSTD_rescaleFreqs, ZSTD_getMatchPrice, ...)
    ! ------------------------------------------------------------------------

    !> Cost of a symbol seen `stat` times, in 1/256 bits (relative to the
    !> cost of the sum): whole bits for btopt, interpolated for btultra.
    pure integer function weight(os, stat)
        type(opt_state), intent(in) :: os  !! level selects the accuracy
        integer, intent(in) :: stat  !! symbol count
        integer :: s, hb
        s = stat + 1
        hb = highbit(s)
        if (os%level == 0) then
            weight = hb * bit_mult
        else
            weight = hb * bit_mult + shiftr(shiftl(s, 8), hb)
        end if
    end function weight

    !> Recompute the prices of the statistics' sums.
    pure subroutine set_base_prices(os)
        type(opt_state), intent(inout) :: os  !! the statistics
        os%lit_base = weight(os, os%lit_sum)
        os%ll_base = weight(os, os%ll_sum)
        os%ml_base = weight(os, os%ml_sum)
        os%of_base = weight(os, os%of_sum)
    end subroutine set_base_prices

    !> Set the statistics for a new block: from the block's literals and
    !> fixed tables for the first block of a frame, else by scaling down
    !> those of the blocks before.
    pure subroutine rescale_freqs(os, src)
        type(opt_state), intent(inout) :: os  !! the statistics
        integer(int8), intent(in), contiguous :: src(:)  !! the block
        integer :: k
        os%predef = .false.
        if (os%ll_sum == 0) then
            os%predef = size(src) <= predef_threshold
            os%lit_freq = 0
            do k = 1, size(src)
                os%lit_freq(ubyte(src(k))) = os%lit_freq(ubyte(src(k))) + 1
            end do
            os%lit_freq = merge(1, 0, os%lit_freq > 0) + shiftr(os%lit_freq, 8)
            os%lit_sum = sum(os%lit_freq)
            os%ll_freq = base_ll_freq
            os%ll_sum = sum(base_ll_freq)
            os%ml_freq = 1
            os%ml_sum = max_ml + 1
            os%of_freq = base_of_freq
            os%of_sum = sum(base_of_freq)
        else
            call scale_stats(os%lit_freq, 12, os%lit_sum)
            call scale_stats(os%ll_freq, 11, os%ll_sum)
            call scale_stats(os%ml_freq, 11, os%ml_sum)
            call scale_stats(os%of_freq, 11, os%of_sum)
        end if
        call set_base_prices(os)
    end subroutine rescale_freqs

    !> Scale the counts down if their sum is over 2**log_target (each count
    !> stays at least 1); return their sum.
    pure subroutine scale_stats(t, log_target, total)
        integer, intent(inout), contiguous :: t(0:)  !! the counts
        integer, intent(in) :: log_target  !! largest sum wanted (log2)
        integer, intent(out) :: total  !! the new sum
        integer :: factor
        total = sum(t)
        factor = shiftr(total, log_target)
        if (factor <= 1) return
        t = 1 + shiftr(t, highbit(factor))
        total = sum(t)
    end subroutine scale_stats

    !> Price of one literal.
    pure integer function lit_price(os, b)
        type(opt_state), intent(in) :: os  !! the statistics
        integer(int8), intent(in) :: b  !! the literal
        if (os%predef) then
            lit_price = 6 * bit_mult
        else
            lit_price = os%lit_base - min(weight(os, os%lit_freq(ubyte(b))), os%lit_base - bit_mult)
        end if
    end function lit_price

    !> Price of the literal-length code for `l` literals.
    pure recursive integer function ll_price(os, l) result(price)
        type(opt_state), intent(in) :: os  !! the statistics
        integer, intent(in) :: l  !! literal length
        integer :: code
        if (os%predef) then
            price = weight(os, l)
        else if (l >= zstd_block_max) then
            ! Not representable: one bit more than the longest.
            price = bit_mult + ll_price(os, zstd_block_max - 1)
        else
            code = ll_code(l)
            price = ll_bits(code) * bit_mult + os%ll_base - weight(os, os%ll_freq(code))
        end if
    end function ll_price

    !> Price of the match part of a sequence (offset and match length).
    pure integer function match_price(os, off, mlen)
        type(opt_state), intent(in) :: os  !! the statistics
        integer, intent(in) :: off  !! offset value (1-3 repeat code, else distance + 3)
        integer, intent(in) :: mlen  !! match length (>= 3)
        integer :: of_code, ml_c
        of_code = highbit(off)
        if (os%predef) then
            match_price = weight(os, mlen - 3) + (16 + of_code) * bit_mult
            return
        end if
        match_price = of_code * bit_mult + os%of_base - weight(os, os%of_freq(of_code))
        ! btopt favours short offsets (faster decompression).
        if (os%level < 2 .and. of_code >= 20) match_price = match_price + (of_code - 19) * 2 * bit_mult
        ml_c = ml_code(mlen - 3)
        match_price = match_price + ml_bits(ml_c) * bit_mult + os%ml_base - weight(os, os%ml_freq(ml_c))
        ! Make matches a little dearer, for fewer sequences.
        match_price = match_price + 51  ! bit_mult / 5
    end function match_price

    !> Count a chosen sequence in the statistics.
    pure subroutine update_stats(os, lits, off, mlen)
        type(opt_state), intent(inout) :: os  !! the statistics
        integer(int8), intent(in), contiguous :: lits(:)  !! its literals
        integer, intent(in) :: off  !! offset value
        integer, intent(in) :: mlen  !! match length
        integer :: k, c
        do k = 1, size(lits)
            os%lit_freq(ubyte(lits(k))) = os%lit_freq(ubyte(lits(k))) + litfreq_add
        end do
        os%lit_sum = os%lit_sum + litfreq_add * size(lits)
        c = ll_code(size(lits))
        os%ll_freq(c) = os%ll_freq(c) + 1
        os%ll_sum = os%ll_sum + 1
        c = highbit(off)
        os%of_freq(c) = os%of_freq(c) + 1
        os%of_sum = os%of_sum + 1
        c = ml_code(mlen - 3)
        os%ml_freq(c) = os%ml_freq(c) + 1
        os%ml_sum = os%ml_sum + 1
    end subroutine update_stats

    ! ------------------------------------------------------------------------
    ! Local copies of small helpers
    !
    ! `highbit`, `ll_code` and `ml_code` (from zip_zstd_tables) and
    ! `count_match` (from zip_zstd_match) run for every match candidate and
    ! every price. gfortran does not inline a procedure from another module
    ! unless link-time optimization is on, and the calls cost about 15% of
    ! the time at level 19, so this module has its own copies. They must
    ! give the same results as the originals.
    ! ------------------------------------------------------------------------

    !> Position of the highest set bit of v > 0 (highbit(1) = 0).
    elemental integer function highbit(v)
        integer, intent(in) :: v  !! a positive value
        highbit = bit_size(v) - 1 - leadz(v)
    end function highbit

    !> Code of a literal length (0..131071).
    elemental integer function ll_code(lit_length)
        integer, intent(in) :: lit_length  !! number of literals
        if (lit_length > 63) then
            ll_code = highbit(lit_length) + 19
        else
            ll_code = ll_code_tab(lit_length)
        end if
    end function ll_code

    !> Code of a match length, given as length - 3 (0..131071).
    elemental integer function ml_code(ml_minus3)
        integer, intent(in) :: ml_minus3  !! match length minus min_match
        if (ml_minus3 > 127) then
            ml_code = highbit(ml_minus3) + 36
        else
            ml_code = ml_code_tab(ml_minus3)
        end if
    end function ml_code

    !> Length of the common prefix of win(a:) and win(b:), stopping at
    !> `limit` (a may not read past it); win must have 8 bytes after limit.
    pure integer function count_match(win, a, b, limit)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in) :: a  !! current position
        integer, intent(in) :: b  !! earlier position (b < a)
        integer, intent(in) :: limit  !! end of the data a may match
        integer(int8) :: b8(8)
        integer(int64) :: x, y
        integer :: n, k
        n = 0
        do while (a + n + 8 <= limit)
            if (little_endian) then
                ! Through a fixed-size array: `transfer` of a slice compiles
                ! to a memcpy call.
                b8 = win(a + n:a + n + 7)
                x = transfer(b8, 0_int64)
                b8 = win(b + n:b + n + 7)
                y = transfer(b8, 0_int64)
                x = ieor(x, y)
                if (x /= 0) then
                    count_match = n + shiftr(trailz(x), 3)
                    return
                end if
            else
                do k = 0, 7
                    if (win(a + n + k) /= win(b + n + k)) then
                        count_match = n + k
                        return
                    end if
                end do
            end if
            n = n + 8
        end do
        do while (a + n < limit)
            if (win(a + n) /= win(b + n)) exit
            n = n + 1
        end do
        count_match = n
    end function count_match

end module zip_zstd_opt
