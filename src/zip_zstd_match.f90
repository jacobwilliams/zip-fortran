!> Match finding for the Zstandard encoder: compression levels, the window
!> with its hash tables, and the block parsers that turn input into
!> sequences (literals followed by a match).
!>
!> The levels and their parameters are the reference implementation's
!> (`clevels.h`), including the tables for small inputs and the reduction
!> of the window to the input size. The parsers port the reference's
!> strategies:
!>
!>  * `fast`: one hash table, greedy, with a repeat-offset check;
!>  * `dfast`: a long (8-byte) and a short hash table;
!>  * `greedy`, `lazy`, `lazy2`: look 0, 1 or 2 positions ahead for a
!>    better match. Matches come from the row match finder when the
!>    window is over 16 KiB, else from hash chains (`btlazy2` uses these
!>    chains too);
!>  * `btopt`, `btultra`, `btultra2`: optimal parsing over a binary tree of
!>    matches, in `zip_zstd_opt`.
!>
!> Positions are indices into the window buffer `win`. When the buffer
!> fills, the data within the window is moved down and every stored
!> position is rebased, as in `zip_deflate`.
!>
!> Hashes multiply a 32-bit value by an odd constant below 2**31, so the
!> product always fits in 63 bits (standard Fortran has no wrap-around
!> arithmetic).
!>
!> The row match finder (the reference's default for these strategies)
!> splits the hash table into rows of 16, 32 or 64 recent positions. Each
!> slot also keeps an 8-bit tag (more bits of the hash), so one search
!> compares the row's tags, several at a time, and only looks at the
!> positions whose tag matches: no chain to follow through memory.
!>
!> Ported from `zstd_fast.c`, `zstd_double_fast.c` and `zstd_lazy.c` of
!> https://github.com/facebook/zstd (BSD licence,
!> Copyright (c) Meta Platforms, Inc. and affiliates).
module zip_zstd_match
    use zip_kinds, only: int8, int32, int64
    use zip_zstd_tables, only: zstd_block_max, highbit
    implicit none
    private

    public :: zstd_params, zstd_level_params
    public :: seq_store, match_state
    public :: ms_init, ms_slide, ms_block
    public :: store_seq, store_last_literals, count_match, hash_bytes, read32, read64

    integer, parameter, public :: zstd_max_level = 19    !! highest supported level
    integer, parameter, public :: zstd_default_level = 3 !! the reference's default level

    !> Strategies, as the reference's ZSTD_strategy.
    integer, parameter, public :: strat_fast = 1, strat_dfast = 2, strat_greedy = 3, strat_lazy = 4, &
                                  strat_lazy2 = 5, strat_btlazy2 = 6, strat_btopt = 7, strat_btultra = 8, &
                                  strat_btultra2 = 9

    !> Spare bytes after the window, so 8-byte loads near the end stay in bounds.
    integer, parameter, public :: win_pad = 16
    !> Search acceleration: skip faster over data with no matches.
    integer, parameter :: search_strength = 8
    !> Largest size (log2) of the 3-byte hash table of the optimal parsers.
    integer, parameter :: hash3_log_max = 17
    !> Row match finder: bits of the hash kept as a tag in each slot.
    integer, parameter :: row_tag_bits = 8
    !> Row match finder: when more than `row_skip_threshold` positions wait
    !> to be inserted (after a long match), insert only the first
    !> `row_update_first` and the last `row_update_last` of them.
    integer, parameter :: row_skip_threshold = 384, row_update_first = 96, row_update_last = 32
    !> Row match finder: the parser stops this many bytes earlier (the
    !> reference's hash cache looks ahead).
    integer, parameter :: row_cache_size = 8
    !> Lazy parsers: past this step over data without matches, only the
    !> positions searched are inserted.
    integer, parameter :: lazy_skipping_step = 8
    !> Odd multipliers below 2**31 for hashing (products fit in 63 bits).
    integer(int64), parameter :: k1 = 1640531527_int64, k2 = 2034339301_int64
    integer(int64), parameter :: m32 = 4294967295_int64
    !> True on little-endian machines (sets which end of a loaded word is the first byte).
    logical, parameter :: little_endian = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1

    !> Compression parameters (the reference's ZSTD_compressionParameters).
    type :: zstd_params
        integer :: window_log = 19     !! log2 of the window size
        integer :: chain_log = 13      !! log2 of the chain or tree table size
        integer :: hash_log = 14       !! log2 of the hash table size
        integer :: search_log = 1      !! log2 of the number of chain links followed
        integer :: min_match = 6       !! bytes hashed (and shortest match searched for)
        integer :: target_length = 0   !! optimal parsers: "long enough" match length
        integer :: strategy = strat_fast
    end type zstd_params

    !> Sequences of one block, ready for entropy coding.
    type :: seq_store
        integer :: n = 0                        !! number of sequences
        integer, allocatable :: ll(:)           !! literal length of each sequence
        integer, allocatable :: ml(:)           !! match length of each sequence
        integer, allocatable :: ofb(:)          !! offset value as coded: 1-3 repeat codes, else offset + 3
        integer(int8), allocatable :: lits(:)   !! all literals of the block, in order
        integer :: nlits = 0                    !! number of literals
        integer :: rep(3) = [1, 4, 8]           !! repeat offsets, as the decoder will have them
    end type seq_store

    !> The window and the match finder's tables.
    type :: match_state
        type(zstd_params) :: p
        integer(int8), allocatable :: win(:)      !! window buffer, win(0:cap-1+win_pad)
        integer :: cap = 0                        !! usable size of win
        integer, allocatable :: hash(:)           !! hash table: newest position per hash
        integer, allocatable :: hash2(:)          !! dfast: short hash table; opt: unused
        integer, allocatable :: chain(:)          !! hash chains (lazy) or binary tree (opt, 2 per entry)
        integer(int8), allocatable :: tags(:)     !! row match finder: tag of each hash slot (slot 0 of a row: its head)
        integer :: row_log = 0                    !! row match finder: log2 of the slots per row (0: not used)
        logical :: lazy_skipping = .false.        !! lazy parsers: inserting only the positions searched
        integer :: next_to_update = 0             !! first position not yet inserted
        integer :: frame_start = 0                !! first position of the frame (data before is not ours)
    end type match_state

    !> Level parameters (window, chain, hash, search, min match, target, strategy),
    !> for inputs over 256 KiB or of unknown size, then up to 256 KiB, 128 KiB and 16 KiB.
    integer, parameter :: ncol = 7
    integer, parameter :: lv_big(ncol, zstd_max_level) = reshape([ &
        19, 13, 14, 1, 7, 0, strat_fast, &
        20, 15, 16, 1, 6, 0, strat_fast, &
        21, 16, 17, 1, 5, 0, strat_dfast, &
        21, 18, 18, 1, 5, 0, strat_dfast, &
        21, 18, 19, 3, 5, 2, strat_greedy, &
        21, 18, 19, 3, 5, 4, strat_lazy, &
        21, 19, 20, 4, 5, 8, strat_lazy, &
        21, 19, 20, 4, 5, 16, strat_lazy2, &
        22, 20, 21, 4, 5, 16, strat_lazy2, &
        22, 21, 22, 5, 5, 16, strat_lazy2, &
        22, 21, 22, 6, 5, 16, strat_lazy2, &
        22, 22, 23, 6, 5, 32, strat_lazy2, &
        22, 22, 22, 4, 5, 32, strat_btlazy2, &
        22, 22, 23, 5, 5, 32, strat_btlazy2, &
        22, 23, 23, 6, 5, 32, strat_btlazy2, &
        22, 22, 22, 5, 5, 48, strat_btopt, &
        23, 23, 22, 5, 4, 64, strat_btopt, &
        23, 23, 22, 6, 3, 64, strat_btultra, &
        23, 24, 22, 7, 3, 256, strat_btultra2], [ncol, zstd_max_level])
    integer, parameter :: lv_256k(ncol, zstd_max_level) = reshape([ &
        18, 13, 14, 1, 6, 0, strat_fast, &
        18, 14, 14, 1, 5, 0, strat_dfast, &
        18, 16, 16, 1, 4, 0, strat_dfast, &
        18, 16, 17, 3, 5, 2, strat_greedy, &
        18, 17, 18, 5, 5, 2, strat_greedy, &
        18, 18, 19, 3, 5, 4, strat_lazy, &
        18, 18, 19, 4, 4, 4, strat_lazy, &
        18, 18, 19, 4, 4, 8, strat_lazy2, &
        18, 18, 19, 5, 4, 8, strat_lazy2, &
        18, 18, 19, 6, 4, 8, strat_lazy2, &
        18, 18, 19, 5, 4, 12, strat_btlazy2, &
        18, 19, 19, 7, 4, 12, strat_btlazy2, &
        18, 18, 19, 4, 4, 16, strat_btopt, &
        18, 18, 19, 4, 3, 32, strat_btopt, &
        18, 18, 19, 6, 3, 128, strat_btopt, &
        18, 19, 19, 6, 3, 128, strat_btultra, &
        18, 19, 19, 8, 3, 256, strat_btultra, &
        18, 19, 19, 6, 3, 128, strat_btultra2, &
        18, 19, 19, 8, 3, 256, strat_btultra2], [ncol, zstd_max_level])
    integer, parameter :: lv_128k(ncol, zstd_max_level) = reshape([ &
        17, 12, 13, 1, 6, 0, strat_fast, &
        17, 13, 15, 1, 5, 0, strat_fast, &
        17, 15, 16, 2, 5, 0, strat_dfast, &
        17, 17, 17, 2, 4, 0, strat_dfast, &
        17, 16, 17, 3, 4, 2, strat_greedy, &
        17, 16, 17, 3, 4, 4, strat_lazy, &
        17, 16, 17, 3, 4, 8, strat_lazy2, &
        17, 16, 17, 4, 4, 8, strat_lazy2, &
        17, 16, 17, 5, 4, 8, strat_lazy2, &
        17, 16, 17, 6, 4, 8, strat_lazy2, &
        17, 17, 17, 5, 4, 8, strat_btlazy2, &
        17, 18, 17, 7, 4, 12, strat_btlazy2, &
        17, 18, 17, 3, 4, 12, strat_btopt, &
        17, 18, 17, 4, 3, 32, strat_btopt, &
        17, 18, 17, 6, 3, 256, strat_btopt, &
        17, 18, 17, 6, 3, 128, strat_btultra, &
        17, 18, 17, 8, 3, 256, strat_btultra, &
        17, 18, 17, 10, 3, 512, strat_btultra, &
        17, 18, 17, 5, 3, 256, strat_btultra2], [ncol, zstd_max_level])
    integer, parameter :: lv_16k(ncol, zstd_max_level) = reshape([ &
        14, 14, 15, 1, 5, 0, strat_fast, &
        14, 14, 15, 1, 4, 0, strat_fast, &
        14, 14, 15, 2, 4, 0, strat_dfast, &
        14, 14, 14, 4, 4, 2, strat_greedy, &
        14, 14, 14, 3, 4, 4, strat_lazy, &
        14, 14, 14, 4, 4, 8, strat_lazy2, &
        14, 14, 14, 6, 4, 8, strat_lazy2, &
        14, 14, 14, 8, 4, 8, strat_lazy2, &
        14, 15, 14, 5, 4, 8, strat_btlazy2, &
        14, 15, 14, 9, 4, 8, strat_btlazy2, &
        14, 15, 14, 3, 4, 12, strat_btopt, &
        14, 15, 14, 4, 3, 24, strat_btopt, &
        14, 15, 14, 5, 3, 32, strat_btultra, &
        14, 15, 15, 6, 3, 64, strat_btultra, &
        14, 15, 15, 7, 3, 256, strat_btultra, &
        14, 15, 15, 5, 3, 48, strat_btultra2, &
        14, 15, 15, 6, 3, 128, strat_btultra2, &
        14, 15, 15, 7, 3, 256, strat_btultra2, &
        14, 15, 15, 8, 3, 256, strat_btultra2], [ncol, zstd_max_level])

contains

    ! ------------------------------------------------------------------------
    ! parameters
    ! ------------------------------------------------------------------------

    !> Parameters of a compression level (1..zstd_max_level) for an input
    !> of `src_size` bytes (negative if unknown), as the reference's
    !> ZSTD_getCParams followed by ZSTD_adjustCParams.
    pure function zstd_level_params(level, src_size) result(p)
        integer, intent(in) :: level  !! compression level, 1..zstd_max_level
        integer(int64), intent(in) :: src_size  !! input size, or -1 if unknown
        type(zstd_params) :: p
        integer :: row(ncol), src_log, cycle_log, lev
        lev = max(1, min(level, zstd_max_level))
        if (src_size < 0 .or. src_size > 262144) then
            row = lv_big(:, lev)
        else if (src_size > 131072) then
            row = lv_256k(:, lev)
        else if (src_size > 16384) then
            row = lv_128k(:, lev)
        else
            row = lv_16k(:, lev)
        end if
        p = zstd_params(window_log=row(1), chain_log=row(2), hash_log=row(3), search_log=row(4), &
                        min_match=row(5), target_length=row(6), strategy=row(7))
        if (src_size >= 0) then
            ! Shrink the window (and tables) to the input.
            if (src_size < 64) then
                src_log = 6
            else
                src_log = highbit(int(min(src_size - 1, 1073741823_int64))) + 1
            end if
            if (p%window_log > src_log) p%window_log = src_log
            if (p%hash_log > p%window_log + 1) p%hash_log = p%window_log + 1
            cycle_log = p%chain_log - merge(1, 0, p%strategy >= strat_btlazy2)
            if (cycle_log > p%window_log) p%chain_log = p%chain_log - (cycle_log - p%window_log)
        end if
        p%window_log = max(p%window_log, 10)
        ! The row hash (hash_log - row_log + row_tag_bits bits) must fit in
        ! 30 bits (hash_bytes; the reference allows 32).
        if (uses_rows(p)) p%hash_log = min(p%hash_log, 30 - row_tag_bits + row_log_of(p))
    end function zstd_level_params

    !> Whether the parameters select the row match finder: the greedy and
    !> lazy strategies with a window over 16 KiB (ZSTD_resolveRowMatchFinderMode).
    pure logical function uses_rows(p)
        type(zstd_params), intent(in) :: p  !! compression parameters
        uses_rows = p%strategy >= strat_greedy .and. p%strategy <= strat_lazy2 .and. p%window_log > 14
    end function uses_rows

    !> log2 of the slots per row: 16 to 64, following the search depth.
    pure integer function row_log_of(p)
        type(zstd_params), intent(in) :: p  !! compression parameters
        row_log_of = max(4, min(p%search_log, 6))
    end function row_log_of

    ! ------------------------------------------------------------------------
    ! window and tables
    ! ------------------------------------------------------------------------

    !> Allocate the window buffer (`cap` bytes) and the tables for `p`.
    subroutine ms_init(ms, p, cap)
        type(match_state), intent(inout) :: ms  !! the state
        type(zstd_params), intent(in) :: p  !! compression parameters
        integer, intent(in) :: cap  !! window buffer size
        ms%p = p
        ms%cap = cap
        if (allocated(ms%win)) deallocate(ms%win)
        if (allocated(ms%hash)) deallocate(ms%hash)
        if (allocated(ms%hash2)) deallocate(ms%hash2)
        if (allocated(ms%chain)) deallocate(ms%chain)
        if (allocated(ms%tags)) deallocate(ms%tags)
        allocate(ms%win(0:cap + win_pad - 1))
        ms%win = 0
        allocate(ms%hash(0:2**p%hash_log - 1))
        ms%hash = -1
        ms%row_log = 0
        select case (p%strategy)
        case (strat_fast)
            allocate(ms%hash2(0:0), ms%chain(0:0))
        case (strat_dfast)
            allocate(ms%hash2(0:2**p%chain_log - 1), ms%chain(0:0))
            ms%hash2 = -1
        case (strat_greedy:strat_btlazy2)
            if (uses_rows(p)) then
                ! Rows of the hash table; no chains.
                ms%row_log = row_log_of(p)
                allocate(ms%hash2(0:0), ms%chain(0:0), ms%tags(0:2**p%hash_log - 1))
                ms%tags = 0
            else
                allocate(ms%hash2(0:0), ms%chain(0:2**p%chain_log - 1))
                ms%chain = -1
            end if
        case default
            ! Binary tree: two links (smaller, larger) for each of the
            ! 2**(chain_log-1) most recent positions; hash2 is the 3-byte
            ! hash table used when the minimum match is 3.
            if (p%min_match == 3) then
                allocate(ms%hash2(0:2**min(hash3_log_max, p%window_log) - 1))
            else
                allocate(ms%hash2(0:0))
            end if
            allocate(ms%chain(0:2**p%chain_log - 1))
            ms%hash2 = -1
            ms%chain = -1
        end select
        if (.not. allocated(ms%tags)) allocate(ms%tags(0:0))
        ms%lazy_skipping = .false.
        ms%next_to_update = 0
        ms%frame_start = 0
    end subroutine ms_init

    !> Move the window's data down by `shift` bytes and rebase every stored
    !> position (positions that fall below 0 become -1, "none"). Row tags
    !> depend only on the data, and stay.
    subroutine ms_slide(ms, shift, data_end)
        type(match_state), intent(inout) :: ms  !! the state
        integer, intent(in) :: shift  !! bytes to drop from the front
        integer, intent(in) :: data_end  !! end of the data in the window (before the slide)
        integer :: k, links
        links = merge(2, 1, ms%p%strategy >= strat_btopt)
        do k = 0, data_end - shift - 1
            ms%win(k) = ms%win(k + shift)
        end do
        call rebase(ms%hash)
        call rebase(ms%hash2)
        call rebase(ms%chain)
        ! The chain (or tree) slot of position i is i modulo the table size
        ! (in links per position): rotate the table so that every position
        ! keeps its slot under its new number.
        if (size(ms%chain) > 1) ms%chain = cshift(ms%chain, mod(shift, size(ms%chain) / links) * links)
        ms%next_to_update = max(0, ms%next_to_update - shift)
        ms%frame_start = max(0, ms%frame_start - shift)
    contains
        !> Subtract `shift` from every position in t.
        subroutine rebase(t)
            integer, intent(inout), contiguous :: t(0:)  !! a table of positions
            integer :: i
            do i = 0, size(t) - 1
                t(i) = merge(t(i) - shift, -1, t(i) >= shift)
            end do
        end subroutine rebase
    end subroutine ms_slide

    !> Find the sequences of the block win(istart:iend-1) with the
    !> strategy's parser (not the optimal parsers, see zip_zstd_opt).
    !> The literals after the last match are added too.
    subroutine ms_block(ms, istart, iend, ss)
        type(match_state), intent(inout) :: ms  !! the state
        integer, intent(in) :: istart  !! first position of the block
        integer, intent(in) :: iend  !! end of the block (exclusive)
        type(seq_store), intent(inout) :: ss  !! receives the sequences
        integer :: anchor
        select case (ms%p%strategy)
        case (strat_fast)
            call block_fast(ms%win, ms%hash, ms%p, istart, iend, ms%frame_start, ss, anchor)
        case (strat_dfast)
            call block_dfast(ms%win, ms%hash, ms%hash2, ms%p, istart, iend, ms%frame_start, ss, anchor)
        case default
            call block_lazy(ms, istart, iend, ss, anchor, &
                            merge(0, merge(1, 2, ms%p%strategy == strat_lazy), ms%p%strategy == strat_greedy))
        end select
        call store_last_literals(ss, ms%win, anchor, iend)
    end subroutine ms_block

    ! ------------------------------------------------------------------------
    ! sequences
    ! ------------------------------------------------------------------------

    !> Record a sequence: `lit_len` literals starting at win(anchor), then a
    !> match of length `ml` at distance `offset`. The offset is coded as a
    !> repeat code when it equals one of the repeat offsets, and the repeat
    !> offsets are updated exactly as the decoder will update them.
    pure subroutine store_seq(ss, win, anchor, lit_len, offset, ml)
        type(seq_store), intent(inout) :: ss  !! the sequences
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in) :: anchor  !! position of the first literal
        integer, intent(in) :: lit_len  !! number of literals
        integer, intent(in) :: offset  !! match distance (>= 1)
        integer, intent(in) :: ml  !! match length (>= 3)
        integer :: ofv, off
        if (lit_len > 0) then
            ss%lits(ss%nlits + 1:ss%nlits + lit_len) = win(anchor:anchor + lit_len - 1)
            ss%nlits = ss%nlits + lit_len
        end if
        ! Coded offset value (RFC 8878, 3.1.2.5).
        if (lit_len > 0) then
            if (offset == ss%rep(1)) then
                ofv = 1
            else if (offset == ss%rep(2)) then
                ofv = 2
            else if (offset == ss%rep(3)) then
                ofv = 3
            else
                ofv = offset + 3
            end if
        else
            if (offset == ss%rep(2)) then
                ofv = 1
            else if (offset == ss%rep(3)) then
                ofv = 2
            else if (offset == ss%rep(1) - 1) then
                ofv = 3
            else
                ofv = offset + 3
            end if
        end if
        ss%n = ss%n + 1
        ss%ll(ss%n) = lit_len
        ss%ml(ss%n) = ml
        ss%ofb(ss%n) = ofv
        ! The decoder's repeat-offset update.
        if (ofv > 3) then
            ss%rep(3) = ss%rep(2)
            ss%rep(2) = ss%rep(1)
            ss%rep(1) = offset
        else
            off = ofv + merge(1, 0, lit_len == 0)
            if (off == 2) then
                ss%rep(2) = ss%rep(1)
                ss%rep(1) = offset
            else if (off >= 3) then
                ss%rep(3) = ss%rep(2)
                ss%rep(2) = ss%rep(1)
                ss%rep(1) = offset
            end if
        end if
    end subroutine store_seq

    !> Add the literals win(anchor:iend-1) after the block's last sequence.
    pure subroutine store_last_literals(ss, win, anchor, iend)
        type(seq_store), intent(inout) :: ss  !! the sequences
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in) :: anchor  !! first literal
        integer, intent(in) :: iend  !! end of the block
        integer :: n
        n = iend - anchor
        if (n <= 0) return
        ss%lits(ss%nlits + 1:ss%nlits + n) = win(anchor:iend - 1)
        ss%nlits = ss%nlits + n
    end subroutine store_last_literals

    ! ------------------------------------------------------------------------
    ! primitives
    ! ------------------------------------------------------------------------

    !> The 8 bytes at win(i) as a little-endian integer.
    pure integer(int64) function read64(win, i)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in) :: i  !! position
        integer(int8) :: b8(8)
        integer :: k
        if (little_endian) then
            ! Through a fixed-size array: `transfer` of the slice itself
            ! compiled to a memcpy call.
            b8 = win(i:i + 7)
            read64 = transfer(b8, 0_int64)
        else
            read64 = 0
            do k = 7, 0, -1
                read64 = ior(shiftl(read64, 8), iand(int(win(i + k), int64), 255_int64))
            end do
        end if
    end function read64

    !> The 4 bytes at win(i) as a little-endian integer (0 .. 2**32-1).
    pure integer(int64) function read32(win, i)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in) :: i  !! position (win(i+7) must exist)
        read32 = iand(read64(win, i), m32)
    end function read32

    !> Hash of the `mls` (3..8) bytes at win(i), `hlog` bits.
    pure integer function hash_bytes(win, i, mls, hlog)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in) :: i  !! position
        integer, intent(in) :: mls  !! number of bytes hashed, 3..8
        integer, intent(in) :: hlog  !! hash size in bits, at most 30
        integer(int64) :: x, lo, hi
        x = read64(win, i)
        lo = iand(x, m32)
        if (mls == 3) then
            lo = iand(x, 16777215_int64)
        else if (mls > 4) then
            hi = iand(shiftr(x, 32), shiftl(1_int64, 8 * (mls - 4)) - 1)
            lo = ieor(lo, iand(hi * k2, m32))
        end if
        hash_bytes = int(shiftr(iand(lo * k1, m32), 32 - hlog))
    end function hash_bytes

    !> Number of equal bytes at win(a:) and win(b:), stopping at `limit`
    !> (the first position a may not reach).
    pure integer function count_match(win, a, b, limit)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in) :: a  !! current position
        integer, intent(in) :: b  !! earlier position (b < a)
        integer, intent(in) :: limit  !! end of the data a may match
        integer(int64) :: x
        integer :: n
        n = 0
        do while (a + n + 8 <= limit)
            x = ieor(read64(win, a + n), read64(win, b + n))
            if (x /= 0) then
                ! (An if and a division: nvfortran 26.9 compiles neither merge nor shiftr here.)
                if (little_endian) then
                    count_match = n + int(trailz(x)) / 8
                else
                    count_match = n + int(leadz(x)) / 8
                end if
                return
            end if
            n = n + 8
        end do
        do while (a + n < limit)
            if (win(a + n) /= win(b + n)) exit
            n = n + 1
        end do
        count_match = n
    end function count_match

    ! ------------------------------------------------------------------------
    ! fast: one hash table (ZSTD_compressBlock_fast)
    ! ------------------------------------------------------------------------

    !> Greedy parsing with a single hash table and a repeat-offset check.
    !>
    !> As the reference (since 1.5), the search runs on two adjacent
    !> positions at once, with the next hash computed and its table entry
    !> loaded before the current candidate is checked, so the loads of
    !> consecutive positions overlap. Over data without matches the step
    !> between pairs of positions grows by one every 128 bytes.
    subroutine block_fast(win, hash, p, istart, iend, fstart, ss, anchor)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(inout), contiguous :: hash(0:)  !! hash table
        type(zstd_params), intent(in) :: p  !! parameters
        integer, intent(in) :: istart  !! first position of the block
        integer, intent(in) :: iend  !! end of the block
        integer, intent(in) :: fstart  !! first position of the frame
        type(seq_store), intent(inout) :: ss  !! receives the sequences
        integer, intent(out) :: anchor  !! start of the literals not yet stored
        integer, parameter :: step_incr = 2**(search_strength - 1)
        integer :: ip0, ip1, ip2, ip3, h0, h1, idx, cur0, step, next_step, step_size
        integer :: ilimit, mls, hlog, wsize, lo, rep1, rep2, ml, off
        logical :: is_rep
        mls = max(4, min(p%min_match, 8))
        hlog = p%hash_log
        wsize = 2**p%window_log
        step_size = max(p%target_length, 1) + 1
        ! Matches may start no lower than this (for the whole block).
        lo = max(fstart, iend - wsize)
        ilimit = iend - 8
        anchor = istart
        ip0 = istart
        if (ip0 == fstart) ip0 = ip0 + 1
        rep1 = valid_rep(ss%rep(1), ip0, fstart, wsize)
        rep2 = valid_rep(ss%rep(2), ip0, fstart, wsize)
        is_rep = .false.
        do
            step = step_size
            next_step = ip0 + step_incr
            ip1 = ip0 + 1
            ip2 = ip0 + step
            ip3 = ip2 + 1
            if (ip3 >= ilimit) return
            h0 = hash_bytes(win, ip0, mls, hlog)
            h1 = hash_bytes(win, ip1, mls, hlog)
            idx = hash(h0)
            search: do
                ! ip0, with a repeat-offset check at ip2.
                cur0 = ip0
                hash(h0) = ip0
                if (rep1 > 0) then
                    if (read32(win, ip2) == read32(win, ip2 - rep1)) then
                        ip0 = ip2
                        ml = 4
                        if (win(ip0 - 1) == win(ip0 - 1 - rep1)) then
                            ip0 = ip0 - 1
                            ml = 5
                        end if
                        off = rep1
                        is_rep = .true.
                        hash(h1) = ip1
                        exit search
                    end if
                end if
                if (found4(idx, ip0)) then
                    hash(h1) = ip1
                    exit search
                end if
                ! ip1.
                idx = hash(h1)
                h0 = h1
                h1 = hash_bytes(win, ip2, mls, hlog)
                ip0 = ip1
                ip1 = ip2
                ip2 = ip3
                cur0 = ip0
                hash(h0) = ip0
                if (found4(idx, ip0)) then
                    ! The search resumes at ip0 + 4 or later.
                    if (step <= 4) hash(h1) = ip1
                    exit search
                end if
                ! The next pair.
                idx = hash(h1)
                h0 = h1
                h1 = hash_bytes(win, ip2, mls, hlog)
                ip0 = ip1
                ip1 = ip2
                ip2 = ip0 + step
                ip3 = ip1 + step
                if (ip2 >= next_step) then
                    step = step + 1
                    next_step = next_step + step_incr
                end if
                if (ip3 >= ilimit) return
            end do search

            if (.not. is_rep) then
                off = ip0 - idx
                ml = 4
                call catch_up(win, anchor, lo, off, ip0, ml)
            end if
            is_rep = .false.
            ml = ml + count_match(win, ip0 + ml, ip0 + ml - off, iend)
            call store_seq(ss, win, anchor, ip0 - anchor, off, ml)
            ip0 = ip0 + ml
            anchor = ip0
            rep1 = ss%rep(1)
            rep2 = ss%rep(2)
            if (ip0 <= ilimit) then
                ! Fill the table with positions inside the match.
                hash(hash_bytes(win, cur0 + 2, mls, hlog)) = cur0 + 2
                hash(hash_bytes(win, ip0 - 2, mls, hlog)) = ip0 - 2
                ! Matches at the second repeat offset right after.
                do while (ip0 <= ilimit)
                    if (rep2 > ip0 - fstart .or. rep2 > wsize) exit
                    if (read32(win, ip0) /= read32(win, ip0 - rep2)) exit
                    ml = count_match(win, ip0 + 4, ip0 + 4 - rep2, iend) + 4
                    hash(hash_bytes(win, ip0, mls, hlog)) = ip0
                    call store_seq(ss, win, anchor, 0, rep2, ml)
                    rep1 = ss%rep(1)
                    rep2 = ss%rep(2)
                    ip0 = ip0 + ml
                    anchor = ip0
                end do
            end if
        end do

    contains

        !> True if the candidate at `cand` is in range and its first 4
        !> bytes equal those at `ip`.
        logical function found4(cand, ip)
            integer, intent(in) :: cand  !! candidate position (or -1)
            integer, intent(in) :: ip  !! current position
            found4 = .false.
            if (cand >= lo) found4 = read32(win, cand) == read32(win, ip)
        end function found4

    end subroutine block_fast

    ! ------------------------------------------------------------------------
    ! dfast: long and short hash tables (ZSTD_compressBlock_doubleFast)
    ! ------------------------------------------------------------------------

    !> Greedy parsing that prefers 8-byte matches from a long hash table,
    !> falling back to `min_match`-byte matches from a short one.
    !>
    !> As the reference (since 1.5), the long hash of the next position is
    !> computed and its entry loaded while the current one is checked.
    !> Over data without matches the step grows by one every 256 bytes.
    subroutine block_dfast(win, hlong, hsmall, p, istart, iend, fstart, ss, anchor)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(inout), contiguous :: hlong(0:)  !! long hash table (8 bytes)
        integer, intent(inout), contiguous :: hsmall(0:)  !! short hash table (min_match bytes)
        type(zstd_params), intent(in) :: p  !! parameters
        integer, intent(in) :: istart  !! first position of the block
        integer, intent(in) :: iend  !! end of the block
        integer, intent(in) :: fstart  !! first position of the frame
        type(seq_store), intent(inout) :: ss  !! receives the sequences
        integer, intent(out) :: anchor  !! start of the literals not yet stored
        integer, parameter :: step_incr = 2**search_strength
        integer :: ip, ip1, hl0, hl1, hs0, il0, il1, is0, cur, step, next_step
        integer :: ilimit, mls, hlb, hsb, wsize, lo, rep1, rep2, ml, off, l1len
        logical :: is_rep
        mls = max(4, min(p%min_match, 8))
        hlb = p%hash_log
        hsb = p%chain_log
        wsize = 2**p%window_log
        lo = max(fstart, iend - wsize)
        ilimit = iend - 8
        anchor = istart
        ip = istart
        if (ip == fstart) ip = ip + 1
        rep1 = valid_rep(ss%rep(1), ip, fstart, wsize)
        rep2 = valid_rep(ss%rep(2), ip, fstart, wsize)
        is_rep = .false.
        do
            step = 1
            next_step = ip + step_incr
            ip1 = ip + step
            if (ip1 > ilimit) return
            hl0 = hash_bytes(win, ip, 8, hlb)
            il0 = hlong(hl0)
            search: do
                hs0 = hash_bytes(win, ip, mls, hsb)
                is0 = hsmall(hs0)
                cur = ip
                hlong(hl0) = ip
                hsmall(hs0) = ip
                if (rep1 > 0) then
                    if (read32(win, ip + 1 - rep1) == read32(win, ip + 1)) then
                        ip = ip + 1
                        ml = count_match(win, ip + 4, ip + 4 - rep1, iend) + 4
                        off = rep1
                        is_rep = .true.
                        exit search
                    end if
                end if
                hl1 = hash_bytes(win, ip1, 8, hlb)
                if (il0 >= lo) then
                    if (read64(win, il0) == read64(win, ip)) then
                        off = ip - il0
                        ml = count_match(win, ip + 8, il0 + 8, iend) + 8
                        exit search
                    end if
                end if
                il1 = hlong(hl1)
                if (is0 >= lo) then
                    if (read32(win, is0) == read32(win, ip)) then
                        ! A short match: a longer one at ip1 may be better.
                        off = ip - is0
                        ml = count_match(win, ip + 4, is0 + 4, iend) + 4
                        if (il1 > lo) then
                            if (read64(win, il1) == read64(win, ip1)) then
                                l1len = count_match(win, ip1 + 8, il1 + 8, iend) + 8
                                if (l1len > ml) then
                                    ip = ip1
                                    ml = l1len
                                    off = ip1 - il1
                                end if
                            end if
                        end if
                        exit search
                    end if
                end if
                if (ip1 >= next_step) then
                    step = step + 1
                    next_step = next_step + step_incr
                end if
                ip = ip1
                ip1 = ip1 + step
                hl0 = hl1
                il0 = il1
                if (ip1 > ilimit) return
            end do search

            if (.not. is_rep) then
                call catch_up(win, anchor, lo, off, ip, ml)
                ! ip1 is before the end of the match (at least 4 bytes).
                if (step < 4) hlong(hl1) = ip1
            end if
            is_rep = .false.
            call store_seq(ss, win, anchor, ip - anchor, off, ml)
            ip = ip + ml
            anchor = ip
            rep1 = ss%rep(1)
            rep2 = ss%rep(2)
            if (ip <= ilimit) then
                ! Fill the tables with positions inside the match.
                hlong(hash_bytes(win, cur + 2, 8, hlb)) = cur + 2
                hsmall(hash_bytes(win, cur + 2, mls, hsb)) = cur + 2
                hlong(hash_bytes(win, ip - 2, 8, hlb)) = ip - 2
                hsmall(hash_bytes(win, ip - 1, mls, hsb)) = ip - 1
                ! Matches at the second repeat offset right after.
                do while (ip <= ilimit)
                    if (rep2 > ip - fstart .or. rep2 > wsize) exit
                    if (read32(win, ip) /= read32(win, ip - rep2)) exit
                    ml = count_match(win, ip + 4, ip + 4 - rep2, iend) + 4
                    hsmall(hash_bytes(win, ip, mls, hsb)) = ip
                    hlong(hash_bytes(win, ip, 8, hlb)) = ip
                    call store_seq(ss, win, anchor, 0, rep2, ml)
                    rep1 = ss%rep(1)
                    rep2 = ss%rep(2)
                    ip = ip + ml
                    anchor = ip
                end do
            end if
        end do
    end subroutine block_dfast

    ! ------------------------------------------------------------------------
    ! greedy, lazy, lazy2: hash chains (ZSTD_compressBlock_lazy_generic)
    ! ------------------------------------------------------------------------

    !> Hash-chain parsing that looks ahead (up to `depth` = 0..2 positions at
    !> a time) for a better match before taking one.
    subroutine block_lazy(ms, istart, iend, ss, anchor, depth)
        type(match_state), intent(inout) :: ms  !! the state
        integer, intent(in) :: istart  !! first position of the block
        integer, intent(in) :: iend  !! end of the block
        type(seq_store), intent(inout) :: ss  !! receives the sequences
        integer, intent(out) :: anchor  !! start of the literals not yet stored
        integer, intent(in) :: depth  !! 0 greedy, 1 lazy, 2 lazy2
        integer :: ip, ilimit, mls, ml, off, start, rep1, rep2, ml2, off2, wsize, step, fstart
        logical :: is_rep, found

        mls = max(4, min(ms%p%min_match, 6))
        wsize = 2**ms%p%window_log
        fstart = ms%frame_start
        ip = istart
        anchor = istart
        ilimit = iend - 8
        if (ms%row_log > 0) ilimit = ilimit - row_cache_size
        ms%lazy_skipping = .false.
        if (ip == fstart) ip = ip + 1
        rep1 = valid_rep(ss%rep(1), ip, fstart, wsize)
        rep2 = valid_rep(ss%rep(2), ip, fstart, wsize)
        do while (ip < ilimit)
            ml = 0
            off = 0
            start = ip + 1
            is_rep = .false.
            ! Repeat offset at ip+1.
            if (rep1 > 0) then
                if (read32(ms%win, ip + 1 - rep1) == read32(ms%win, ip + 1)) then
                    ml = count_match(ms%win, ip + 5, ip + 5 - rep1, iend) + 4
                    off = rep1
                    is_rep = .true.
                end if
            end if
            if (.not. (depth == 0 .and. is_rep)) then
                call search(ml2, off2)
                if (ml2 > ml) then
                    ml = ml2
                    off = off2
                    start = ip
                    is_rep = .false.
                end if
            end if
            if (ml < 4) then
                step = shiftr(ip - anchor, search_strength) + 1
                ip = ip + step
                ! After about 2 KiB without a match, insert only the
                ! positions searched (not for btlazy2's stand-in chains,
                ! as the reference's binary tree does not skip).
                ms%lazy_skipping = step > lazy_skipping_step .and. ms%p%strategy <= strat_lazy2
                cycle
            end if
            ! Look ahead for a better match.
            if (depth >= 1) then
                do while (ip < ilimit)
                    ip = ip + 1
                    call try_rep(3, 1)
                    call try_search(4, found)
                    if (found) cycle
                    if (depth == 2 .and. ip < ilimit) then
                        ip = ip + 1
                        call try_rep(4, 1)
                        call try_search(7, found)
                        if (found) cycle
                    end if
                    exit
                end do
            end if
            ! Extend backwards over equal bytes.
            if (.not. is_rep) call catch_up(ms%win, anchor, fstart, off, start, ml)
            call store_seq(ss, ms%win, anchor, start - anchor, off, ml)
            rep1 = ss%rep(1)
            rep2 = ss%rep(2)
            ip = start + ml
            anchor = ip
            ms%lazy_skipping = .false.
            ! Immediate repeat-offset matches.
            do while (ip <= ilimit)
                if (rep2 > ip - fstart .or. rep2 > wsize) exit
                if (read32(ms%win, ip) /= read32(ms%win, ip - rep2)) exit
                ml = count_match(ms%win, ip + 4, ip + 4 - rep2, iend) + 4
                call store_seq(ss, ms%win, anchor, 0, rep2, ml)
                rep1 = ss%rep(1)
                rep2 = ss%rep(2)
                ip = ip + ml
                anchor = ip
            end do
        end do

    contains

        !> The longest match at ip, from the rows or the hash chains.
        subroutine search(best, best_off)
            integer, intent(out) :: best  !! its length (< 4 if none)
            integer, intent(out) :: best_off  !! its distance
            if (ms%row_log > 0) then
                call row_find(ms, ip, iend, mls, best, best_off)
            else
                call hc_find(ms, ip, iend, mls, best, best_off)
            end if
        end subroutine search

        !> Coded offset value of the current choice (repeat offset 1 is 1).
        integer function cur_ofb()
            if (is_rep) then
                cur_ofb = 1
            else
                cur_ofb = off + 3
            end if
        end function cur_ofb

        !> Take a repeat-offset match at ip if it beats the current choice
        !> (gain weights as the reference: `mult` per byte, `bonus`).
        subroutine try_rep(mult, bonus)
            integer, intent(in) :: mult  !! weight of a byte of match length
            integer, intent(in) :: bonus  !! bonus of the current choice
            integer :: mlrep
            if (rep1 <= 0) return
            if (read32(ms%win, ip) /= read32(ms%win, ip - rep1)) return
            mlrep = count_match(ms%win, ip + 4, ip + 4 - rep1, iend) + 4
            if (mlrep * mult > ml * mult - highbit(cur_ofb()) + bonus) then
                ml = mlrep
                off = rep1
                start = ip
                is_rep = .true.
            end if
        end subroutine try_rep

        !> Take the best chain match at ip if it beats the current choice.
        subroutine try_search(bonus, took)
            integer, intent(in) :: bonus  !! bonus of the current choice
            logical, intent(out) :: took  !! whether the match was taken
            call search(ml2, off2)
            took = ml2 >= 4 .and. ml2 * 4 - highbit(off2 + 3) > ml * 4 - highbit(cur_ofb()) + bonus
            if (took) then
                ml = ml2
                off = off2
                start = ip
                is_rep = .false.
            end if
        end subroutine try_search

    end subroutine block_lazy

    !> Insert the positions up to ip into the hash chains (only one while
    !> skipping) and return the longest match at ip found in 2**search_log
    !> links (ZSTD_HcFindBestMatch).
    subroutine hc_find(ms, ip, iend, mls, best, best_off)
        type(match_state), intent(inout) :: ms  !! the state
        integer, intent(in) :: ip  !! position to match
        integer, intent(in) :: iend  !! end of the block
        integer, intent(in) :: mls  !! bytes hashed
        integer, intent(out) :: best  !! length of the longest match (< 4 if none)
        integer, intent(out) :: best_off  !! its distance
        integer :: idx, h, cmask
        cmask = 2**ms%p%chain_log - 1
        do idx = ms%next_to_update, ip - 1
            h = hash_bytes(ms%win, idx, mls, ms%p%hash_log)
            ms%chain(iand(idx, cmask)) = ms%hash(h)
            ms%hash(h) = idx
            if (ms%lazy_skipping) exit  ! only one position while skipping
        end do
        ms%next_to_update = max(ms%next_to_update, ip)
        h = hash_bytes(ms%win, ip, mls, ms%p%hash_log)
        call hc_search(ms%win, ms%chain, ip, iend, ms%hash(h), max(ms%frame_start, ip - 2**ms%p%window_log), &
                       ip - cmask - 1, 2**ms%p%search_log, cmask, best, best_off)
    end subroutine hc_find

    !> Follow a hash chain from `cand_in` for the longest match at ip.
    pure subroutine hc_search(win, chain, ip, iend, cand_in, lo, min_chain, attempts_in, cmask, best, best_off)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in), contiguous :: chain(0:)  !! chain links
        integer, intent(in) :: ip  !! position to match
        integer, intent(in) :: iend  !! end of the block
        integer, intent(in) :: cand_in  !! first candidate
        integer, intent(in) :: lo  !! lowest valid candidate
        integer, intent(in) :: min_chain  !! links of candidates at or below this may be stale
        integer, intent(in) :: attempts_in  !! most candidates to try
        integer, intent(in) :: cmask  !! chain table mask
        integer, intent(out) :: best  !! longest match length found (3 if none)
        integer, intent(out) :: best_off  !! its distance
        integer :: cand, attempts, l
        best = 3
        best_off = 0
        cand = cand_in
        attempts = attempts_in
        do while (cand >= lo .and. attempts > 0)
            ! Compare the 4 bytes ending at the current best length first.
            if (read32(win, cand + best - 3) == read32(win, ip + best - 3)) then
                l = count_match(win, ip, cand, iend)
                if (l > best) then
                    best = l
                    best_off = ip - cand
                    if (ip + l == iend) exit
                end if
            end if
            if (cand <= min_chain) exit
            cand = chain(iand(cand, cmask))
            attempts = attempts - 1
        end do
    end subroutine hc_search

    ! ------------------------------------------------------------------------
    ! row match finder (ZSTD_RowFindBestMatch)
    ! ------------------------------------------------------------------------

    !> Insert the positions up to ip into the rows, look up the row of ip
    !> and return the longest match among its positions whose tag matches
    !> (at most 2**search_log of them, newest first); ip is inserted too.
    !> (The reference first collects the candidates, to prefetch them;
    !> they are all read before ip is inserted, so the result is the same.)
    subroutine row_find(ms, ip, iend, mls, best, best_off)
        type(match_state), intent(inout) :: ms  !! the state
        integer, intent(in) :: ip  !! position to match
        integer, intent(in) :: iend  !! end of the block
        integer, intent(in) :: mls  !! bytes hashed
        integer, intent(out) :: best  !! length of the longest match (< 4 if none)
        integer, intent(out) :: best_off  !! its distance
        integer :: hbits, h, rel, tag, row_mask, head, attempts, lo, pos, cand, l, bit
        integer(int64) :: m
        row_mask = 2**ms%row_log - 1
        hbits = ms%p%hash_log - ms%row_log + row_tag_bits
        if (ms%lazy_skipping) then
            ms%next_to_update = ip
        else
            call row_update(ms, ip, mls, hbits)
        end if
        h = hash_bytes(ms%win, ip, mls, hbits)
        rel = shiftl(shiftr(h, row_tag_bits), ms%row_log)
        tag = iand(h, 255)
        head = iand(ubyte(ms%tags(rel)), row_mask)

        ! Candidates: the slots whose tag matches, newest first (slot 0 is
        ! the head, not a position).
        m = row_match_mask(ms%tags, rel, tag, head, row_mask + 1)
        lo = max(ms%frame_start, ip - 2**ms%p%window_log)
        attempts = 2**min(ms%p%search_log, ms%row_log)
        best = 3
        best_off = 0
        do while (m /= 0 .and. attempts > 0)
            bit = trailz(m)
            m = ibclr(m, bit)
            pos = iand(head + bit, row_mask)
            if (pos == 0) cycle
            cand = ms%hash(rel + pos)
            if (cand < lo) exit
            attempts = attempts - 1
            ! Compare the 4 bytes ending at the current best length first.
            if (read32(ms%win, cand + best - 3) == read32(ms%win, ip + best - 3)) then
                l = count_match(ms%win, ip, cand, iend)
                if (l > best) then
                    best = l
                    best_off = ip - cand
                    if (ip + l == iend) exit
                end if
            end if
        end do

        ! Insert ip (it saves a step at the next search).
        call row_next(ms%tags, rel, row_mask, pos)
        ms%tags(rel + pos) = byte_of(tag)
        ms%hash(rel + pos) = ms%next_to_update
        ms%next_to_update = ms%next_to_update + 1
    end subroutine row_find

    !> Insert the positions from next_to_update up to ip (excluded) into the
    !> rows; after a long match, only those at its start and end.
    subroutine row_update(ms, ip, mls, hbits)
        type(match_state), intent(inout) :: ms  !! the state
        integer, intent(in) :: ip  !! insert up to here
        integer, intent(in) :: mls  !! bytes hashed
        integer, intent(in) :: hbits  !! bits of the row hash (row and tag)
        integer :: idx
        idx = ms%next_to_update
        if (ip - idx > row_skip_threshold) then
            call row_insert(ms%win, ms%hash, ms%tags, idx, idx + row_update_first, mls, hbits, ms%row_log)
            idx = ip - row_update_last
        end if
        call row_insert(ms%win, ms%hash, ms%tags, idx, ip, mls, hbits, ms%row_log)
        ms%next_to_update = ip
    end subroutine row_update

    !> Insert the positions first..last-1 into their rows.
    pure subroutine row_insert(win, hash, tags, first, last, mls, hbits, row_log)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(inout), contiguous :: hash(0:)  !! the rows' positions
        integer(int8), intent(inout), contiguous :: tags(0:)  !! the rows' tags
        integer, intent(in) :: first  !! first position to insert
        integer, intent(in) :: last  !! end of the positions to insert
        integer, intent(in) :: mls  !! bytes hashed
        integer, intent(in) :: hbits  !! bits of the row hash
        integer, intent(in) :: row_log  !! log2 of the slots per row
        integer :: i, h, rel, pos, row_mask
        row_mask = 2**row_log - 1
        do i = first, last - 1
            h = hash_bytes(win, i, mls, hbits)
            rel = shiftl(shiftr(h, row_tag_bits), row_log)
            call row_next(tags, rel, row_mask, pos)
            tags(rel + pos) = byte_of(iand(h, 255))
            hash(rel + pos) = i
        end do
    end subroutine row_insert

    !> Advance the head of the row at tags(rel) and return the slot to
    !> write: slots 1..row_mask are used in turn, from the last down, so
    !> that from the head on they go from newest to oldest.
    pure subroutine row_next(tags, rel, row_mask, pos)
        integer(int8), intent(inout), contiguous :: tags(0:)  !! the tag table
        integer, intent(in) :: rel  !! first slot of the row
        integer, intent(in) :: row_mask  !! slots per row - 1
        integer, intent(out) :: pos  !! the slot to write
        pos = iand(ubyte(tags(rel)) - 1, row_mask)
        if (pos == 0) pos = row_mask
        tags(rel) = int(pos, int8)
    end subroutine row_next

    !> Bit k set if slot (head + k) mod n of the row at tags(rel) has the
    !> tag `tag` (n = 16, 32 or 64 slots).
    !>
    !> Four slots at a time without branches: after XOR with the tag, a
    !> byte is zero where the tags match; ((x | 0x80) - 0x01) | x has the
    !> high bit of each byte set exactly where the byte is non-zero, and a
    !> multiplication gathers the four high bits into adjacent bits (the
    !> reference's SWAR code, on 32-bit pieces so nothing overflows).
    pure integer(int64) function row_match_mask(tags, rel, tag, head, n) result(m)
        integer(int8), intent(in), contiguous :: tags(0:)  !! the tag table
        integer, intent(in) :: rel  !! first slot of the row
        integer, intent(in) :: tag  !! the tag looked for, 0..255
        integer, intent(in) :: head  !! the row's head
        integer, intent(in) :: n  !! slots in the row
        integer(int64), parameter :: x01 = 16843009_int64       ! 0x01010101
        integer(int64), parameter :: x80 = 2155905152_int64     ! 0x80808080
        integer(int64), parameter :: gather = 2113665_int64     ! 0x00204081: bits 7, 15, 23, 31 to 21..24
        integer(int64) :: splat, x, y, z, nonzero
        integer :: i, half
        splat = tag * x01
        nonzero = 0
        do i = n - 8, 0, -8
            x = read64(tags, rel + i)
            do half = 1, 0, -1
                ! Bytes i + 4*half .. i + 4*half + 3: bit k of the result
                ! is set if byte k is not zero.
                y = ieor(iand(shiftr(x, 32 * half), m32), splat)
                z = iand(ior(ior(y, x80) - x01, y), x80)
                nonzero = ior(shiftl(nonzero, 4), iand(shiftr(shiftr(z, 7) * gather, 21), 15_int64))
            end do
        end do
        ! Rotate the n bits right by head (with shifts: ishftc with a size
        ! is a library call in gfortran).
        m = not(nonzero)
        if (n < 64) m = iand(m, shiftl(1_int64, n) - 1)
        if (head > 0) m = ior(shiftr(m, head), shiftl(m, n - head))
        if (n < 64) m = iand(m, shiftl(1_int64, n) - 1)
    end function row_match_mask

    !> Unsigned value of a byte.
    elemental integer function ubyte(b)
        integer(int8), intent(in) :: b  !! the byte
        ubyte = iand(int(b), 255)
    end function ubyte

    !> The byte with unsigned value v (0..255).
    elemental integer(int8) function byte_of(v)
        integer, intent(in) :: v  !! the value
        byte_of = int(v - shiftl(shiftr(v, 7), 8), int8)
    end function byte_of

    ! ------------------------------------------------------------------------
    ! shared helpers
    ! ------------------------------------------------------------------------

    !> Extend a match at `start` backwards over equal bytes, down to the
    !> anchor and the start of the frame.
    pure subroutine catch_up(win, anchor, fstart, off, start, ml)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in) :: anchor  !! the match may not start before this
        integer, intent(in) :: fstart  !! first position of the frame
        integer, intent(in) :: off  !! match distance
        integer, intent(inout) :: start  !! match start
        integer, intent(inout) :: ml  !! match length
        do while (start > anchor .and. start - off > fstart)
            if (win(start - 1) /= win(start - 1 - off)) exit
            start = start - 1
            ml = ml + 1
        end do
    end subroutine catch_up

    !> A repeat offset if it reaches inside the frame and the window from ip, else 0.
    pure integer function valid_rep(r, ip, fstart, wsize)
        integer, intent(in) :: r  !! the repeat offset
        integer, intent(in) :: ip  !! current position
        integer, intent(in) :: fstart  !! first position of the frame
        integer, intent(in) :: wsize  !! window size
        valid_rep = r
        if (r > ip - fstart .or. r > wsize) valid_rep = 0
    end function valid_rep

end module zip_zstd_match
