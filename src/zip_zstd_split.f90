!> Block splitting for the Zstandard encoder: where to end a block so that
!> data with different statistics gets separate entropy tables.
!>
!> Before parsing, `pre_split` compares byte-pair histograms
!> ("fingerprints") of 8 KiB chunks of a full 128 KiB block and ends the
!> block at the first chunk that differs too much from those before it.
!> The stronger the strategy, the more pairs are sampled. Only full
!> blocks are split, and only once the frame has saved a few bytes, so
!> that incompressible data does not grow.
!>
!> Ported from `zstd_preSplit.c` of https://github.com/facebook/zstd
!> (BSD licence, Copyright (c) Meta Platforms, Inc. and affiliates).
module zip_zstd_split
    use zip_kinds, only: int8, int64
    use zip_zstd_tables, only: zstd_block_max
    use zip_zstd_match, only: strat_fast, strat_dfast, strat_greedy, strat_lazy, strat_lazy2, strat_btlazy2
    implicit none
    private

    public :: pre_split

    !> Chunk compared at a time.
    integer, parameter :: chunk_size = 8192
    !> A split needs distance >= (14 + penalty)/16 of the "expected" distance.
    integer, parameter :: threshold_rate = 16, threshold_base = threshold_rate - 2, threshold_penalty = 3
    !> Byte sampled for the quick border comparison.
    integer, parameter :: segment_size = 512
    !> Multiplier of the 2-byte hash (Knuth's).
    integer(int64), parameter :: knuth = 2654435769_int64

    !> Byte-pair counts of some data.
    type :: fingerprint
        integer(int64) :: events(0:1023) = 0  !! counts per hash
        integer(int64) :: n = 0               !! number of pairs counted
    end type fingerprint

contains

    !> Size of the next block of win(start:start+avail-1) (ZSTD_optimalBlockSize):
    !> at most zstd_block_max, shorter where the data's statistics change.
    !> `savings` is the input consumed minus the output produced so far.
    pure integer function pre_split(win, start, avail, strategy, savings) result(n)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in) :: start  !! first position of the block
        integer, intent(in) :: avail  !! bytes available from start
        integer, intent(in) :: strategy  !! the level's strategy
        integer(int64), intent(in) :: savings  !! bytes saved so far in the frame
        n = min(avail, zstd_block_max)
        if (avail < zstd_block_max .or. savings < 3) return
        select case (strategy)
        case (strat_fast)
            n = from_borders(win, start)
        case (strat_dfast)
            n = by_chunks(win, start, 43, 8)
        case (strat_greedy, strat_lazy)
            n = by_chunks(win, start, 11, 9)
        case (strat_lazy2, strat_btlazy2)
            n = by_chunks(win, start, 5, 10)
        case default
            n = by_chunks(win, start, 1, 10)
        end select
    end function pre_split

    !> Fingerprint of the `size` bytes at win(start), sampling every `rate`-th pair.
    pure function record(win, start, size, rate, hlog) result(fp)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in) :: start  !! first byte
        integer, intent(in) :: size  !! number of bytes
        integer, intent(in) :: rate  !! sampling step
        integer, intent(in) :: hlog  !! hash size in bits (8: the first byte itself)
        type(fingerprint) :: fp
        integer :: k, limit, h
        integer(int64) :: v
        limit = size - 1
        do k = 0, limit - 1, rate
            if (hlog == 8) then
                h = iand(int(win(start + k)), 255)
            else
                v = iand(int(win(start + k), int64), 255_int64) + 256 * iand(int(win(start + k + 1), int64), 255_int64)
                h = int(shiftr(iand(v * knuth, 4294967295_int64), 32 - hlog))
            end if
            fp%events(h) = fp%events(h) + 1
        end do
        fp%n = limit / rate
    end function record

    !> Distance between two fingerprints, each scaled by the other's count.
    pure integer(int64) function distance(a, b)
        type(fingerprint), intent(in) :: a, b  !! the fingerprints
        distance = sum(abs(a%events * b%n - b%events * a%n))
    end function distance

    !> True if `new` differs too much from `past`.
    pure logical function differs(past, new, penalty)
        type(fingerprint), intent(in) :: past  !! data so far
        type(fingerprint), intent(in) :: new  !! next chunk
        integer, intent(in) :: penalty  !! raises the threshold near the block's start
        differs = distance(past, new) >= past%n * new%n * (threshold_base + penalty) / threshold_rate
    end function differs

    !> Split at the first 8 KiB chunk unlike the ones before it.
    pure integer function by_chunks(win, start, rate, hlog) result(n)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in) :: start  !! block start
        integer, intent(in) :: rate  !! sampling step
        integer, intent(in) :: hlog  !! hash size in bits
        type(fingerprint) :: past, new
        integer :: pos, penalty
        penalty = threshold_penalty
        past = record(win, start, chunk_size, rate, hlog)
        do pos = chunk_size, zstd_block_max - chunk_size, chunk_size
            new = record(win, start + pos, chunk_size, rate, hlog)
            if (differs(past, new, penalty)) then
                n = pos
                return
            end if
            past%events = past%events + new%events
            past%n = past%n + new%n
            if (penalty > 0) penalty = penalty - 1
        end do
        n = zstd_block_max
    end function by_chunks

    !> Quick variant: compare the block's two ends, then its middle, and
    !> split at 32, 64 or 96 KiB if they differ.
    pure integer function from_borders(win, start) result(n)
        integer(int8), intent(in), contiguous :: win(0:)  !! the window
        integer, intent(in) :: start  !! block start
        type(fingerprint) :: first, last, middle
        integer(int64) :: d_first, d_last
        first = histogram(start)
        last = histogram(start + zstd_block_max - segment_size)
        n = zstd_block_max
        if (.not. differs(first, last, 0)) return
        middle = histogram(start + 65536 - 256)  ! centred on the middle
        d_first = distance(first, middle)
        d_last = distance(last, middle)
        if (abs(d_first - d_last) < 87381) then  ! segment_size**2 / 3
            n = 65536
        else if (d_first > d_last) then
            n = 32768
        else
            n = 98304
        end if
    contains
        !> Byte histogram of the segment at win(i).
        pure function histogram(i) result(fp)
            integer, intent(in) :: i  !! segment start
            type(fingerprint) :: fp
            integer :: k, b
            do k = i, i + segment_size - 1
                b = iand(int(win(k)), 255)
                fp%events(b) = fp%events(b) + 1
            end do
            fp%n = segment_size
        end function histogram
    end function from_borders

end module zip_zstd_split
