!> Zstandard format constants (RFC 8878) shared by the encoder and decoder.
!>
!> Literal lengths, match lengths and offsets are coded as a code plus extra
!> bits. This module holds the code tables, the predefined FSE distributions
!> used when a block does not describe its own, and the mapping from values
!> to codes.
!>
!> The tables are those of RFC 8878 and of the reference implementation
!> (https://github.com/facebook/zstd, BSD licence,
!> Copyright (c) Meta Platforms, Inc. and affiliates).
module zip_zstd_tables
    use zip_kinds, only: int64
    implicit none
    private

    ! --- frames and blocks ---------------------------------------------------
    !> Magic number at the start of every Zstandard frame.
    integer(int64), parameter, public :: zstd_magic = int(z'FD2FB528', int64)
    !> Skippable frames have magic numbers 0x184D2A50 to 0x184D2A5F.
    integer(int64), parameter, public :: zstd_skippable_magic = int(z'184D2A50', int64)
    !> Largest block (compressed or not).
    integer, parameter, public :: zstd_block_max = 131072
    !> Smallest window the format allows (log2).
    integer, parameter, public :: zstd_window_log_min = 10
    !> Largest window this decoder accepts (log2), as the reference decoder by default.
    integer, parameter, public :: zstd_window_log_max = 27
    !> Block types.
    integer, parameter, public :: block_raw = 0, block_rle = 1, block_compressed = 2, block_reserved = 3

    ! --- literals and sequences --------------------------------------------
    !> Encoding types of the literals section and of each sequence code table.
    integer, parameter, public :: set_basic = 0, set_rle = 1, set_compressed = 2, set_repeat = 3
    !> Longest Huffman code for literals (the reference decoder accepts 12).
    integer, parameter, public :: huf_max_bits = 11
    integer, parameter, public :: huf_max_bits_decode = 12
    !> Largest literal symbol.
    integer, parameter, public :: huf_max_symbol = 255
    !> Largest accuracy log of the FSE code compressing Huffman weights.
    integer, parameter, public :: huf_weights_log_max = 6
    !> Fewest literals allowed in 4-stream Huffman mode.
    integer, parameter, public :: min_literals_4_streams = 6

    integer, parameter, public :: max_ll = 35   !! largest literal-length code
    integer, parameter, public :: max_ml = 52   !! largest match-length code
    integer, parameter, public :: max_of = 31   !! largest offset code
    integer, parameter, public :: ll_log_max = 9   !! largest literal-length table accuracy
    integer, parameter, public :: ml_log_max = 9   !! largest match-length table accuracy
    integer, parameter, public :: of_log_max = 8   !! largest offset table accuracy
    integer, parameter, public :: min_match = 3    !! shortest match

    !> Literal-length codes: base value and number of extra bits.
    integer, parameter, public :: ll_base(0:max_ll) = [ &
        0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, &
        16, 18, 20, 22, 24, 28, 32, 40, 48, 64, 128, 256, 512, 1024, 2048, 4096, &
        8192, 16384, 32768, 65536]
    integer, parameter, public :: ll_bits(0:max_ll) = [ &
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, &
        1, 1, 1, 1, 2, 2, 3, 3, 4, 6, 7, 8, 9, 10, 11, 12, &
        13, 14, 15, 16]

    !> Match-length codes: base value and number of extra bits.
    integer, parameter, public :: ml_base(0:max_ml) = [ &
        3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, &
        19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, &
        35, 37, 39, 41, 43, 47, 51, 59, 67, 83, 99, 131, 259, 515, 1027, 2051, &
        4099, 8195, 16387, 32771, 65539]
    integer, parameter, public :: ml_bits(0:max_ml) = [ &
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, &
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, &
        1, 1, 1, 1, 2, 2, 3, 3, 4, 4, 5, 7, 8, 9, 10, 11, &
        12, 13, 14, 15, 16]

    !> Predefined distributions (accuracy logs 6, 6 and 5).
    integer, parameter, public :: ll_default_log = 6
    integer, parameter, public :: ml_default_log = 6
    integer, parameter, public :: of_default_log = 5
    integer, parameter, public :: of_default_max = 28
    integer, parameter, public :: ll_default_norm(0:max_ll) = [ &
        4, 3, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 1, 1, 1, &
        2, 2, 2, 2, 2, 2, 2, 2, 2, 3, 2, 1, 1, 1, 1, 1, &
        -1, -1, -1, -1]
    integer, parameter, public :: ml_default_norm(0:max_ml) = [ &
        1, 4, 3, 2, 2, 2, 2, 2, 2, 1, 1, 1, 1, 1, 1, 1, &
        1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, &
        1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, -1, -1, &
        -1, -1, -1, -1, -1]
    integer, parameter, public :: of_default_norm(0:of_default_max) = [ &
        1, 1, 1, 1, 1, 1, 2, 2, 2, 1, 1, 1, 1, 1, 1, 1, &
        1, 1, 1, 1, 1, 1, 1, 1, -1, -1, -1, -1, -1]

    !> Codes of literal lengths 0..63 (longer ones: highbit + 19).
    integer, parameter :: ll_code_tab(0:63) = [ &
        0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, &
        16, 16, 17, 17, 18, 18, 19, 19, 20, 20, 20, 20, 21, 21, 21, 21, &
        22, 22, 22, 22, 22, 22, 22, 22, 23, 23, 23, 23, 23, 23, 23, 23, &
        24, 24, 24, 24, 24, 24, 24, 24, 24, 24, 24, 24, 24, 24, 24, 24]
    !> Codes of match lengths minus 3, 0..127 (longer ones: highbit + 36).
    integer, parameter :: ml_code_tab(0:127) = [ &
        0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, &
        16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, &
        32, 32, 33, 33, 34, 34, 35, 35, 36, 36, 36, 36, 37, 37, 37, 37, &
        38, 38, 38, 38, 38, 38, 38, 38, 39, 39, 39, 39, 39, 39, 39, 39, &
        40, 40, 40, 40, 40, 40, 40, 40, 40, 40, 40, 40, 40, 40, 40, 40, &
        41, 41, 41, 41, 41, 41, 41, 41, 41, 41, 41, 41, 41, 41, 41, 41, &
        42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, &
        42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42]

    public :: ll_code, ml_code, highbit, seq_codes

contains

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

    !> Position of the highest set bit of v > 0 (highbit(1) = 0).
    elemental integer function highbit(v)
        integer, intent(in) :: v  !! a positive value
        highbit = bit_size(v) - 1 - leadz(v)
    end function highbit

    !> The literal-length, offset and match-length codes of n sequences
    !> (the reference's ZSTD_seqToCodes), and how often each code occurs.
    pure subroutine seq_codes(ll, ml, ofb, n, codes, count)
        integer, intent(in), contiguous :: ll(:)  !! literal lengths
        integer, intent(in), contiguous :: ml(:)  !! match lengths
        integer, intent(in), contiguous :: ofb(:)  !! offset values (1-3 repeat codes, else offset + 3)
        integer, intent(in) :: n  !! number of sequences
        integer, intent(out), contiguous :: codes(:, :)  !! codes(i, 1:3): literal-length, offset, match-length code
        integer, intent(out) :: count(0:max_ml, 3)  !! number of sequences with each code, per kind
        integer :: i, c1, c2, c3
        count = 0
        do i = 1, n
            c1 = ll_code(ll(i))
            c2 = highbit(ofb(i))
            c3 = ml_code(ml(i) - min_match)
            codes(i, 1) = c1
            codes(i, 2) = c2
            codes(i, 3) = c3
            count(c1, 1) = count(c1, 1) + 1
            count(c2, 2) = count(c2, 2) + 1
            count(c3, 3) = count(c3, 3) + 1
        end do
    end subroutine seq_codes

end module zip_zstd_tables
