!> DEFLATE tables and Huffman helpers shared by the encoder and decoder.
module zip_huffman
    use zip_kinds, only: int64
    implicit none
    private

    public :: len_base, len_extra, dist_base, dist_extra, clen_order
    public :: length_symbol, distance_symbol
    public :: reversed_codes
    public :: huffman_lengths

    !> Base lengths and extra bits for length symbols 257..285.
    integer, parameter :: len_base(257:285) = [3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31, &
                                               35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258]
    integer, parameter :: len_extra(257:285) = [0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, &
                                                3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0]
    !> Base distances and extra bits for distance symbols 0..29.
    integer, parameter :: dist_base(0:29) = [1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193, &
                                             257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145, &
                                             8193, 12289, 16385, 24577]
    integer, parameter :: dist_extra(0:29) = [0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, &
                                              7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13, 13]
    !> Order in which code-length code lengths are stored in a dynamic block header.
    integer, parameter :: clen_order(19) = [16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15]

contains

    !> Length symbol (257..285) for a match length of 3..258.
    elemental integer function length_symbol(length)
        integer, intent(in) :: length  !! match length, 3..258
        integer :: l, b
        l = length - 3
        if (length == 258) then
            length_symbol = 285
        else if (l < 8) then
            length_symbol = 257 + l
        else
            b = bit_size(l) - 1 - leadz(l)
            length_symbol = 257 + 4 * (b - 1) + iand(shiftr(l, b - 2), 3)
        end if
    end function length_symbol

    !> Distance symbol (0..29) for a distance of 1..32768.
    elemental integer function distance_symbol(dist)
        integer, intent(in) :: dist  !! match distance, 1..32768
        integer :: x, b
        x = dist - 1
        if (x < 4) then
            distance_symbol = x
        else
            b = bit_size(x) - 1 - leadz(x)
            distance_symbol = 2 * b + iand(shiftr(x, b - 1), 1)
        end if
    end function distance_symbol

    !> Canonical Huffman codes for the given code lengths, bit-reversed so
    !> they can be written least-significant bit first (as DEFLATE requires).
    pure function reversed_codes(lengths) result(codes)
        integer, intent(in) :: lengths(0:)  !! code length of each symbol (0 = unused), at most 15
        integer :: codes(0:size(lengths) - 1)
        integer :: count(0:15), next(1:15)
        integer :: s, l, code, c, r, i
        count = 0
        do s = 0, size(lengths) - 1
            count(lengths(s)) = count(lengths(s)) + 1
        end do
        count(0) = 0
        code = 0
        do l = 1, 15
            code = shiftl(code + count(l - 1), 1)
            next(l) = code
        end do
        codes = 0
        do s = 0, size(lengths) - 1
            l = lengths(s)
            if (l == 0) cycle
            c = next(l)
            next(l) = next(l) + 1
            r = 0
            do i = 1, l
                r = ior(shiftl(r, 1), iand(c, 1))
                c = shiftr(c, 1)
            end do
            codes(s) = r
        end do
    end function reversed_codes

    !> Code lengths of a Huffman code for `freq`, limited to `max_len` bits.
    !>
    !> Builds an optimal code (two-queue method). If it is too deep, codes
    !> longer than `max_len` are cut to `max_len`, and the code is made
    !> complete again by moving the deepest shorter leaves one level down,
    !> one at a time (as zlib's gen_bitlen); the longest codes then go to
    !> the rarest symbols. The result is always a complete code. Symbols
    !> with frequency 0 get length 0; a single used symbol gets length 1.
    subroutine huffman_lengths(freq, max_len, lengths)
        integer, intent(in) :: freq(0:)  !! symbol frequencies
        integer, intent(in) :: max_len  !! longest allowed code (15, or 7 for the code-length code)
        integer, intent(out) :: lengths(0:)  !! resulting code lengths, same size as freq
        integer :: sym(size(freq)), depth(2 * size(freq))
        integer :: bl_count(0:2 * size(freq))
        integer :: n, i, l, k, excess
        call plain_huffman(freq, sym, depth, n)
        lengths = 0
        if (n == 0) return
        if (n == 1) then
            lengths(sym(1)) = 1
            return
        end if
        if (maxval(depth(1:n)) <= max_len) then
            do i = 1, n
                lengths(sym(i)) = depth(i)
            end do
            return
        end if
        ! Count the codes of each length, cutting those that are too long,
        ! and measure how far over a complete code that goes (in units of
        ! 2**-max_len).
        bl_count = 0
        excess = -shiftl(1, max_len)
        do i = 1, n
            l = min(depth(i), max_len)
            bl_count(l) = bl_count(l) + 1
            excess = excess + shiftl(1, max_len - l)
        end do
        ! Each step turns a leaf above max_len into a node with two leaves
        ! one level down (itself and a cut leaf), which removes one unit.
        do k = 1, excess
            l = max_len - 1
            do while (bl_count(l) == 0)
                l = l - 1
            end do
            bl_count(l) = bl_count(l) - 1
            bl_count(l + 1) = bl_count(l + 1) + 2
            bl_count(max_len) = bl_count(max_len) - 1
        end do
        ! sym is in ascending order of frequency: the rarest get the longest codes.
        i = 1
        do l = max_len, 1, -1
            do k = 1, bl_count(l)
                lengths(sym(i)) = l
                i = i + 1
            end do
        end do
    end subroutine huffman_lengths

    !> Unrestricted optimal Huffman code (two-queue algorithm): the `n` used
    !> symbols in ascending order of frequency (ties by symbol), and the
    !> depth of each in the tree.
    subroutine plain_huffman(freq, sym, depth, n)
        integer, intent(in) :: freq(0:)  !! symbol frequencies
        integer, intent(out) :: sym(:)  !! sym(1:n): the used symbols, rarest first
        integer, intent(out) :: depth(:)  !! depth(1:n): their code lengths (depth(n+1:2n-1): inner nodes)
        integer, intent(out) :: n  !! number of used symbols
        integer :: weight(2 * size(freq)), parent(2 * size(freq))
        integer(int64) :: key(size(freq)), tmp(size(freq)), kmax
        integer :: i, k, leaf, inner, next_node, a, b, shift, bucket(0:255), c

        n = 0
        do i = 0, size(freq) - 1
            if (freq(i) > 0) then
                n = n + 1
                ! Frequency, then symbol: the order of a stable sort by frequency.
                key(n) = shiftl(int(freq(i), int64), 9) + i
            end if
        end do
        if (n <= 1) then
            if (n == 1) sym(1) = int(iand(key(1), 511_int64))
            depth(1:n) = 1
            return
        end if
        ! Radix sort of the keys, a byte at a time, as far as the largest needs.
        kmax = maxval(key(1:n))
        shift = 0
        do while (shiftr(kmax, shift) > 0)
            bucket = 0
            do i = 1, n
                c = int(iand(shiftr(key(i), shift), 255_int64))
                bucket(c) = bucket(c) + 1
            end do
            k = 0
            do c = 0, 255
                k = k + bucket(c)
                bucket(c) = k - bucket(c)
            end do
            do i = 1, n
                c = int(iand(shiftr(key(i), shift), 255_int64))
                bucket(c) = bucket(c) + 1
                tmp(bucket(c)) = key(i)
            end do
            key(1:n) = tmp(1:n)
            shift = shift + 8
        end do
        do i = 1, n
            sym(i) = int(iand(key(i), 511_int64))
            weight(i) = int(shiftr(key(i), 9))
        end do
        ! Leaves are 1..n (ascending); internal nodes n+1.. are created in
        ! ascending weight order, so each queue's front is its minimum.
        leaf = 1
        inner = n + 1
        next_node = n + 1
        do k = 1, n - 1
            a = take()
            b = take()
            weight(next_node) = weight(a) + weight(b)
            parent(a) = next_node
            parent(b) = next_node
            next_node = next_node + 1
        end do
        depth(2 * n - 1) = 0
        do i = 2 * n - 2, 1, -1
            depth(i) = depth(parent(i)) + 1
        end do

    contains

        !> Remove and return the lighter front node of the two queues (leaves win ties).
        integer function take()
            if (leaf <= n) then
                if (inner >= next_node) then
                    take = leaf
                    leaf = leaf + 1
                    return
                end if
                if (weight(leaf) <= weight(inner)) then
                    take = leaf
                    leaf = leaf + 1
                    return
                end if
            end if
            take = inner
            inner = inner + 1
        end function take

    end subroutine plain_huffman

end module zip_huffman
