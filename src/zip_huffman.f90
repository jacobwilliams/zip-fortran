!> DEFLATE tables and Huffman helpers shared by the encoder and decoder.
module zip_huffman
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
    !> Builds an optimal code (two-queue method). If it is too deep, the
    !> frequencies are halved (keeping used symbols at least 1) and the code
    !> rebuilt, which converges to a balanced code. Symbols with frequency 0
    !> get length 0; a single used symbol gets length 1.
    subroutine huffman_lengths(freq, max_len, lengths)
        integer, intent(in) :: freq(0:)  !! symbol frequencies
        integer, intent(in) :: max_len  !! longest allowed code (15, or 7 for the code-length code)
        integer, intent(out) :: lengths(0:)  !! resulting code lengths, same size as freq
        integer :: f(0:size(freq) - 1)
        f = freq
        do
            call plain_huffman(f, lengths)
            if (maxval(lengths) <= max_len) exit
            where (f > 0) f = max(1, f / 2)
        end do
    end subroutine huffman_lengths

    !> Unrestricted optimal Huffman code lengths (two-queue algorithm).
    subroutine plain_huffman(freq, lengths)
        integer, intent(in) :: freq(0:)  !! symbol frequencies
        integer, intent(out) :: lengths(0:)  !! code lengths
        integer :: sym(size(freq)), weight(2 * size(freq)), parent(2 * size(freq)), depth(2 * size(freq))
        integer :: n, i, j, k, leaf, inner, next_node, a, b, t

        lengths = 0
        n = 0
        do i = 0, size(freq) - 1
            if (freq(i) > 0) then
                n = n + 1
                sym(n) = i
            end if
        end do
        if (n == 0) return
        if (n == 1) then
            lengths(sym(1)) = 1
            return
        end if
        ! Insertion sort of the used symbols by frequency (n <= 288).
        do i = 2, n
            t = sym(i)
            j = i - 1
            do while (j >= 1)
                if (freq(sym(j)) <= freq(t)) exit
                sym(j + 1) = sym(j)
                j = j - 1
            end do
            sym(j + 1) = t
        end do
        do i = 1, n
            weight(i) = freq(sym(i))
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
        do i = 1, n
            lengths(sym(i)) = depth(i)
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
