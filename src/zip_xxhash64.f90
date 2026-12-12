!> XXH64, the 64-bit xxHash checksum (seed 0 by default).
!>
!> Zstandard frames may end with the low 32 bits of the XXH64 of their
!> decompressed content. This module computes it incrementally.
!>
!> XXH64 works on unsigned 64-bit integers with wrap-around arithmetic,
!> which standard Fortran does not have: signed overflow is not defined.
!> Values are therefore kept as `int64` bit patterns, and addition and
!> multiplication modulo 2**64 are done on 32-bit and 16-bit pieces whose
!> products and sums always fit. Only bit operations (`iand`, `ieor`,
!> `shiftl`, `shiftr`) touch the full 64 bits.
!>
!> Algorithm by Yann Collet: https://github.com/Cyan4973/xxHash (BSD licence,
!> Copyright (c) Yann Collet - Meta Platforms, Inc; as also shipped in
!> Zstandard's `xxhash.h`).
module zip_xxhash64
    use zip_kinds, only: int8, int64
    implicit none
    private

    public :: xxh64_state, xxh64

    integer(int64), parameter :: m16 = 65535_int64
    integer(int64), parameter :: m32 = 4294967295_int64

    !> The five XXH64 primes, assembled from 32-bit halves (a BOZ constant
    !> above huge(0_int64) is not portable).
    integer(int64), parameter :: p1 = ior(shiftl(int(z'9E3779B1', int64), 32), int(z'85EBCA87', int64))
    integer(int64), parameter :: p2 = ior(shiftl(int(z'C2B2AE3D', int64), 32), int(z'27D4EB4F', int64))
    integer(int64), parameter :: p3 = ior(shiftl(int(z'165667B1', int64), 32), int(z'9E3779F9', int64))
    integer(int64), parameter :: p4 = ior(shiftl(int(z'85EBCA77', int64), 32), int(z'C2B2AE63', int64))
    integer(int64), parameter :: p5 = ior(shiftl(int(z'27D4EB2F', int64), 32), int(z'165667C5', int64))

    !> Running state of an XXH64 computation.
    type :: xxh64_state
        integer(int64) :: v(4) = 0              !! the four accumulators
        integer(int64) :: seed = 0              !! the seed
        integer(int64) :: total = 0             !! bytes hashed so far
        integer(int8) :: mem(32) = 0_int8       !! bytes not yet forming a full 32-byte stripe
        integer :: mem_n = 0                    !! number of valid bytes in mem
    contains
        procedure :: reset => xxh64_reset
        procedure :: update => xxh64_update
        procedure :: digest => xxh64_digest
    end type xxh64_state

contains

    !> Start a new computation.
    pure subroutine xxh64_reset(self, seed)
        class(xxh64_state), intent(inout) :: self  !! the state
        integer(int64), intent(in), optional :: seed  !! seed (default 0)
        self%seed = 0
        if (present(seed)) self%seed = seed
        self%v(1) = add64(add64(self%seed, p1), p2)
        self%v(2) = add64(self%seed, p2)
        self%v(3) = self%seed
        self%v(4) = add64(self%seed, neg64(p1))
        self%total = 0
        self%mem_n = 0
    end subroutine xxh64_reset

    !> Hash more bytes.
    pure subroutine xxh64_update(self, data)
        class(xxh64_state), intent(inout) :: self  !! the state (reset first)
        integer(int8), intent(in) :: data(:)  !! the next bytes
        integer :: p, n, k
        n = size(data)
        self%total = self%total + n
        p = 1
        if (self%mem_n > 0) then
            k = min(32 - self%mem_n, n)
            self%mem(self%mem_n + 1:self%mem_n + k) = data(1:k)
            self%mem_n = self%mem_n + k
            p = 1 + k
            if (self%mem_n < 32) return
            call stripe(self%v, self%mem, 1)
            self%mem_n = 0
        end if
        do while (p + 31 <= n)
            call stripe(self%v, data, p)
            p = p + 32
        end do
        if (p <= n) then
            self%mem_n = n - p + 1
            self%mem(1:self%mem_n) = data(p:n)
        end if
    end subroutine xxh64_update

    !> The hash of everything given so far (the state is not changed).
    pure integer(int64) function xxh64_digest(self) result(h)
        class(xxh64_state), intent(in) :: self  !! the state
        integer :: p
        if (self%total >= 32) then
            h = add64(add64(rotl(self%v(1), 1), rotl(self%v(2), 7)), add64(rotl(self%v(3), 12), rotl(self%v(4), 18)))
            h = merge_round(h, self%v(1))
            h = merge_round(h, self%v(2))
            h = merge_round(h, self%v(3))
            h = merge_round(h, self%v(4))
        else
            h = add64(self%seed, p5)
        end if
        h = add64(h, self%total)
        p = 1
        do while (p + 7 <= self%mem_n)
            h = ieor(h, xround(0_int64, le64(self%mem, p)))
            h = add64(mul64(rotl(h, 27), p1), p4)
            p = p + 8
        end do
        if (p + 3 <= self%mem_n) then
            h = ieor(h, mul64(le32(self%mem, p), p1))
            h = add64(mul64(rotl(h, 23), p2), p3)
            p = p + 4
        end if
        do while (p <= self%mem_n)
            h = ieor(h, mul64(iand(int(self%mem(p), int64), 255_int64), p5))
            h = mul64(rotl(h, 11), p1)
            p = p + 1
        end do
        h = ieor(h, shiftr(h, 33))
        h = mul64(h, p2)
        h = ieor(h, shiftr(h, 29))
        h = mul64(h, p3)
        h = ieor(h, shiftr(h, 32))
    end function xxh64_digest

    !> XXH64 of a whole array in one call.
    pure integer(int64) function xxh64(data, seed)
        integer(int8), intent(in) :: data(:)  !! the bytes
        integer(int64), intent(in), optional :: seed  !! seed (default 0)
        type(xxh64_state) :: s
        call s%reset(seed)
        call s%update(data)
        xxh64 = s%digest()
    end function xxh64

    !> Process one 32-byte stripe starting at buf(p).
    pure subroutine stripe(v, buf, p)
        integer(int64), intent(inout) :: v(4)  !! the accumulators
        integer(int8), intent(in) :: buf(:)  !! the data
        integer, intent(in) :: p  !! index of the stripe's first byte
        v(1) = xround(v(1), le64(buf, p))
        v(2) = xround(v(2), le64(buf, p + 8))
        v(3) = xround(v(3), le64(buf, p + 16))
        v(4) = xround(v(4), le64(buf, p + 24))
    end subroutine stripe

    !> One accumulator round: acc = rotl(acc + input*P2, 31) * P1.
    elemental integer(int64) function xround(acc, input)
        integer(int64), intent(in) :: acc  !! the accumulator
        integer(int64), intent(in) :: input  !! 8 input bytes
        xround = mul64(rotl(add64(acc, mul64(input, p2)), 31), p1)
    end function xround

    !> Fold accumulator `val` into the hash.
    elemental integer(int64) function merge_round(acc, val)
        integer(int64), intent(in) :: acc  !! the hash so far
        integer(int64), intent(in) :: val  !! an accumulator
        merge_round = add64(mul64(ieor(acc, xround(0_int64, val)), p1), p4)
    end function merge_round

    !> x + y modulo 2**64.
    elemental integer(int64) function add64(x, y)
        integer(int64), intent(in) :: x  !! first operand (bit pattern)
        integer(int64), intent(in) :: y  !! second operand (bit pattern)
        integer(int64) :: lo, hi
        lo = iand(x, m32) + iand(y, m32)
        hi = shiftr(x, 32) + shiftr(y, 32) + shiftr(lo, 32)
        add64 = ior(shiftl(iand(hi, m32), 32), iand(lo, m32))
    end function add64

    !> -x modulo 2**64.
    elemental integer(int64) function neg64(x)
        integer(int64), intent(in) :: x  !! the operand (bit pattern)
        neg64 = add64(not(x), 1_int64)
    end function neg64

    !> x * y modulo 2**64, from 16- and 32-bit partial products.
    elemental integer(int64) function mul64(x, y)
        integer(int64), intent(in) :: x  !! first operand (bit pattern)
        integer(int64), intent(in) :: y  !! second operand (bit pattern)
        integer(int64) :: xl, xh, yl, yh, t1, t2, s, hi
        xl = iand(x, m32)
        xh = shiftr(x, 32)
        yl = iand(y, m32)
        yh = shiftr(y, 32)
        ! xl*yl in full: xl = a1*2**16 + a0.
        t1 = iand(xl, m16) * yl
        t2 = shiftr(xl, 16) * yl
        s = t1 + shiftl(iand(t2, m16), 16)
        hi = shiftr(s, 32) + shiftr(t2, 16) + mul32(xh, yl) + mul32(xl, yh)
        mul64 = ior(shiftl(iand(hi, m32), 32), iand(s, m32))
    end function mul64

    !> u * v modulo 2**32, for 32-bit u and v.
    elemental integer(int64) function mul32(u, v)
        integer(int64), intent(in) :: u  !! first operand, 0 <= u < 2**32
        integer(int64), intent(in) :: v  !! second operand, 0 <= v < 2**32
        mul32 = iand(iand(u, m16) * v + shiftl(iand(shiftr(u, 16) * v, m16), 16), m32)
    end function mul32

    !> Rotate the 64 bits of x left by r (0 < r < 64).
    elemental integer(int64) function rotl(x, r)
        integer(int64), intent(in) :: x  !! the value
        integer, intent(in) :: r  !! the rotation
        rotl = ior(shiftl(x, r), shiftr(x, 64 - r))
    end function rotl

    !> Little-endian 64-bit value of buf(p:p+7).
    pure integer(int64) function le64(buf, p)
        integer(int8), intent(in) :: buf(:)  !! the bytes
        integer, intent(in) :: p  !! index of the first byte
        integer :: k
        le64 = 0
        do k = 7, 0, -1
            le64 = ior(shiftl(le64, 8), iand(int(buf(p + k), int64), 255_int64))
        end do
    end function le64

    !> Little-endian 32-bit value of buf(p:p+3).
    pure integer(int64) function le32(buf, p)
        integer(int8), intent(in) :: buf(:)  !! the bytes
        integer, intent(in) :: p  !! index of the first byte
        integer :: k
        le32 = 0
        do k = 3, 0, -1
            le32 = ior(shiftl(le32, 8), iand(int(buf(p + k), int64), 255_int64))
        end do
    end function le32

end module zip_xxhash64
