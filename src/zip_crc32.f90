!> CRC-32 (ISO-HDLC / ZIP / zlib: reflected polynomial 0xEDB88320).
!>
!> Pieces of 512 bytes or more use the Chorba method (arXiv 2412.16398, as
!> zlib-ng's generic `crc32_chorba_small_nondestructive`): the CRC
!> polynomial divides a sparse polynomial, so 64-bit words of input are
!> folded into the next 40 bytes with XORs and logical shifts alone, about
!> twice as fast as tables. The
!> last 41 to 72 bytes, shorter pieces, and big-endian machines use
!> slicing-by-16: sixteen 256-entry tables let the loop consume 16 bytes
!> per iteration. All tables are compile-time constants (no lazy
!> initialization), so the module is thread-safe.
!>
!> CRC values are passed as int64 in the range 0..2**32-1. Start with 0 and
!> feed data in any number of pieces:
!>
!>     crc = 0
!>     crc = crc32_update(crc, chunk1)
!>     crc = crc32_update(crc, chunk2)
module zip_crc32
    use zip_kinds, only: int8, int32, int64
    implicit none
    private

    public :: crc32_update
    public :: crc32_string

    integer, private :: j

    !> Shortest piece for which the Chorba method is faster (measured: the
    !> two are equal at about 384 bytes).
    integer, parameter :: chorba_min = 512
    logical, parameter :: little_endian = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1
    integer(int64), parameter :: mask32 = int(z'FFFFFFFF', int64)

    integer(int32), parameter :: poly = int(z'EDB88320', int32)

    ! Table 0: CRC of each single byte, built by 8 rounds of bitwise division.
    integer(int32), parameter :: r0(0:255) = [(int(j, int32), j = 0, 255)]
    integer(int32), parameter :: r1(0:255) = merge(ieor(shiftr(r0,1),poly), shiftr(r0,1), btest(r0,0))
    integer(int32), parameter :: r2(0:255) = merge(ieor(shiftr(r1,1),poly), shiftr(r1,1), btest(r1,0))
    integer(int32), parameter :: r3(0:255) = merge(ieor(shiftr(r2,1),poly), shiftr(r2,1), btest(r2,0))
    integer(int32), parameter :: r4(0:255) = merge(ieor(shiftr(r3,1),poly), shiftr(r3,1), btest(r3,0))
    integer(int32), parameter :: r5(0:255) = merge(ieor(shiftr(r4,1),poly), shiftr(r4,1), btest(r4,0))
    integer(int32), parameter :: r6(0:255) = merge(ieor(shiftr(r5,1),poly), shiftr(r5,1), btest(r5,0))
    integer(int32), parameter :: r7(0:255) = merge(ieor(shiftr(r6,1),poly), shiftr(r6,1), btest(r6,0))
    integer(int32), parameter :: t0(0:255) = merge(ieor(shiftr(r7,1),poly), shiftr(r7,1), btest(r7,0))

    ! Table k: CRC of byte i followed by k zero bytes.
    integer(int32), parameter :: t1(0:255) = ieor(shiftr(t0,8), t0(iand(t0,255_int32)))
    integer(int32), parameter :: t2(0:255) = ieor(shiftr(t1,8), t0(iand(t1,255_int32)))
    integer(int32), parameter :: t3(0:255) = ieor(shiftr(t2,8), t0(iand(t2,255_int32)))
    integer(int32), parameter :: t4(0:255) = ieor(shiftr(t3,8), t0(iand(t3,255_int32)))
    integer(int32), parameter :: t5(0:255) = ieor(shiftr(t4,8), t0(iand(t4,255_int32)))
    integer(int32), parameter :: t6(0:255) = ieor(shiftr(t5,8), t0(iand(t5,255_int32)))
    integer(int32), parameter :: t7(0:255) = ieor(shiftr(t6,8), t0(iand(t6,255_int32)))
    integer(int32), parameter :: t8(0:255) = ieor(shiftr(t7,8), t0(iand(t7,255_int32)))
    integer(int32), parameter :: t9(0:255) = ieor(shiftr(t8,8), t0(iand(t8,255_int32)))
    integer(int32), parameter :: t10(0:255) = ieor(shiftr(t9,8), t0(iand(t9,255_int32)))
    integer(int32), parameter :: t11(0:255) = ieor(shiftr(t10,8), t0(iand(t10,255_int32)))
    integer(int32), parameter :: t12(0:255) = ieor(shiftr(t11,8), t0(iand(t11,255_int32)))
    integer(int32), parameter :: t13(0:255) = ieor(shiftr(t12,8), t0(iand(t12,255_int32)))
    integer(int32), parameter :: t14(0:255) = ieor(shiftr(t13,8), t0(iand(t13,255_int32)))
    integer(int32), parameter :: t15(0:255) = ieor(shiftr(t14,8), t0(iand(t14,255_int32)))

contains

    !> Continue a CRC-32 over `buf`. Pass crc = 0 to start a new one.
    pure function crc32_update(crc, buf) result(crc_out)
        integer(int64), intent(in) :: crc  !! CRC so far (0 to start)
        integer(int8), intent(in) :: buf(:)  !! next bytes of data
        integer(int64) :: crc_out
        if (little_endian .and. size(buf) >= chorba_min) then
            crc_out = crc32_chorba(crc, buf, size(buf))
        else
            crc_out = iand(int(not(slice16(not(u32_to_i32(crc)), buf)), int64), mask32)
        end if
    end function crc32_update

    !> Advance the CRC register `c` (the inverted CRC) over `buf` with
    !> slicing-by-16, then byte by byte.
    pure integer(int32) function slice16(c0, buf) result(c)
        integer(int32), intent(in) :: c0  !! the register before buf
        integer(int8), intent(in) :: buf(:)  !! the bytes
        integer(int32) :: one
        integer :: i, n
        c = c0
        n = size(buf)
        i = 1
        do while (i + 15 <= n)
            one = ieor(c, ior(ior(b(i), shiftl(b(i+1), 8)), ior(shiftl(b(i+2), 16), shiftl(b(i+3), 24))))
            c = ieor(ieor(ieor(ieor(t15(iand(one, 255_int32)), t14(iand(shiftr(one, 8), 255_int32))), &
                               ieor(t13(iand(shiftr(one, 16), 255_int32)), t12(shiftr(one, 24)))), &
                          ieor(ieor(t11(b(i+4)), t10(b(i+5))), ieor(t9(b(i+6)), t8(b(i+7))))), &
                     ieor(ieor(ieor(t7(b(i+8)), t6(b(i+9))), ieor(t5(b(i+10)), t4(b(i+11)))), &
                          ieor(ieor(t3(b(i+12)), t2(b(i+13))), ieor(t1(b(i+14)), t0(b(i+15))))))
            i = i + 16
        end do
        do while (i <= n)
            c = ieor(shiftr(c, 8), t0(iand(ieor(c, b(i)), 255_int32)))
            i = i + 1
        end do

    contains

        !> Unsigned value (0..255) of buf(k).
        pure integer(int32) function b(k)
            integer, intent(in) :: k  !! 1-based index into buf
            b = iand(int(buf(k), int32), 255_int32)
        end function b

    end function slice16

    !> CRC-32 by the Chorba method, for pieces of more than 72 bytes on
    !> little-endian machines. Each 64-bit word of input, XORed with what
    !> earlier words fold into it (next1..next5), is spread into the
    !> following 40 bytes by the shifts of `NEXT_ROUND`; at the end the
    !> remaining state sits in the last 41..72 bytes, whose plain CRC
    !> (from a zero register) is the answer. The first loop does 320 bytes
    !> per step with the reference's precomputed combinations (chorba1..8),
    !> the second 32. Transcribed mechanically from zlib-ng.
    !>
    !> `buf` is explicit-shape, not a contiguous assumed-shape array: the
    !> loads need unit stride to be fast (4 GB/s without it, 11 with), and
    !> gfortran's -fcheck=all warns of an array temporary at every call to
    !> a `contiguous` dummy from an assumed-shape actual, even one that is
    !> contiguous and is not copied.
    pure function crc32_chorba(crc, buf, n) result(crc_out)
        integer(int64), intent(in) :: crc  !! CRC so far
        integer, intent(in) :: n  !! number of bytes (more than 72)
        integer(int8), intent(in) :: buf(n)  !! next bytes of data
        integer(int64) :: crc_out
        integer(int64) :: next1, next2, next3, next4, next5, in1, in2, in3, in4
        integer(int64) :: chorba1, chorba2, chorba3, chorba4, chorba5, chorba6, chorba7, chorba8
        integer(int64) :: a1, a2, a3, a4, b1, b2, b3, b4, c1, c2, c3, c4, d1, d2, d3, d4
        integer(int64) :: fin(9)
        integer(int8) :: fb(72)
        integer :: i, r
        next1 = iand(int(not(u32_to_i32(crc)), int64), mask32)
        next2 = 0
        next3 = 0
        next4 = 0
        next5 = 0
        i = 0
        do while (i + 256 + 40 + 32 + 32 < n)
            chorba1 = ieor(ld(buf, i), next1)
            chorba2 = ieor(ld(buf, i + 8), next2)
            chorba3 = ieor(ld(buf, i + 16), next3)
            chorba4 = ieor(ld(buf, i + 24), next4)
            chorba5 = ieor(ld(buf, i + 32), next5)
            chorba6 = ld(buf, i + 40)
            chorba7 = ieor(ld(buf, i + 48), chorba1)
            chorba8 = ieor(ld(buf, i + 56), chorba2)
            i = i + 64
            in1 = ieor(ld(buf, i), chorba3)
            in2 = ieor(ieor(ld(buf, i + 8), chorba4), chorba1)
            a1 = ieor(shiftl(in1, 17), shiftl(in1, 55))
            a2 = ieor(ieor(shiftr(in1, 47), shiftr(in1, 9)), shiftl(in1, 19))
            a3 = ieor(shiftr(in1, 45), shiftl(in1, 44))
            a4 = shiftr(in1, 20)
            b1 = ieor(shiftl(in2, 17), shiftl(in2, 55))
            b2 = ieor(ieor(shiftr(in2, 47), shiftr(in2, 9)), shiftl(in2, 19))
            b3 = ieor(shiftr(in2, 45), shiftl(in2, 44))
            b4 = shiftr(in2, 20)
            in3 = ieor(ieor(ieor(ieor(ld(buf, i + 16), a1), chorba5), chorba2), chorba1)
            in4 = ieor(ieor(ieor(ieor(ieor(ld(buf, i + 24), a2), b1), chorba6), chorba3), chorba2)
            c1 = ieor(shiftl(in3, 17), shiftl(in3, 55))
            c2 = ieor(ieor(shiftr(in3, 47), shiftr(in3, 9)), shiftl(in3, 19))
            c3 = ieor(shiftr(in3, 45), shiftl(in3, 44))
            c4 = shiftr(in3, 20)
            d1 = ieor(shiftl(in4, 17), shiftl(in4, 55))
            d2 = ieor(ieor(shiftr(in4, 47), shiftr(in4, 9)), shiftl(in4, 19))
            d3 = ieor(shiftr(in4, 45), shiftl(in4, 44))
            d4 = shiftr(in4, 20)
            next5 = 0
            next1 = ieor(next5, ieor(a3, ieor(b2, c1)))
            next2 = ieor(a4, ieor(b3, ieor(c2, d1)))
            next3 = ieor(b4, ieor(c3, d2))
            next4 = ieor(c4, d3)
            next5 = d4
            i = i + 32
            in1 = ieor(ieor(ieor(ieor(ld(buf, i), next1), chorba7), chorba4), chorba3)
            in2 = ieor(ieor(ieor(ieor(ld(buf, i + 8), next2), chorba8), chorba5), chorba4)
            a1 = ieor(shiftl(in1, 17), shiftl(in1, 55))
            a2 = ieor(ieor(shiftr(in1, 47), shiftr(in1, 9)), shiftl(in1, 19))
            a3 = ieor(shiftr(in1, 45), shiftl(in1, 44))
            a4 = shiftr(in1, 20)
            b1 = ieor(shiftl(in2, 17), shiftl(in2, 55))
            b2 = ieor(ieor(shiftr(in2, 47), shiftr(in2, 9)), shiftl(in2, 19))
            b3 = ieor(shiftr(in2, 45), shiftl(in2, 44))
            b4 = shiftr(in2, 20)
            in3 = ieor(ieor(ieor(ieor(ld(buf, i + 16), next3), a1), chorba6), chorba5)
            in4 = ieor(ieor(ieor(ieor(ieor(ld(buf, i + 24), next4), a2), b1), chorba7), chorba6)
            c1 = ieor(shiftl(in3, 17), shiftl(in3, 55))
            c2 = ieor(ieor(shiftr(in3, 47), shiftr(in3, 9)), shiftl(in3, 19))
            c3 = ieor(shiftr(in3, 45), shiftl(in3, 44))
            c4 = shiftr(in3, 20)
            d1 = ieor(shiftl(in4, 17), shiftl(in4, 55))
            d2 = ieor(ieor(shiftr(in4, 47), shiftr(in4, 9)), shiftl(in4, 19))
            d3 = ieor(shiftr(in4, 45), shiftl(in4, 44))
            d4 = shiftr(in4, 20)
            next1 = ieor(next5, ieor(a3, ieor(b2, c1)))
            next2 = ieor(a4, ieor(b3, ieor(c2, d1)))
            next3 = ieor(b4, ieor(c3, d2))
            next4 = ieor(c4, d3)
            next5 = d4
            i = i + 32
            in1 = ieor(ieor(ieor(ieor(ld(buf, i), next1), chorba8), chorba7), chorba1)
            in2 = ieor(ieor(ieor(ld(buf, i + 8), next2), chorba8), chorba2)
            a1 = ieor(shiftl(in1, 17), shiftl(in1, 55))
            a2 = ieor(ieor(shiftr(in1, 47), shiftr(in1, 9)), shiftl(in1, 19))
            a3 = ieor(shiftr(in1, 45), shiftl(in1, 44))
            a4 = shiftr(in1, 20)
            b1 = ieor(shiftl(in2, 17), shiftl(in2, 55))
            b2 = ieor(ieor(shiftr(in2, 47), shiftr(in2, 9)), shiftl(in2, 19))
            b3 = ieor(shiftr(in2, 45), shiftl(in2, 44))
            b4 = shiftr(in2, 20)
            in3 = ieor(ieor(ieor(ld(buf, i + 16), next3), a1), chorba3)
            in4 = ieor(ieor(ieor(ieor(ld(buf, i + 24), next4), a2), b1), chorba4)
            c1 = ieor(shiftl(in3, 17), shiftl(in3, 55))
            c2 = ieor(ieor(shiftr(in3, 47), shiftr(in3, 9)), shiftl(in3, 19))
            c3 = ieor(shiftr(in3, 45), shiftl(in3, 44))
            c4 = shiftr(in3, 20)
            d1 = ieor(shiftl(in4, 17), shiftl(in4, 55))
            d2 = ieor(ieor(shiftr(in4, 47), shiftr(in4, 9)), shiftl(in4, 19))
            d3 = ieor(shiftr(in4, 45), shiftl(in4, 44))
            d4 = shiftr(in4, 20)
            next1 = ieor(next5, ieor(a3, ieor(b2, c1)))
            next2 = ieor(a4, ieor(b3, ieor(c2, d1)))
            next3 = ieor(b4, ieor(c3, d2))
            next4 = ieor(c4, d3)
            next5 = d4
            i = i + 32
            in1 = ieor(ieor(ieor(ld(buf, i), next1), chorba5), chorba1)
            in2 = ieor(ieor(ieor(ieor(ld(buf, i + 8), next2), chorba6), chorba2), chorba1)
            a1 = ieor(shiftl(in1, 17), shiftl(in1, 55))
            a2 = ieor(ieor(shiftr(in1, 47), shiftr(in1, 9)), shiftl(in1, 19))
            a3 = ieor(shiftr(in1, 45), shiftl(in1, 44))
            a4 = shiftr(in1, 20)
            b1 = ieor(shiftl(in2, 17), shiftl(in2, 55))
            b2 = ieor(ieor(shiftr(in2, 47), shiftr(in2, 9)), shiftl(in2, 19))
            b3 = ieor(shiftr(in2, 45), shiftl(in2, 44))
            b4 = shiftr(in2, 20)
            in3 = ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i + 16), next3), a1), chorba7), chorba3), chorba2), chorba1)
            in4 = ieor(ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i + 24), next4), a2), b1), chorba8), chorba4), chorba3), chorba2)
            c1 = ieor(shiftl(in3, 17), shiftl(in3, 55))
            c2 = ieor(ieor(shiftr(in3, 47), shiftr(in3, 9)), shiftl(in3, 19))
            c3 = ieor(shiftr(in3, 45), shiftl(in3, 44))
            c4 = shiftr(in3, 20)
            d1 = ieor(shiftl(in4, 17), shiftl(in4, 55))
            d2 = ieor(ieor(shiftr(in4, 47), shiftr(in4, 9)), shiftl(in4, 19))
            d3 = ieor(shiftr(in4, 45), shiftl(in4, 44))
            d4 = shiftr(in4, 20)
            next1 = ieor(next5, ieor(a3, ieor(b2, c1)))
            next2 = ieor(a4, ieor(b3, ieor(c2, d1)))
            next3 = ieor(b4, ieor(c3, d2))
            next4 = ieor(c4, d3)
            next5 = d4
            i = i + 32
            in1 = ieor(ieor(ieor(ieor(ieor(ld(buf, i), next1), chorba5), chorba4), chorba3), chorba1)
            in2 = ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i + 8), next2), chorba6), chorba5), chorba4), chorba1), chorba2)
            a1 = ieor(shiftl(in1, 17), shiftl(in1, 55))
            a2 = ieor(ieor(shiftr(in1, 47), shiftr(in1, 9)), shiftl(in1, 19))
            a3 = ieor(shiftr(in1, 45), shiftl(in1, 44))
            a4 = shiftr(in1, 20)
            b1 = ieor(shiftl(in2, 17), shiftl(in2, 55))
            b2 = ieor(ieor(shiftr(in2, 47), shiftr(in2, 9)), shiftl(in2, 19))
            b3 = ieor(shiftr(in2, 45), shiftl(in2, 44))
            b4 = shiftr(in2, 20)
            in3 = ieor(ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i + 16), next3), a1), chorba7), chorba6), chorba5), chorba2), chorba3)
            in4 = ieor(ieor(ieor(ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i + 24), next4), a2), b1), &
                chorba8), chorba7), chorba6), chorba3), chorba4), chorba1)
            c1 = ieor(shiftl(in3, 17), shiftl(in3, 55))
            c2 = ieor(ieor(shiftr(in3, 47), shiftr(in3, 9)), shiftl(in3, 19))
            c3 = ieor(shiftr(in3, 45), shiftl(in3, 44))
            c4 = shiftr(in3, 20)
            d1 = ieor(shiftl(in4, 17), shiftl(in4, 55))
            d2 = ieor(ieor(shiftr(in4, 47), shiftr(in4, 9)), shiftl(in4, 19))
            d3 = ieor(shiftr(in4, 45), shiftl(in4, 44))
            d4 = shiftr(in4, 20)
            next1 = ieor(next5, ieor(a3, ieor(b2, c1)))
            next2 = ieor(a4, ieor(b3, ieor(c2, d1)))
            next3 = ieor(b4, ieor(c3, d2))
            next4 = ieor(c4, d3)
            next5 = d4
            i = i + 32
            in1 = ieor(ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i), next1), chorba8), chorba7), chorba4), chorba5), chorba2), chorba1)
            in2 = ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i + 8), next2), chorba8), chorba5), chorba6), chorba3), chorba2)
            a1 = ieor(shiftl(in1, 17), shiftl(in1, 55))
            a2 = ieor(ieor(shiftr(in1, 47), shiftr(in1, 9)), shiftl(in1, 19))
            a3 = ieor(shiftr(in1, 45), shiftl(in1, 44))
            a4 = shiftr(in1, 20)
            b1 = ieor(shiftl(in2, 17), shiftl(in2, 55))
            b2 = ieor(ieor(shiftr(in2, 47), shiftr(in2, 9)), shiftl(in2, 19))
            b3 = ieor(shiftr(in2, 45), shiftl(in2, 44))
            b4 = shiftr(in2, 20)
            in3 = ieor(ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i + 16), next3), a1), chorba7), chorba6), chorba4), chorba3), chorba1)
            in4 = ieor(ieor(ieor(ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i + 24), next4), a2), b1), &
                chorba8), chorba7), chorba5), chorba4), chorba2), chorba1)
            c1 = ieor(shiftl(in3, 17), shiftl(in3, 55))
            c2 = ieor(ieor(shiftr(in3, 47), shiftr(in3, 9)), shiftl(in3, 19))
            c3 = ieor(shiftr(in3, 45), shiftl(in3, 44))
            c4 = shiftr(in3, 20)
            d1 = ieor(shiftl(in4, 17), shiftl(in4, 55))
            d2 = ieor(ieor(shiftr(in4, 47), shiftr(in4, 9)), shiftl(in4, 19))
            d3 = ieor(shiftr(in4, 45), shiftl(in4, 44))
            d4 = shiftr(in4, 20)
            next1 = ieor(next5, ieor(a3, ieor(b2, c1)))
            next2 = ieor(a4, ieor(b3, ieor(c2, d1)))
            next3 = ieor(b4, ieor(c3, d2))
            next4 = ieor(c4, d3)
            next5 = d4
            i = i + 32
            in1 = ieor(ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i), next1), chorba8), chorba6), chorba5), chorba3), chorba2), chorba1)
            in2 = ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i + 8), next2), chorba7), chorba6), chorba4), chorba3), chorba2)
            a1 = ieor(shiftl(in1, 17), shiftl(in1, 55))
            a2 = ieor(ieor(shiftr(in1, 47), shiftr(in1, 9)), shiftl(in1, 19))
            a3 = ieor(shiftr(in1, 45), shiftl(in1, 44))
            a4 = shiftr(in1, 20)
            b1 = ieor(shiftl(in2, 17), shiftl(in2, 55))
            b2 = ieor(ieor(shiftr(in2, 47), shiftr(in2, 9)), shiftl(in2, 19))
            b3 = ieor(shiftr(in2, 45), shiftl(in2, 44))
            b4 = shiftr(in2, 20)
            in3 = ieor(ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i + 16), next3), a1), chorba8), chorba7), chorba5), chorba4), chorba3)
            in4 = ieor(ieor(ieor(ieor(ieor(ieor(ieor(ld(buf, i + 24), next4), a2), b1), chorba8), chorba6), chorba5), chorba4)
            c1 = ieor(shiftl(in3, 17), shiftl(in3, 55))
            c2 = ieor(ieor(shiftr(in3, 47), shiftr(in3, 9)), shiftl(in3, 19))
            c3 = ieor(shiftr(in3, 45), shiftl(in3, 44))
            c4 = shiftr(in3, 20)
            d1 = ieor(shiftl(in4, 17), shiftl(in4, 55))
            d2 = ieor(ieor(shiftr(in4, 47), shiftr(in4, 9)), shiftl(in4, 19))
            d3 = ieor(shiftr(in4, 45), shiftl(in4, 44))
            d4 = shiftr(in4, 20)
            next1 = ieor(next5, ieor(a3, ieor(b2, c1)))
            next2 = ieor(a4, ieor(b3, ieor(c2, d1)))
            next3 = ieor(b4, ieor(c3, d2))
            next4 = ieor(c4, d3)
            next5 = d4
            i = i + 32
            in1 = ieor(ieor(ieor(ieor(ld(buf, i), next1), chorba7), chorba6), chorba5)
            in2 = ieor(ieor(ieor(ieor(ld(buf, i + 8), next2), chorba8), chorba7), chorba6)
            a1 = ieor(shiftl(in1, 17), shiftl(in1, 55))
            a2 = ieor(ieor(shiftr(in1, 47), shiftr(in1, 9)), shiftl(in1, 19))
            a3 = ieor(shiftr(in1, 45), shiftl(in1, 44))
            a4 = shiftr(in1, 20)
            b1 = ieor(shiftl(in2, 17), shiftl(in2, 55))
            b2 = ieor(ieor(shiftr(in2, 47), shiftr(in2, 9)), shiftl(in2, 19))
            b3 = ieor(shiftr(in2, 45), shiftl(in2, 44))
            b4 = shiftr(in2, 20)
            in3 = ieor(ieor(ieor(ieor(ld(buf, i + 16), next3), a1), chorba8), chorba7)
            in4 = ieor(ieor(ieor(ieor(ld(buf, i + 24), next4), a2), b1), chorba8)
            c1 = ieor(shiftl(in3, 17), shiftl(in3, 55))
            c2 = ieor(ieor(shiftr(in3, 47), shiftr(in3, 9)), shiftl(in3, 19))
            c3 = ieor(shiftr(in3, 45), shiftl(in3, 44))
            c4 = shiftr(in3, 20)
            d1 = ieor(shiftl(in4, 17), shiftl(in4, 55))
            d2 = ieor(ieor(shiftr(in4, 47), shiftr(in4, 9)), shiftl(in4, 19))
            d3 = ieor(shiftr(in4, 45), shiftl(in4, 44))
            d4 = shiftr(in4, 20)
            next1 = ieor(next5, ieor(a3, ieor(b2, c1)))
            next2 = ieor(a4, ieor(b3, ieor(c2, d1)))
            next3 = ieor(b4, ieor(c3, d2))
            next4 = ieor(c4, d3)
            next5 = d4
            i = i + 32
        end do
        do while (i + 40 + 32 < n)
            in1 = ieor(ld(buf, i), next1)
            in2 = ieor(ld(buf, i + 8), next2)
            a1 = ieor(shiftl(in1, 17), shiftl(in1, 55))
            a2 = ieor(ieor(shiftr(in1, 47), shiftr(in1, 9)), shiftl(in1, 19))
            a3 = ieor(shiftr(in1, 45), shiftl(in1, 44))
            a4 = shiftr(in1, 20)
            b1 = ieor(shiftl(in2, 17), shiftl(in2, 55))
            b2 = ieor(ieor(shiftr(in2, 47), shiftr(in2, 9)), shiftl(in2, 19))
            b3 = ieor(shiftr(in2, 45), shiftl(in2, 44))
            b4 = shiftr(in2, 20)
            in3 = ieor(ieor(ld(buf, i + 16), next3), a1)
            in4 = ieor(ieor(ieor(ld(buf, i + 24), next4), a2), b1)
            c1 = ieor(shiftl(in3, 17), shiftl(in3, 55))
            c2 = ieor(ieor(shiftr(in3, 47), shiftr(in3, 9)), shiftl(in3, 19))
            c3 = ieor(shiftr(in3, 45), shiftl(in3, 44))
            c4 = shiftr(in3, 20)
            d1 = ieor(shiftl(in4, 17), shiftl(in4, 55))
            d2 = ieor(ieor(shiftr(in4, 47), shiftr(in4, 9)), shiftl(in4, 19))
            d3 = ieor(shiftr(in4, 45), shiftl(in4, 44))
            d4 = shiftr(in4, 20)
            next1 = ieor(next5, ieor(a3, ieor(b2, c1)))
            next2 = ieor(a4, ieor(b3, ieor(c2, d1)))
            next3 = ieor(b4, ieor(c3, d2))
            next4 = ieor(c4, d3)
            next5 = d4
            i = i + 32
        end do
        ! The last 41..72 bytes, with the folded state XORed into their first 40.
        r = n - i
        fb = 0_int8
        fb(1:r) = buf(i + 1:n)
        fin = transfer(fb, fin)
        fin(1) = ieor(fin(1), next1)
        fin(2) = ieor(fin(2), next2)
        fin(3) = ieor(fin(3), next3)
        fin(4) = ieor(fin(4), next4)
        fin(5) = ieor(fin(5), next5)
        fb = transfer(fin, fb)
        crc_out = iand(int(not(slice16(0_int32, fb(1:r))), int64), mask32)
    end function crc32_chorba

    !> The 8 bytes at buf(i+1:i+8) as a little-endian integer. (Through a
    !> fixed-size array: `transfer` of the slice itself can compile to a
    !> memcpy call.)
    pure integer(int64) function ld(buf, i)
        integer(int8), intent(in), contiguous :: buf(:)  !! the bytes
        integer, intent(in) :: i  !! 0-based offset
        integer(int8) :: b8(8)
        b8 = buf(i + 1:i + 8)
        ld = transfer(b8, 0_int64)
    end function ld

    !> CRC-32 of a character string (one byte per character).
    pure function crc32_string(s, crc) result(crc_out)
        character(len=*), intent(in) :: s  !! data
        integer(int64), intent(in), optional :: crc  !! CRC so far, to continue one (default: start a new CRC)
        integer(int64) :: crc_out
        integer, parameter :: chunk = 4096
        integer(int8) :: buf(chunk)
        integer :: i, k, n, v
        crc_out = 0
        if (present(crc)) crc_out = crc
        do i = 1, len(s), chunk
            n = min(chunk, len(s) - i + 1)
            do k = 1, n
                v = iachar(s(i+k-1:i+k-1))
                buf(k) = int(merge(v - 256, v, v > 127), int8)
            end do
            crc_out = crc32_update(crc_out, buf(1:n))
        end do
    end function crc32_string

    !> The int32 with the same low 32 bits as `u`.
    pure integer(int32) function u32_to_i32(u)
        integer(int64), intent(in) :: u  !! value whose low 32 bits are used
        integer(int64) :: w
        w = iand(u, int(z'FFFFFFFF', int64))
        if (w > huge(0_int32)) w = w - 2_int64**32
        u32_to_i32 = int(w, int32)
    end function u32_to_i32

end module zip_crc32
