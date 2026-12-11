!> CRC-32 (ISO-HDLC / ZIP / zlib: reflected polynomial 0xEDB88320).
!>
!> Uses slicing-by-16: sixteen 256-entry tables let the main loop consume
!> 16 bytes per iteration. All tables are compile-time constants (no lazy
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

        integer(int32) :: c, one
        integer :: i, n

        c = not(u32_to_i32(crc))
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
        crc_out = iand(int(not(c), int64), int(z'FFFFFFFF', int64))

    contains

        !> Unsigned value (0..255) of buf(k).
        pure integer(int32) function b(k)
            integer, intent(in) :: k  !! 1-based index into buf
            b = iand(int(buf(k), int32), 255_int32)
        end function b

    end function crc32_update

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
