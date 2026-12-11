!> Little-endian helpers and DOS date/time conversion.
module test_bytes
    use testdrive, only: new_unittest, unittest_type, error_type, check
    use zip_kinds, only: int8, int32, int64
    use zip_bytes
    use zip_format, only: zip_datetime, dos_to_datetime, datetime_to_dos
    implicit none
    private

    public :: collect_bytes_tests

contains

    subroutine collect_bytes_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)
        testsuite = [ &
            new_unittest('byte-conversions', test_byte_conversions), &
            new_unittest('little-endian', test_little_endian), &
            new_unittest('round-trip', test_round_trip), &
            new_unittest('u64-overflow', test_u64_overflow), &
            new_unittest('strings', test_strings), &
            new_unittest('dos-datetime', test_dos_datetime) ]
    end subroutine collect_bytes_tests

    subroutine test_byte_conversions(error)
        type(error_type), allocatable, intent(out) :: error
        call check(error, u8_of(-1_int8), 255_int32, 'u8_of(-1)'); if (allocated(error)) return
        call check(error, u8_of(-127_int8 - 1_int8), 128_int32, 'u8_of(-128)'); if (allocated(error)) return
        call check(error, int(to_int8(200_int32)), -56, 'to_int8(200)'); if (allocated(error)) return
        call check(error, int(to_int8(127_int32)), 127, 'to_int8(127)'); if (allocated(error)) return
        call check(error, int(to_int8(256_int32)), 0, 'to_int8 wraps')
    end subroutine test_byte_conversions

    subroutine test_little_endian(error)
        type(error_type), allocatable, intent(out) :: error
        integer(int8) :: b(8)
        b = to_int8([int(z'50',int32), int(z'4B',int32), 3_int32, 4_int32, &
                     int(z'FF',int32), int(z'FF',int32), int(z'FF',int32), int(z'7F',int32)])
        call check(error, get_u16(b, 1), int(z'4B50', int32), 'u16'); if (allocated(error)) return
        call check(error, get_u32(b, 1), int(z'04034B50', int64), 'u32 signature'); if (allocated(error)) return
        call check(error, get_u32(b, 5), int(z'7FFFFFFF', int64), 'u32 high'); if (allocated(error)) return
        call check(error, get_u64(b, 1), int(z'7FFFFFFF04034B50', int64), 'u64')
    end subroutine test_little_endian

    subroutine test_round_trip(error)
        type(error_type), allocatable, intent(out) :: error
        integer(int8) :: b(8)
        b = 0
        call put_u16(b, 1, 65535_int32)
        call check(error, get_u16(b, 1), 65535_int32, 'u16 max'); if (allocated(error)) return
        call put_u32(b, 1, 4294967295_int64)
        call check(error, get_u32(b, 1), 4294967295_int64, 'u32 max'); if (allocated(error)) return
        call put_u32(b, 3, 2147483648_int64)
        call check(error, get_u32(b, 3), 2147483648_int64, 'u32 2^31'); if (allocated(error)) return
        call put_u64(b, 1, huge(0_int64))
        call check(error, get_u64(b, 1), huge(0_int64), 'u64 max')
    end subroutine test_round_trip

    subroutine test_u64_overflow(error)
        type(error_type), allocatable, intent(out) :: error
        integer(int8) :: b(8)
        b = -1_int8
        call check(error, get_u64(b, 1), -1_int64, 'u64 >= 2^63 is reported as -1')
    end subroutine test_u64_overflow

    subroutine test_strings(error)
        type(error_type), allocatable, intent(out) :: error
        character(len=256) :: all_chars
        integer :: i
        do i = 0, 255
            all_chars(i+1:i+1) = achar(i)
        end do
        call check(error, bytes_to_string(string_to_bytes(all_chars)) == all_chars, 'all 256 byte values round-trip')
        if (allocated(error)) return
        call check(error, size(string_to_bytes('')), 0, 'empty string')
    end subroutine test_strings

    subroutine test_dos_datetime(error)
        type(error_type), allocatable, intent(out) :: error
        type(zip_datetime) :: dt, back
        integer :: t, d
        dt = zip_datetime(2024, 1, 2, 3, 4, 6)
        call datetime_to_dos(dt, t, d)
        back = dos_to_datetime(t, d)
        call check(error, back%year == 2024 .and. back%month == 1 .and. back%day == 2 .and. &
                          back%hour == 3 .and. back%minute == 4 .and. back%second == 6, 'round trip')
        if (allocated(error)) return
        ! Odd seconds round down; years are clamped to the DOS range.
        call datetime_to_dos(zip_datetime(1970, 12, 31, 23, 59, 59), t, d)
        back = dos_to_datetime(t, d)
        call check(error, back%year == 1980 .and. back%second == 58, 'clamping and 2-second resolution')
    end subroutine test_dos_datetime

end module test_bytes
