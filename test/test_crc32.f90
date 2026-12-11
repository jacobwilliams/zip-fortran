!> CRC-32: known values, and slicing-by-16 against a bit-at-a-time reference.
module test_crc32
    use testdrive, only: new_unittest, unittest_type, error_type, check
    use zip_kinds, only: int8, int32, int64
    use zip_bytes, only: to_int8
    use zip_crc32, only: crc32_update, crc32_string
    implicit none
    private

    public :: collect_crc32_tests

contains

    !> Collect the CRC-32 tests.
    subroutine collect_crc32_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)  !! the tests in this suite
        testsuite = [ &
            new_unittest('known-values', test_known_values), &
            new_unittest('empty', test_empty), &
            new_unittest('matches-reference', test_matches_reference), &
            new_unittest('incremental', test_incremental) ]
    end subroutine collect_crc32_tests

    !> Bitwise CRC-32: slow, obviously correct.
    pure function reference_crc(buf) result(crc)
        integer(int8), intent(in) :: buf(:)  !! data
        integer(int64) :: crc
        integer(int64), parameter :: poly = int(z'EDB88320', int64), mask = int(z'FFFFFFFF', int64)
        integer :: i, k
        crc = mask
        do i = 1, size(buf)
            crc = ieor(crc, iand(int(buf(i), int64), 255_int64))
            do k = 1, 8
                if (btest(crc, 0)) then
                    crc = ieor(shiftr(crc, 1), poly)
                else
                    crc = shiftr(crc, 1)
                end if
            end do
        end do
        crc = ieor(crc, mask)
    end function reference_crc

    !> Deterministic pseudo-random bytes.
    pure function pseudo_random(n, seed) result(b)
        integer, intent(in) :: n  !! number of bytes
        integer, intent(in) :: seed  !! seed; equal seeds give equal sequences
        integer(int8) :: b(n)
        integer(int64) :: x
        integer :: i
        x = seed
        do i = 1, n
            x = iand(x * 6364136223846793005_int64 + 1442695040888963407_int64, huge(0_int64))
            b(i) = to_int8(int(shiftr(x, 40), int32))
        end do
    end function pseudo_random

    !> Published CRC-32 check values.
    subroutine test_known_values(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        call check(error, crc32_string('123456789'), int(z'CBF43926', int64), 'check value')
        if (allocated(error)) return
        call check(error, crc32_string('The quick brown fox jumps over the lazy dog'), int(z'414FA339', int64), 'fox')
        if (allocated(error)) return
        call check(error, crc32_string('Hello, World!'//achar(10)), int(z'B4E89E84', int64), 'hello fixture')
    end subroutine test_known_values

    !> CRC of no data, and updating with no data.
    subroutine test_empty(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8) :: none(0)
        call check(error, crc32_update(0_int64, none), 0_int64, 'CRC of nothing is 0')
        if (allocated(error)) return
        call check(error, crc32_update(123456_int64, none), 123456_int64, 'empty update leaves CRC unchanged')
    end subroutine test_empty

    !> Every length 0..64 (all tail lengths of the 16-byte loop), plus a long buffer.
    subroutine test_matches_reference(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: buf(:)
        integer :: n
        do n = 0, 64
            buf = pseudo_random(n, n + 1)
            call check(error, crc32_update(0_int64, buf), reference_crc(buf), 'length mismatch')
            if (allocated(error)) return
        end do
        buf = pseudo_random(100003, 7)
        call check(error, crc32_update(0_int64, buf), reference_crc(buf), 'long buffer')
    end subroutine test_matches_reference

    !> Splitting the input anywhere must not change the result.
    subroutine test_incremental(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: buf(:)
        integer(int64) :: whole, part
        integer :: k
        buf = pseudo_random(77, 3)
        whole = crc32_update(0_int64, buf)
        do k = 0, size(buf)
            part = crc32_update(crc32_update(0_int64, buf(1:k)), buf(k+1:))
            call check(error, part, whole, 'split CRC differs')
            if (allocated(error)) return
        end do
        call check(error, crc32_string('6789', crc32_string('12345')), int(z'CBF43926', int64), 'string continuation')
    end subroutine test_incremental

end module test_crc32
