!> Robustness: damaged archives must produce errors, never crashes.
!>
!> Valid fixtures are truncated at every length and have every byte replaced
!> several ways; each variant is opened, listed, extracted and tested. Run
!> under `pixi run test` (-fcheck=all), any out-of-bounds access, bad
!> allocation or invalid conversion aborts the test run.
module test_fuzz
    use testdrive, only: new_unittest, unittest_type, error_type, check
    use zip_kinds, only: int8, int64
    use zip_fortran
    use zip_os, only: zip_make_dir
    use fixture_data, only: fixture, scratch
    implicit none
    private

    public :: collect_fuzz_tests

    character(len=*), parameter :: bases(5) = [character(len=18) :: 'comments.zip', 'descriptor.zip', &
                                                                     'small_deflated.zip', 'small_zstd.zip', 'zip64.zip']

contains

    !> Collect the robustness (fuzz) tests.
    subroutine collect_fuzz_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)  !! the tests in this suite
        testsuite = [ &
            new_unittest('truncation', test_truncation), &
            new_unittest('byte-corruption', test_corruption) ]
    end subroutine collect_fuzz_tests

    !> Whole contents of a file, as bytes.
    function read_file_bytes(path) result(b)
        character(len=*), intent(in) :: path  !! file to read
        integer(int8), allocatable :: b(:)
        integer :: iunit, n
        open(newunit=iunit, file=path, status='old', access='stream', form='unformatted', action='read')
        inquire(unit=iunit, size=n)
        allocate(b(n))
        if (n > 0) read(iunit) b
        close(iunit)
    end function read_file_bytes

    !> Create (or replace) a file containing `b`.
    subroutine write_file_bytes(path, b)
        character(len=*), intent(in) :: path  !! file to write
        integer(int8), intent(in) :: b(:)  !! contents
        integer :: iunit
        open(newunit=iunit, file=path, status='replace', access='stream', form='unformatted', action='write')
        write(iunit) b
        close(iunit)
    end subroutine write_file_bytes

    !> Do everything a reader can do with an archive. Errors are expected and
    !> ignored; only a crash would fail. Returns the number of entries whose
    !> data was extracted successfully (used to check the harness works).
    integer function exercise(path) result(n_ok)
        character(len=*), intent(in) :: path  !! archive to exercise
        type(zip_archive) :: z
        type(zip_entry) :: e
        integer(int8), allocatable :: b(:)
        character(len=:), allocatable :: s, msg
        integer :: i, ist

        n_ok = 0
        call z%open(path, stat=ist, errmsg=msg)
        if (ist /= ZIP_OK) return
        do i = 1, z%count()
            call z%get_entry(i, e, stat=ist)
            if (ist /= ZIP_OK) cycle
            if (z%find(e%name) == 0) n_ok = -huge(0)    ! every listed name must be findable
            call z%extract(i, to_bytes=b, stat=ist)
            if (ist == ZIP_OK) then
                if (size(b, kind=int64) /= e%size) n_ok = -huge(0)   ! success means the right size
                n_ok = n_ok + 1
            end if
            call z%extract(e%name, to_string=s, stat=ist, errmsg=msg)
        end do
        call z%test(stat=ist, errmsg=msg)
        call z%close()
    end function exercise

    !> Archives cut off at every possible length.
    subroutine test_truncation(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), allocatable :: orig(:)
        integer :: k, n, ist, n_ok
        character(len=:), allocatable :: path

        call zip_make_dir('build/tmp', ist)
        path = scratch('fuzz.zip')
        do k = 1, size(bases)
            orig = read_file_bytes(fixture(trim(bases(k))))
            ! The untouched file must work, or the harness proves nothing.
            call write_file_bytes(path, orig)
            call check(error, exercise(path) > 0, trim(bases(k))//': baseline extracts nothing')
            if (allocated(error)) return
            do n = 0, size(orig) - 1
                call write_file_bytes(path, orig(1:n))
                n_ok = exercise(path)
                call check(error, n_ok >= 0, trim(bases(k))//': inconsistent result after truncation')
                if (allocated(error)) return
            end do
        end do
    end subroutine test_truncation

    !> Archives with each byte replaced by 0x00, 0xFF, 0x7F and 0x80.
    subroutine test_corruption(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int8), parameter :: values(4) = [0_int8, -1_int8, 127_int8, -127_int8 - 1_int8]
        integer(int8), allocatable :: orig(:), mutated(:)
        integer :: k, p, v, ist
        character(len=:), allocatable :: path

        call zip_make_dir('build/tmp', ist)
        path = scratch('fuzz.zip')
        do k = 1, size(bases)
            orig = read_file_bytes(fixture(trim(bases(k))))
            do p = 1, size(orig)
                do v = 1, size(values)
                    if (orig(p) == values(v)) cycle
                    mutated = orig
                    mutated(p) = values(v)
                    call write_file_bytes(path, mutated)
                    call check(error, exercise(path) >= 0, trim(bases(k))//': inconsistent result after corruption')
                    if (allocated(error)) return
                end do
            end do
        end do
    end subroutine test_corruption

end module test_fuzz
