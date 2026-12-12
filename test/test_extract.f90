!> Deflate variety, name encodings, extraction to directories, and limits.
module test_extract
    use testdrive, only: new_unittest, unittest_type, error_type, check, test_failed
    use zip_kinds, only: int8, int64
    use zip_fortran
    use zip_os, only: zip_make_dirs, zip_file_exists, zip_delete_file
    use fixture_data
    implicit none
    private

    public :: collect_extract_tests

contains

    !> Collect the extraction tests.
    subroutine collect_extract_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)  !! the tests in this suite
        testsuite = [ &
            new_unittest('deflate-levels', test_levels), &
            new_unittest('zstd-entries', test_zstd), &
            new_unittest('cp437-name', test_cp437), &
            new_unittest('extract-all', test_extract_all), &
            new_unittest('extract-to-dir', test_extract_to_dir), &
            new_unittest('zip-slip-each', test_zip_slip_each), &
            new_unittest('zip-slip-all', test_zip_slip_all), &
            new_unittest('entry-size-limit', test_entry_limit), &
            new_unittest('total-size-limit', test_total_limit) ]
    end subroutine collect_extract_tests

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

    !> True if two byte arrays have the same size and contents.
    logical function same_bytes(a, b)
        integer(int8), intent(in) :: a(:)  !! first array
        integer(int8), intent(in) :: b(:)  !! second array
        same_bytes = size(a) == size(b)
        if (same_bytes) same_bytes = all(a == b)
    end function same_bytes

    !> Every entry of levels.zip extracts with the right size and CRC
    !> (stored, fixed and dynamic blocks; runs; output beyond the window).
    subroutine test_levels(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        integer(int8), allocatable :: b(:)
        character(len=:), allocatable :: s, msg
        integer :: i, ist
        call z%open(fixture('levels.zip'), stat=ist, errmsg=msg)
        if (ist /= ZIP_OK) then
            call test_failed(error, msg); return
        end if
        do i = 1, z%count()
            call z%get_entry(i, e)
            call z%extract(i, to_bytes=b, stat=ist, errmsg=msg)
            if (ist /= ZIP_OK) then
                call test_failed(error, e%name//': '//msg); return
            end if
            call check(error, size(b, kind=int64), e%size, e%name//': size'); if (allocated(error)) return
            call check(error, crc32_update(0_int64, b), e%crc, e%name//': CRC'); if (allocated(error)) return
        end do
        call z%extract('short.txt', to_string=s, stat=ist)
        call check(error, s, 'hello hello hello'//achar(10), 'short.txt'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test')
        call z%close()
    end subroutine test_levels

    !> Every Zstandard entry of zstd.zip (written by Python's zipfile, frames
    !> without content size) extracts with the right size and CRC.
    subroutine test_zstd(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        integer(int8), allocatable :: b(:)
        character(len=:), allocatable :: s, msg
        integer :: i, ist
        call z%open(fixture('zstd.zip'), stat=ist, errmsg=msg)
        if (ist /= ZIP_OK) then
            call test_failed(error, msg); return
        end if
        do i = 1, z%count()
            call z%get_entry(i, e)
            call check(error, e%method, zip_method_zstd, e%name//': method'); if (allocated(error)) return
            call z%extract(i, to_bytes=b, stat=ist, errmsg=msg)
            if (ist /= ZIP_OK) then
                call test_failed(error, e%name//': '//msg); return
            end if
            call check(error, size(b, kind=int64), e%size, e%name//': size'); if (allocated(error)) return
            call check(error, crc32_update(0_int64, b), e%crc, e%name//': CRC'); if (allocated(error)) return
        end do
        call z%extract('short.txt', to_string=s, stat=ist)
        call check(error, s, 'hello hello hello'//achar(10), 'short.txt'); if (allocated(error)) return
        call z%extract('big.bin', to_bytes=b, stat=ist)
        call check(error, all(b == big_data()), 'big.bin'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test')
        call z%close()
    end subroutine test_zstd

    !> A name without the UTF-8 flag is converted from CP437; the fixture's
    !> content is the expected UTF-8 name (made by Python's cp437 codec).
    subroutine test_cp437(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        character(len=:), allocatable :: expected
        integer :: ist
        call z%open(fixture('cp437.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return
        call z%get_entry(1, e)
        call check(error, .not. e%is_utf8, 'not flagged UTF-8'); if (allocated(error)) return
        call z%extract(1, to_string=expected, stat=ist)
        call check(error, ist, ZIP_OK, 'extract'); if (allocated(error)) return
        call check(error, len(e%name) == len(expected) .and. e%name == expected, 'converted name')
        if (allocated(error)) return
        call check(error, z%has_entry(expected), 'lookup by UTF-8 name')
        call z%close()
    end subroutine test_cp437

    !> extract_all recreates the directory tree with the right contents.
    subroutine test_extract_all(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: dir, msg
        integer :: ist
        dir = scratch('all_deflated')
        call z%open(fixture('deflated.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return
        call z%extract_all(dir, stat=ist, errmsg=msg)
        call z%close()
        if (ist /= ZIP_OK) then
            call test_failed(error, 'extract_all: '//msg); return
        end if
        call check(error, same_bytes(read_file_bytes(dir//'/dir/sub/big.bin'), big_data()), 'big.bin')
        if (allocated(error)) return
        call check(error, same_bytes(read_file_bytes(dir//'/dir/binary.bin'), binary_data()), 'binary.bin')
        if (allocated(error)) return
        call check(error, size(read_file_bytes(dir//'/empty.txt')), 0, 'empty.txt'); if (allocated(error)) return
        ! Extracting again over existing files works.
        call z%open(fixture('stored.zip'), stat=ist)
        call z%extract_all(dir, stat=ist)
        call z%close()
        call check(error, ist, ZIP_OK, 'second extract_all')
    end subroutine test_extract_all

    !> to_dir keeps the entry's path; a backslash counts as a separator.
    subroutine test_extract_to_dir(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: dir
        integer :: ist
        dir = scratch('to_dir')
        call z%open(fixture('zipslip.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return
        call z%extract('ok.txt', to_dir=dir, stat=ist)
        call check(error, ist, ZIP_OK, 'ok.txt'); if (allocated(error)) return
        call z%extract('dir\win.txt', to_dir=dir, stat=ist)
        call check(error, ist, ZIP_OK, 'dir\win.txt'); if (allocated(error)) return
        call z%close()
        call check(error, zip_file_exists(dir//'/ok.txt'), 'ok.txt written'); if (allocated(error)) return
        call check(error, zip_file_exists(dir//'/dir/win.txt'), 'dir/win.txt written')
    end subroutine test_extract_to_dir

    !> Each unsafe name is refused, and nothing is written outside the directory.
    subroutine test_zip_slip_each(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=*), parameter :: unsafe(*) = [character(len=24) :: &
            '../evil.txt', 'a/../../evil.txt', '/abs/evil.txt', 'C:/evil.txt', 'C:evil.txt', &
            '..\evil.txt', 'sub\..\..\evil.txt', 'stream.txt:hidden']
        type(zip_archive) :: z
        character(len=:), allocatable :: dir
        integer :: i, ist
        dir = scratch('slip/inner')
        call zip_make_dirs(dir, ist)
        call z%open(fixture('zipslip.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return
        do i = 1, size(unsafe)
            call z%extract(trim(unsafe(i)), to_dir=dir, stat=ist)
            call check(error, ist, ZIP_ERR_UNSAFE_PATH, trim(unsafe(i)))
            if (allocated(error)) return
        end do
        call z%extract('ctrl'//achar(1)//'.txt', to_dir=dir, stat=ist)
        call check(error, ist, ZIP_ERR_UNSAFE_PATH, 'control character'); if (allocated(error)) return
        call z%close()
        call check(error, .not. zip_file_exists(scratch('slip/evil.txt')), 'escaped the directory')
    end subroutine test_zip_slip_each

    !> extract_all refuses an archive containing an unsafe name before writing anything.
    subroutine test_zip_slip_all(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: dir
        integer :: ist
        dir = scratch('slip_all')
        call zip_delete_file(dir//'/ok.txt', ist)
        call z%open(fixture('zipslip.zip'), stat=ist)
        call z%extract_all(dir, stat=ist)
        call z%close()
        call check(error, ist, ZIP_ERR_UNSAFE_PATH, 'extract_all'); if (allocated(error)) return
        call check(error, .not. zip_file_exists(dir//'/ok.txt'), 'safe entry written despite unsafe ones')
    end subroutine test_zip_slip_all

    !> Entries above max_entry_size are refused before decompression.
    subroutine test_entry_limit(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: s
        integer :: ist
        call z%set_limits(max_entry_size=1000_int64)
        call z%open(fixture('levels.zip'), stat=ist)
        call z%extract('short.txt', to_string=s, stat=ist)
        call check(error, ist, ZIP_OK, 'small entry'); if (allocated(error)) return
        call z%extract('repeat.bin', to_string=s, stat=ist)
        call check(error, ist, ZIP_ERR_LIMIT, 'large entry'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_ERR_LIMIT, 'test respects the limit')
        call z%close()
    end subroutine test_entry_limit

    !> extract_all refuses archives whose total size is above max_total_size.
    subroutine test_total_limit(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer :: ist
        call z%set_limits(max_total_size=100000_int64)
        call z%open(fixture('stored.zip'), stat=ist)
        call z%extract_all(scratch('limited'), stat=ist)
        call z%close()
        call check(error, ist, ZIP_ERR_LIMIT, 'total limit'); if (allocated(error)) return
        call check(error, .not. zip_file_exists(scratch('limited/hello.txt')), 'wrote files despite the limit')
    end subroutine test_total_limit

end module test_extract
