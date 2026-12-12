!> Creating archives: round trips through the reader, store fallback,
!> name rules, error cases and `close(discard=.true.)`.
module test_write
    use testdrive, only: new_unittest, unittest_type, error_type, check, test_failed
    use zip_kinds, only: int8, int32, int64
    use zip_bytes, only: to_int8
    use zip_fortran
    use zip_os, only: zip_make_dirs, zip_file_exists, zip_delete_file
    use fixture_data
    implicit none
    private

    public :: collect_write_tests

contains

    !> Collect the writing tests.
    subroutine collect_write_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)  !! the tests in this suite
        testsuite = [ &
            new_unittest('round-trip', test_round_trip), &
            new_unittest('all-levels', test_all_levels), &
            new_unittest('store-fallback', test_store_fallback), &
            new_unittest('zstd-levels', test_zstd_levels), &
            new_unittest('zstd-store-fallback', test_zstd_store_fallback), &
            new_unittest('method-errors', test_method_errors), &
            new_unittest('no-trailing-bytes', test_no_trailing_bytes), &
            new_unittest('empty-archive', test_empty_archive), &
            new_unittest('many-entries', test_many_entries), &
            new_unittest('add-file', test_add_file), &
            new_unittest('names', test_names), &
            new_unittest('errors', test_errors), &
            new_unittest('discard', test_discard), &
            new_unittest('replace-existing', test_replace_existing), &
            new_unittest('force-zip64', test_force_zip64), &
            new_unittest('zip64-entry-count', test_zip64_count), &
            new_unittest('zip64-large (set ZIP_LARGE_TESTS=1)', test_zip64_large) ]
    end subroutine collect_write_tests

    !> Make sure the scratch directory exists.
    subroutine setup()
        integer :: ios
        call zip_make_dirs(scratch(''), ios)
    end subroutine setup

    !> Bytes that deflate cannot shrink (a 32-bit LCG's high byte).
    function noise(n) result(b)
        integer, intent(in) :: n  !! number of bytes
        integer(int8), allocatable :: b(:)
        integer(int64) :: x
        integer :: i
        allocate(b(n))
        x = 12345
        do i = 1, n
            x = iand(x * 1103515245_int64 + 12345_int64, int(z'7FFFFFFF', int64))
            b(i) = to_int8(int(shiftr(x, 23), int32))
        end do
    end function noise

    !> Write a small text file.
    subroutine write_text_file(path, text)
        character(len=*), intent(in) :: path  !! file to create
        character(len=*), intent(in) :: text  !! its contents
        integer :: u
        open(newunit=u, file=path, status='replace', access='stream', form='unformatted', action='write')
        write(u) text
        close(u)
    end subroutine write_text_file

    !> Several kinds of entries, read back with the reader.
    subroutine test_round_trip(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        type(zip_datetime) :: t
        character(len=:), allocatable :: s, path
        integer(int8), allocatable :: b(:)
        integer :: ist

        call setup()
        path = scratch('w_round.zip')
        call zip_delete_file(path, ist)
        t = zip_datetime(year=2024, month=2, day=29, hour=13, minute=45, second=58)
        call z%open(path, mode='w', stat=ist)
        call check(error, ist, ZIP_OK, 'open w'); if (allocated(error)) return
        call check(error, .not. zip_file_exists(path), 'nothing at the target yet'); if (allocated(error)) return
        call z%add_string('hello.txt', hello_text(), mtime=t, stat=ist)
        call check(error, ist, ZIP_OK, 'add hello'); if (allocated(error)) return
        call z%add_dir('sub', stat=ist)
        call check(error, ist, ZIP_OK, 'add dir'); if (allocated(error)) return
        call z%add_bytes('sub/big.bin', big_data(), level=9, stat=ist)
        call check(error, ist, ZIP_OK, 'add big'); if (allocated(error)) return
        call z%add_bytes('binary.bin', binary_data(), level=1, stat=ist)
        call check(error, ist, ZIP_OK, 'add binary'); if (allocated(error)) return
        call z%add_string('empty.txt', '', stat=ist)
        call check(error, ist, ZIP_OK, 'add empty'); if (allocated(error)) return
        call z%add_string(utf8_name(), utf8_text(), stat=ist)
        call check(error, ist, ZIP_OK, 'add utf8'); if (allocated(error)) return
        call z%set_comment('made by zip-fortran', stat=ist)
        call check(error, ist, ZIP_OK, 'set comment'); if (allocated(error)) return
        call check(error, z%count(), 6, 'count while writing'); if (allocated(error)) return
        call check(error, z%find('sub/big.bin'), 3, 'find while writing'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, .not. zip_file_exists(path//'.zip-fortran-tmp'), 'temp gone'); if (allocated(error)) return

        call z%open(path, stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        call check(error, z%count(), 6, 'count'); if (allocated(error)) return
        call check(error, z%get_comment(), 'made by zip-fortran', 'comment'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test()'); if (allocated(error)) return

        call z%get_entry(1, e)
        call check(error, e%name, 'hello.txt', 'name 1'); if (allocated(error)) return
        call check(error, e%method, zip_method_stored, 'tiny text is stored'); if (allocated(error)) return
        call check(error, e%mtime%year == 2024 .and. e%mtime%month == 2 .and. e%mtime%day == 29 .and. &
                   e%mtime%hour == 13 .and. e%mtime%minute == 45 .and. e%mtime%second == 58, 'mtime')
        if (allocated(error)) return
        call z%extract('hello.txt', to_string=s, stat=ist)
        call check(error, ist, ZIP_OK, 'extract hello'); if (allocated(error)) return
        call check(error, s, hello_text(), 'hello contents'); if (allocated(error)) return

        call z%get_entry(2, e)
        call check(error, e%name, 'sub/', 'dir name'); if (allocated(error)) return
        call check(error, e%is_dir, 'is_dir'); if (allocated(error)) return

        call z%get_entry(3, e)
        call check(error, e%method, zip_method_deflated, 'big is deflated'); if (allocated(error)) return
        call check(error, e%compressed_size < e%size / 10, 'big compresses well'); if (allocated(error)) return
        call z%extract('sub/big.bin', to_bytes=b, stat=ist)
        call check(error, ist, ZIP_OK, 'extract big'); if (allocated(error)) return
        call check(error, all(b == big_data()), 'big contents'); if (allocated(error)) return

        call z%extract('binary.bin', to_bytes=b, stat=ist)
        call check(error, ist, ZIP_OK, 'extract binary'); if (allocated(error)) return
        call check(error, all(b == binary_data()), 'binary contents'); if (allocated(error)) return

        call z%get_entry(5, e)
        call check(error, e%size == 0 .and. e%compressed_size == 0, 'empty sizes'); if (allocated(error)) return
        call check(error, e%method, zip_method_stored, 'empty is stored'); if (allocated(error)) return

        call z%get_entry(6, e)
        call check(error, e%name, utf8_name(), 'utf8 name'); if (allocated(error)) return
        call check(error, e%is_utf8, 'utf8 flag set'); if (allocated(error)) return
        call z%extract(6, to_string=s)
        call check(error, s, utf8_text(), 'utf8 contents'); if (allocated(error)) return
        call z%close()
    end subroutine test_round_trip

    !> Every level produces data the reader accepts; higher levels are no larger
    !> than level 1 on repetitive text.
    subroutine test_all_levels(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        character(len=:), allocatable :: text, s
        character(len=2) :: name
        integer(int64) :: size1, size9
        integer :: lev, ist, i

        call setup()
        text = ''
        do i = 1, 2000
            text = text//'line '//achar(48 + mod(i, 10))//' of a fairly repetitive text file'//achar(10)
        end do
        call z%open(scratch('w_levels.zip'), mode='w')
        do lev = 0, 9
            write(name, '(a,i1)') 'L', lev
            call z%add_string(name, text, level=lev, stat=ist)
            call check(error, ist, ZIP_OK, 'add level'); if (allocated(error)) return
        end do
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return

        call z%open(scratch('w_levels.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        do lev = 0, 9
            call z%get_entry(lev + 1, e)
            if (lev == 0) then
                call check(error, e%method, zip_method_stored, 'level 0 stores'); if (allocated(error)) return
            else
                call check(error, e%method, zip_method_deflated, 'levels 1-9 deflate'); if (allocated(error)) return
            end if
            if (lev == 1) size1 = e%compressed_size
            if (lev == 9) size9 = e%compressed_size
            call z%extract(lev + 1, to_string=s, stat=ist)
            call check(error, ist, ZIP_OK, 'extract'); if (allocated(error)) return
            call check(error, s == text .and. len(s) == len(text), 'contents'); if (allocated(error)) return
        end do
        call check(error, size9 <= size1, 'level 9 no larger than level 1'); if (allocated(error)) return
        call z%close()
    end subroutine test_all_levels

    !> Incompressible data is stored rather than inflated in size.
    subroutine test_store_fallback(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        integer(int8), allocatable :: b(:)
        integer :: ist

        call setup()
        call z%open(scratch('w_noise.zip'), mode='w')
        call z%add_bytes('noise.bin', noise(200000), level=9, stat=ist)
        call check(error, ist, ZIP_OK, 'add noise'); if (allocated(error)) return
        call z%add_string('after.txt', hello_text(), stat=ist)
        call check(error, ist, ZIP_OK, 'add after'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return

        call z%open(scratch('w_noise.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        call z%get_entry(1, e)
        call check(error, e%method, zip_method_stored, 'noise stored'); if (allocated(error)) return
        call check(error, e%compressed_size == 200000_int64, 'stored size'); if (allocated(error)) return
        call z%extract(1, to_bytes=b, stat=ist)
        call check(error, ist, ZIP_OK, 'extract noise'); if (allocated(error)) return
        call check(error, all(b == noise(200000)), 'noise contents'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test()'); if (allocated(error)) return
        call z%close()
    end subroutine test_store_fallback

    !> Zstandard entries at levels 0 (stored) to 19 read back, as does a
    !> deflated entry next to them.
    subroutine test_zstd_levels(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer, parameter :: levels(6) = [0, 1, 3, 9, 16, 19]
        type(zip_archive) :: z
        type(zip_entry) :: e
        character(len=:), allocatable :: text, s
        character(len=3) :: name
        integer(int64) :: size1, size19
        integer :: k, ist, i

        call setup()
        text = ''
        do i = 1, 3000
            text = text//'line '//achar(48 + mod(i * 7, 10))//' of a fairly repetitive text file '// &
                   achar(65 + mod(i, 26))//achar(10)
        end do
        call z%open(scratch('w_zstd.zip'), mode='w')
        do k = 1, size(levels)
            write(name, '(a,i0)') 'Z', levels(k)
            call z%add_string(name, text, level=levels(k), method=zip_method_zstd, stat=ist)
            call check(error, ist, ZIP_OK, 'add '//name); if (allocated(error)) return
        end do
        call z%add_string('default', text, method=zip_method_zstd, stat=ist)
        call check(error, ist, ZIP_OK, 'add default level'); if (allocated(error)) return
        call z%add_string('deflated', text, stat=ist)
        call check(error, ist, ZIP_OK, 'add deflated'); if (allocated(error)) return
        call z%add_bytes('big.bin', big_data(), level=19, method=zip_method_zstd, stat=ist)
        call check(error, ist, ZIP_OK, 'add big.bin'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return

        call z%open(scratch('w_zstd.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        do k = 1, size(levels) + 1   ! the levels, then the default level
            call z%get_entry(k, e)
            if (k == 1) then
                call check(error, e%method, zip_method_stored, 'level 0 stores'); if (allocated(error)) return
            else
                call check(error, e%method, zip_method_zstd, e%name//' is zstd'); if (allocated(error)) return
            end if
            if (e%name == 'Z1') size1 = e%compressed_size
            if (e%name == 'Z19') size19 = e%compressed_size
            call z%extract(k, to_string=s, stat=ist)
            call check(error, ist, ZIP_OK, 'extract '//e%name); if (allocated(error)) return
            call check(error, s == text .and. len(s) == len(text), e%name//' contents'); if (allocated(error)) return
        end do
        call check(error, size19 < size1, 'level 19 smaller than level 1'); if (allocated(error)) return
        call z%get_entry(size(levels) + 2, e)
        call check(error, e%method, zip_method_deflated, 'method defaults to deflate'); if (allocated(error)) return
        call z%get_entry(z%find('big.bin'), e)
        call check(error, e%method, zip_method_zstd, 'big.bin is zstd'); if (allocated(error)) return
        call check(error, e%compressed_size < 1000_int64, 'big.bin (period 251) compresses well')
        if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test()'); if (allocated(error)) return
        call z%close()
    end subroutine test_zstd_levels

    !> Incompressible data given to Zstandard is stored.
    subroutine test_zstd_store_fallback(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        integer(int8), allocatable :: b(:)
        integer :: ist
        call setup()
        call z%open(scratch('w_zstd_noise.zip'), mode='w')
        call z%add_bytes('noise.bin', noise(300000), level=19, method=zip_method_zstd, stat=ist)
        call check(error, ist, ZIP_OK, 'add noise'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call z%open(scratch('w_zstd_noise.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        call z%get_entry(1, e)
        call check(error, e%method, zip_method_stored, 'noise stored'); if (allocated(error)) return
        call z%extract(1, to_bytes=b, stat=ist)
        call check(error, ist, ZIP_OK, 'extract'); if (allocated(error)) return
        call check(error, all(b == noise(300000)), 'contents'); if (allocated(error)) return
        call z%close()
    end subroutine test_zstd_store_fallback

    !> Levels outside a method's range, and methods that cannot be written.
    subroutine test_method_errors(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer :: ist
        call setup()
        call z%open(scratch('w_method_errors.zip'), mode='w')
        call z%add_string('a', 'x', level=20, method=zip_method_zstd, stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'zstd level 20'); if (allocated(error)) return
        call z%add_string('a', 'x', level=10, stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'deflate level 10'); if (allocated(error)) return
        call z%add_string('a', 'x', level=-1, method=zip_method_zstd, stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'zstd level -1'); if (allocated(error)) return
        call z%add_string('a', 'x', method=12, stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'method 12 (bzip2)'); if (allocated(error)) return
        call z%add_string('a', 'x', level=9, method=zip_method_stored, stat=ist)
        call check(error, ist, ZIP_OK, 'stored ignores the level'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close')
    end subroutine test_method_errors

    !> When the last entry falls back to stored, the abandoned deflate output
    !> reached past the end of the finished archive; it must not remain.
    subroutine test_no_trailing_bytes(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        integer(int64) :: n
        integer :: ist, u
        call setup()
        call z%open(scratch('w_trailing.zip'), mode='w')
        call z%add_bytes('n.bin', noise(1000000), stat=ist)
        call check(error, ist, ZIP_OK, 'add'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        open(newunit=u, file=scratch('w_trailing.zip'), access='stream', form='unformatted', action='read')
        inquire(unit=u, size=n)
        close(u)
        ! local header + name + data + central header + name + end record
        call check(error, n == 30 + 5 + 1000000 + 46 + 5 + 22, 'exact archive size'); if (allocated(error)) return
        call z%open(scratch('w_trailing.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        call z%get_entry(1, e)
        call check(error, e%method, zip_method_stored, 'stored'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test()'); if (allocated(error)) return
        call z%close()
        call check(error, .not. zip_file_exists(scratch('w_trailing.zip.zip-fortran-tmp2')), 'copy temp gone')
    end subroutine test_no_trailing_bytes

    !> An archive with no entries is valid.
    subroutine test_empty_archive(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer :: ist, u, n
        call setup()
        call z%open(scratch('w_empty.zip'), mode='w', stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        open(newunit=u, file=scratch('w_empty.zip'), access='stream', form='unformatted', action='read')
        inquire(unit=u, size=n)
        close(u)
        call check(error, n, 22, 'just an end record'); if (allocated(error)) return
        call z%open(scratch('w_empty.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        call check(error, z%count(), 0, 'no entries'); if (allocated(error)) return
        call z%close()
    end subroutine test_empty_archive

    !> Enough entries to grow the record array and the name index several times.
    subroutine test_many_entries(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: s
        character(len=16) :: name
        integer :: i, ist
        call setup()
        call z%open(scratch('w_many.zip'), mode='w')
        do i = 1, 500
            write(name, '(a,i0,a)') 'f', i, '.txt'
            call z%add_string(trim(name), trim(name), stat=ist)
            if (ist /= ZIP_OK) exit
        end do
        call check(error, ist, ZIP_OK, 'add 500'); if (allocated(error)) return
        call z%add_string('f250.txt', 'again', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'duplicate after growth'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call z%open(scratch('w_many.zip'))
        call check(error, z%count(), 500, 'count'); if (allocated(error)) return
        do i = 1, 500, 37
            write(name, '(a,i0,a)') 'f', i, '.txt'
            call check(error, z%find(trim(name)), i, 'find'); if (allocated(error)) return
            call z%extract(trim(name), to_string=s)
            call check(error, s, trim(name), 'contents'); if (allocated(error)) return
        end do
        call z%close()
    end subroutine test_many_entries

    !> add_file, with and without `as`.
    subroutine test_add_file(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: s
        integer :: ist
        call setup()
        call write_text_file(scratch('w_src.txt'), 'file contents'//achar(10))
        call z%open(scratch('w_file.zip'), mode='w')
        call z%add_file(scratch('w_src.txt'), stat=ist)
        call check(error, ist, ZIP_OK, 'add_file'); if (allocated(error)) return
        call z%add_file(scratch('w_src.txt'), as='renamed/copy.txt', level=0, stat=ist)
        call check(error, ist, ZIP_OK, 'add_file as'); if (allocated(error)) return
        call z%add_file(scratch('missing.txt'), stat=ist)
        call check(error, ist, ZIP_ERR_IO, 'missing file'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return

        call z%open(scratch('w_file.zip'))
        call check(error, z%count(), 2, 'count'); if (allocated(error)) return
        call check(error, z%has_entry('build/tmp/w_src.txt'), 'default name'); if (allocated(error)) return
        call z%extract('renamed/copy.txt', to_string=s, stat=ist)
        call check(error, ist, ZIP_OK, 'extract'); if (allocated(error)) return
        call check(error, s, 'file contents'//achar(10), 'contents'); if (allocated(error)) return
        call z%close()
    end subroutine test_add_file

    !> Names are normalized; unsafe names are refused.
    subroutine test_names(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer :: ist
        call setup()
        call z%open(scratch('w_names.zip'), mode='w')
        call z%add_string('a\b\./c.txt', 'x', stat=ist)
        call check(error, ist, ZIP_OK, 'backslashes'); if (allocated(error)) return
        call check(error, z%has_entry('a/b/c.txt'), 'normalized'); if (allocated(error)) return
        call z%add_dir('d/e/', stat=ist)
        call check(error, ist, ZIP_OK, 'dir with slash'); if (allocated(error)) return
        call z%add_dir('f', stat=ist)
        call check(error, z%has_entry('f/'), 'dir gets slash'); if (allocated(error)) return
        call z%add_string('../evil.txt', 'x', stat=ist)
        call check(error, ist, ZIP_ERR_UNSAFE_PATH, 'parent dir'); if (allocated(error)) return
        call z%add_string('/abs.txt', 'x', stat=ist)
        call check(error, ist, ZIP_ERR_UNSAFE_PATH, 'absolute'); if (allocated(error)) return
        call z%add_string('C:x.txt', 'x', stat=ist)
        call check(error, ist, ZIP_ERR_UNSAFE_PATH, 'drive'); if (allocated(error)) return
        call z%add_string('', 'x', stat=ist)
        call check(error, ist, ZIP_ERR_UNSAFE_PATH, 'empty'); if (allocated(error)) return
        call z%add_string('./.', 'x', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'only dots'); if (allocated(error)) return
        call z%add_string('g/', 'x', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'file name ending in /'); if (allocated(error)) return
        call z%add_string('a/b/c.txt', 'y', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'duplicate'); if (allocated(error)) return
        call check(error, z%count(), 3, 'only the good ones'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
    end subroutine test_names

    !> Operations in the wrong mode, bad levels, oversized comments.
    subroutine test_errors(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: s
        integer :: ist
        call setup()
        call z%add_string('x', 'x', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'add when closed'); if (allocated(error)) return

        call z%open(fixture('stored.zip'))
        call z%add_string('x', 'x', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'add in read mode'); if (allocated(error)) return
        call z%set_comment('x', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'comment in read mode'); if (allocated(error)) return
        call z%close()

        call z%open(scratch('w_errors.zip'), mode='w')
        call z%add_string('x', 'x', level=10, stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'level 10'); if (allocated(error)) return
        call z%add_string('x', 'x', level=-1, stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'level -1'); if (allocated(error)) return
        call z%set_comment(repeat('c', 65536), stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'long comment'); if (allocated(error)) return
        call z%add_string('x', 'x', stat=ist)
        call check(error, ist, ZIP_OK, 'good add after errors'); if (allocated(error)) return
        call z%extract('x', to_string=s, stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'extract in write mode'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'test in write mode'); if (allocated(error)) return
        call z%extract_all(scratch('w_errors_out'), stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'extract_all in write mode'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return

        call z%open(scratch('w_errors.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        call check(error, z%count(), 1, 'one entry'); if (allocated(error)) return
        call z%close()

        call z%open(scratch('no-such-dir/x.zip'), mode='w', stat=ist)
        call check(error, ist, ZIP_ERR_IO, 'unwritable location'); if (allocated(error)) return
        call check(error, .not. z%is_open(), 'not open'); if (allocated(error)) return
    end subroutine test_errors

    !> close(discard=.true.) leaves an existing file untouched.
    subroutine test_discard(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path, s
        integer :: ist
        call setup()
        path = scratch('w_discard.zip')
        call z%open(path, mode='w')
        call z%add_string('keep.txt', 'original')
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'first close'); if (allocated(error)) return

        call z%open(path, mode='w')
        call z%add_string('other.txt', 'replacement')
        call z%close(discard=.true., stat=ist)
        call check(error, ist, ZIP_OK, 'discard'); if (allocated(error)) return
        call check(error, .not. zip_file_exists(path//'.zip-fortran-tmp'), 'temp gone'); if (allocated(error)) return

        call z%open(path, stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        call z%extract('keep.txt', to_string=s, stat=ist)
        call check(error, ist, ZIP_OK, 'old entry still there'); if (allocated(error)) return
        call check(error, s, 'original', 'old contents'); if (allocated(error)) return
        call check(error, .not. z%has_entry('other.txt'), 'new entry absent'); if (allocated(error)) return
        call z%close()
    end subroutine test_discard

    !> Mode 'w' replaces whatever was at the path, even a non-ZIP file.
    subroutine test_replace_existing(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer :: ist
        call setup()
        call write_text_file(scratch('w_replace.zip'), repeat('not a zip ', 1000))
        call z%open(scratch('w_replace.zip'), mode='w')
        call z%add_string('a.txt', 'a')
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call z%open(scratch('w_replace.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        call check(error, z%count(), 1, 'count'); if (allocated(error)) return
        call z%close()
    end subroutine test_replace_existing

    !> Whole contents of a file, as bytes.
    function read_file_bytes(path) result(b)
        character(len=*), intent(in) :: path  !! file to read
        integer(int8), allocatable :: b(:)
        integer :: u, n
        open(newunit=u, file=path, status='old', access='stream', form='unformatted', action='read')
        inquire(unit=u, size=n)
        allocate(b(n))
        if (n > 0) read(u) b
        close(u)
    end function read_file_bytes

    !> Number of times the 4-byte signature `sig` occurs in `b`.
    pure integer function count_sig(b, sig)
        integer(int8), intent(in) :: b(:)  !! bytes to search
        integer(int8), intent(in) :: sig(4)  !! signature bytes
        integer :: i
        count_sig = 0
        do i = 1, size(b) - 3
            if (all(b(i:i+3) == sig)) count_sig = count_sig + 1
        end do
    end function count_sig

    !> `force_zip64` writes ZIP64 records for small archives; they read back.
    subroutine test_force_zip64(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        character(len=:), allocatable :: s
        integer(int8), allocatable :: b(:)
        integer(int8), parameter :: sig_z64_end(4) = [80_int8, 75_int8, 6_int8, 6_int8]
        integer(int8), parameter :: sig_z64_loc(4) = [80_int8, 75_int8, 6_int8, 7_int8]
        integer :: ist
        call setup()
        call z%open(scratch('w_zip64.zip'), mode='w', force_zip64=.true., stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return
        call z%add_string('hello.txt', hello_text(), stat=ist)
        call check(error, ist, ZIP_OK, 'add hello'); if (allocated(error)) return
        call z%add_dir('dir', stat=ist)
        call check(error, ist, ZIP_OK, 'add dir'); if (allocated(error)) return
        call z%add_bytes('dir/big.bin', big_data(), stat=ist)
        call check(error, ist, ZIP_OK, 'add big'); if (allocated(error)) return
        call z%add_bytes('noise.bin', noise(50000), stat=ist)
        call check(error, ist, ZIP_OK, 'add noise'); if (allocated(error)) return
        call z%add_string('empty.txt', '', stat=ist)
        call check(error, ist, ZIP_OK, 'add empty'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return

        b = read_file_bytes(scratch('w_zip64.zip'))
        call check(error, count_sig(b, sig_z64_end), 1, 'one ZIP64 end record'); if (allocated(error)) return
        call check(error, count_sig(b, sig_z64_loc), 1, 'one ZIP64 locator'); if (allocated(error)) return

        call z%open(scratch('w_zip64.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        call check(error, z%count(), 5, 'count'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test()'); if (allocated(error)) return
        call z%extract('hello.txt', to_string=s)
        call check(error, s, hello_text(), 'hello'); if (allocated(error)) return
        call z%extract('dir/big.bin', to_bytes=b)
        call check(error, all(b == big_data()), 'big'); if (allocated(error)) return
        call z%get_entry(4, e)
        call check(error, e%method, zip_method_stored, 'noise stored'); if (allocated(error)) return
        call z%extract(4, to_bytes=b)
        call check(error, all(b == noise(50000)), 'noise'); if (allocated(error)) return
        call z%get_entry(2, e)
        call check(error, e%is_dir, 'dir'); if (allocated(error)) return
        call z%close()
    end subroutine test_force_zip64

    !> More than 65535 entries needs a ZIP64 end record.
    subroutine test_zip64_count(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer, parameter :: n = 70000
        type(zip_archive) :: z
        character(len=:), allocatable :: s
        character(len=16) :: name
        integer :: i, ist
        call setup()
        call z%open(scratch('w_count.zip'), mode='w')
        do i = 1, n
            write(name, '(a,i0)') 'e', i
            call z%add_string(trim(name), trim(name), level=0, stat=ist)
            if (ist /= ZIP_OK) exit
        end do
        call check(error, ist, ZIP_OK, 'add'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return

        call z%open(scratch('w_count.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        call check(error, z%count(), n, 'count'); if (allocated(error)) return
        do i = 1, n, 9999
            write(name, '(a,i0)') 'e', i
            call check(error, z%find(trim(name)), i, 'find'); if (allocated(error)) return
            call z%extract(i, to_string=s)
            call check(error, s, trim(name), 'contents'); if (allocated(error)) return
        end do
        call check(error, z%find('e70000'), n, 'last'); if (allocated(error)) return
        call z%close()
    end subroutine test_zip64_count

    !> Opt-in (ZIP_LARGE_TESTS=1; needs about 4.5 GB of disk and a minute):
    !> entries over 4 GiB, stored and deflated, and entries at offsets over
    !> 4 GiB. The input is a sparse file of zeros ending in one 'x'.
    subroutine test_zip64_large(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer(int64), parameter :: big = 4_int64 * 1024**3 + 12345
        type(zip_archive) :: z
        type(zip_entry) :: e
        character(len=:), allocatable :: s, src, path
        character(len=8) :: flag
        integer :: ist, u, n

        call get_environment_variable('ZIP_LARGE_TESTS', flag, n)
        if (flag /= '1') return
        call setup()
        src = scratch('large_src.bin')
        path = scratch('w_large.zip')
        open(newunit=u, file=src, status='replace', access='stream', form='unformatted', action='write')
        write(u, pos=big) 'x'
        close(u)

        call z%open(path, mode='w', stat=ist)
        call z%add_file(src, as='stored.bin', level=0, stat=ist)
        call check(error, ist, ZIP_OK, 'add stored'); if (allocated(error)) return
        call z%add_file(src, as='deflated.bin', level=1, stat=ist)
        call check(error, ist, ZIP_OK, 'add deflated'); if (allocated(error)) return
        call z%add_string('after.txt', hello_text(), stat=ist)
        call check(error, ist, ZIP_OK, 'add small'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call zip_delete_file(src, ist)

        call z%open(path, stat=ist)
        call check(error, ist, ZIP_OK, 'reopen'); if (allocated(error)) return
        call z%get_entry(1, e)
        call check(error, e%size == big .and. e%compressed_size == big, 'stored sizes'); if (allocated(error)) return
        call z%get_entry(2, e)
        call check(error, e%size == big .and. e%compressed_size < 50000000_int64, 'deflated sizes')
        if (allocated(error)) return
        call z%extract('after.txt', to_string=s, stat=ist)
        call check(error, ist == ZIP_OK .and. s == hello_text(), 'entry past 4 GiB'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test() all'); if (allocated(error)) return
        call z%close()
    end subroutine test_zip64_large

end module test_write
