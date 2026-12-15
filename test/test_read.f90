!> Reading archives written by Python's zipfile, and rejecting malformed ones.
module test_read
    use testdrive, only: new_unittest, unittest_type, error_type, check, test_failed
    use zip_kinds, only: int8, int64
    use zip_fortran
    use zip_os, only: zip_make_dir, zip_file_exists
    use fixture_data
    implicit none
    private

    public :: collect_read_tests

contains

    !> Collect the archive-reading tests.
    subroutine collect_read_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)  !! the tests in this suite
        testsuite = [ &
            new_unittest('list-stored', test_list_stored), &
            new_unittest('extract-string', test_extract_string), &
            new_unittest('extract-bytes', test_extract_bytes), &
            new_unittest('extract-file', test_extract_file), &
            new_unittest('extract-by-index', test_extract_by_index), &
            new_unittest('extract-empty-and-dir', test_extract_empty_and_dir), &
            new_unittest('test-crc-all', test_test_all), &
            new_unittest('not-found', test_not_found), &
            new_unittest('bad-arguments', test_bad_arguments), &
            new_unittest('state-errors', test_state_errors), &
            new_unittest('empty-archive', test_empty_archive), &
            new_unittest('utf8-name', test_utf8), &
            new_unittest('comments', test_comments), &
            new_unittest('prefixed-archive', test_prefixed), &
            new_unittest('data-descriptor', test_descriptor), &
            new_unittest('encrypted', test_encrypted), &
            new_unittest('deflated', test_deflated), &
            new_unittest('zip64', test_zip64), &
            new_unittest('zip64-prefixed', test_zip64_prefixed), &
            new_unittest('malformed', test_malformed), &
            new_unittest('no-partial-output', test_no_partial_output), &
            new_unittest('failure-keeps-existing-file', test_keeps_existing) ]
    end subroutine collect_read_tests

    ! --- helpers ---------------------------------------------------------------

    !> Open a fixture, failing the test if that does not work.
    subroutine open_ok(z, name, error)
        type(zip_archive), intent(inout) :: z  !! archive object to open
        character(len=*), intent(in) :: name  !! fixture file name
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer :: ist
        character(len=:), allocatable :: msg
        call z%open(fixture(name), stat=ist, errmsg=msg)
        if (ist /= ZIP_OK) call test_failed(error, 'cannot open '//name//': '//msg)
    end subroutine open_ok

    !> True if two byte arrays have the same size and contents.
    logical function same_bytes(a, b)
        integer(int8), intent(in) :: a(:)  !! first array
        integer(int8), intent(in) :: b(:)  !! second array
        same_bytes = size(a) == size(b)
        if (same_bytes) same_bytes = all(a == b)
    end function same_bytes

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

    ! --- tests -----------------------------------------------------------------

    !> Names, sizes, flags, times and comments of stored.zip.
    subroutine test_list_stored(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        character(len=*), parameter :: names(5) = [character(len=15) :: &
            'hello.txt', 'empty.txt', 'dir/', 'dir/binary.bin', 'dir/sub/big.bin']
        integer(int64), parameter :: sizes(5) = [14_int64, 0_int64, 0_int64, 1024_int64, 100000_int64]
        integer :: i

        call open_ok(z, 'stored.zip', error); if (allocated(error)) return
        call check(error, z%count(), 5, 'entry count'); if (allocated(error)) return
        call check(error, z%get_comment(), 'stored fixture', 'archive comment'); if (allocated(error)) return
        do i = 1, 5
            call z%get_entry(i, e)
            call check(error, e%name, trim(names(i)), 'name'); if (allocated(error)) return
            call check(error, e%index, i, 'index'); if (allocated(error)) return
            call check(error, e%size, sizes(i), 'size of '//e%name); if (allocated(error)) return
            call check(error, e%compressed_size, sizes(i), 'stored csize of '//e%name); if (allocated(error)) return
            call check(error, e%method, zip_method_stored, 'method'); if (allocated(error)) return
            call check(error, e%is_dir .eqv. (i == 3), 'is_dir of '//e%name); if (allocated(error)) return
            call check(error, .not. e%is_encrypted .and. .not. e%is_utf8, 'flags'); if (allocated(error)) return
            call check(error, e%mtime%year == 2024 .and. e%mtime%month == 1 .and. e%mtime%day == 2 .and. &
                              e%mtime%hour == 3 .and. e%mtime%minute == 4 .and. e%mtime%second == 6, 'mtime')
            if (allocated(error)) return
        end do
        call z%get_entry(1, e)
        call check(error, e%crc, crc32_string(hello_text()), 'crc of hello.txt')
        call z%close()
    end subroutine test_list_stored

    !> Extract an entry to a string.
    subroutine test_extract_string(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: s
        integer :: ist
        call open_ok(z, 'stored.zip', error); if (allocated(error)) return
        call z%extract('hello.txt', to_string=s, stat=ist)
        call check(error, ist, ZIP_OK, 'extract status'); if (allocated(error)) return
        call check(error, s, hello_text(), 'contents')
        call z%close()
    end subroutine test_extract_string

    !> Extract entries to byte arrays, including one larger than an I/O chunk.
    subroutine test_extract_bytes(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer(int8), allocatable :: b(:)
        integer :: ist
        call open_ok(z, 'stored.zip', error); if (allocated(error)) return
        call z%extract('dir/binary.bin', to_bytes=b, stat=ist)
        call check(error, ist, ZIP_OK, 'binary status'); if (allocated(error)) return
        call check(error, same_bytes(b, binary_data()), 'binary contents'); if (allocated(error)) return
        ! Larger than one I/O chunk:
        call z%extract('dir/sub/big.bin', to_bytes=b, stat=ist)
        call check(error, ist, ZIP_OK, 'big status'); if (allocated(error)) return
        call check(error, same_bytes(b, big_data()), 'big contents')
        call z%close()
    end subroutine test_extract_bytes

    !> Extract an entry to a file.
    subroutine test_extract_file(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer :: ist
        character(len=:), allocatable :: msg
        call zip_make_dir('build/tmp', ist)
        call open_ok(z, 'stored.zip', error); if (allocated(error)) return
        call z%extract('dir/sub/big.bin', to_file=scratch('big.bin'), stat=ist, errmsg=msg)
        if (ist /= ZIP_OK) then
            call test_failed(error, 'extract to file: '//msg); return
        end if
        call check(error, same_bytes(read_file_bytes(scratch('big.bin')), big_data()), 'file contents')
        call z%close()
    end subroutine test_extract_file

    !> Extract an entry by its number instead of its name.
    subroutine test_extract_by_index(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: s
        integer :: ist
        call open_ok(z, 'stored.zip', error); if (allocated(error)) return
        call z%extract(1, to_string=s, stat=ist)
        call check(error, ist, ZIP_OK, 'status'); if (allocated(error)) return
        call check(error, s, hello_text(), 'contents')
        call z%close()
    end subroutine test_extract_by_index

    !> An empty file and a directory entry extract to empty strings.
    subroutine test_extract_empty_and_dir(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: s
        integer :: ist
        call open_ok(z, 'stored.zip', error); if (allocated(error)) return
        call z%extract('empty.txt', to_string=s, stat=ist)
        call check(error, ist == ZIP_OK .and. len(s) == 0, 'empty file'); if (allocated(error)) return
        call z%extract('dir/', to_string=s, stat=ist)
        call check(error, ist == ZIP_OK .and. len(s) == 0, 'directory entry')
        call z%close()
    end subroutine test_extract_empty_and_dir

    !> test() passes on a good archive.
    subroutine test_test_all(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer :: ist
        call open_ok(z, 'stored.zip', error); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test() on a good archive')
        call z%close()
    end subroutine test_test_all

    !> Lookups of missing names and indices fail cleanly; near-miss names do not match.
    subroutine test_not_found(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        character(len=:), allocatable :: s, msg
        integer :: ist
        call open_ok(z, 'stored.zip', error); if (allocated(error)) return
        call check(error, z%find('nope.txt'), 0, 'find missing'); if (allocated(error)) return
        call check(error, .not. z%has_entry('hello.tx'), 'prefix is not a match'); if (allocated(error)) return
        call check(error, .not. z%has_entry('hello.txt '), 'trailing blank is not a match'); if (allocated(error)) return
        call check(error, z%has_entry('dir/sub/big.bin'), 'has_entry'); if (allocated(error)) return
        call z%extract('nope.txt', to_string=s, stat=ist, errmsg=msg)
        call check(error, ist, ZIP_ERR_NOT_FOUND, 'extract missing'); if (allocated(error)) return
        call check(error, index(msg, 'nope.txt') > 0, 'message names the entry'); if (allocated(error)) return
        call z%extract(0, to_string=s, stat=ist)
        call check(error, ist, ZIP_ERR_NOT_FOUND, 'index 0'); if (allocated(error)) return
        call z%get_entry(6, e, stat=ist)
        call check(error, ist, ZIP_ERR_NOT_FOUND, 'index past end')
        call z%close()
    end subroutine test_not_found

    !> extract needs exactly one destination.
    subroutine test_bad_arguments(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: s
        integer(int8), allocatable :: b(:)
        integer :: ist
        call open_ok(z, 'stored.zip', error); if (allocated(error)) return
        call z%extract('hello.txt', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'no destination'); if (allocated(error)) return
        call z%extract('hello.txt', to_string=s, to_bytes=b, stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'two destinations')
        call z%close()
    end subroutine test_bad_arguments

    !> Using a closed archive, opening twice, missing files, last_error and reuse.
    subroutine test_state_errors(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: s, msg
        integer :: ist
        type(zip_error) :: err
        type(zip_entry) :: e

        call check(error, z%count(), 0, 'count when closed'); if (allocated(error)) return
        call z%extract('hello.txt', to_string=s, stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'extract when closed'); if (allocated(error)) return
        call check(error, z%find('hello.txt'), 0, 'find when closed'); if (allocated(error)) return
        call z%extract(1, to_string=s, stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'extract index when closed'); if (allocated(error)) return
        call z%get_entry(1, e, stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'get_entry when closed'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'test when closed'); if (allocated(error)) return
        call z%extract_all('unused', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'extract_all when closed'); if (allocated(error)) return
        call z%commit(stat=ist, errmsg=msg)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'commit when closed'); if (allocated(error)) return
        call check(error, msg, 'invalid argument: archive is not open', 'commit message'); if (allocated(error)) return
        call z%add_string('a.txt', 'a', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'add when closed'); if (allocated(error)) return
        call z%remove('a.txt', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'remove when closed'); if (allocated(error)) return
        ! Every code has a name.
        do ist = ZIP_OK, ZIP_ERR_UNSAFE_PATH + 1
            msg = zip_error_name(ist)
            call check(error, len(msg) > 0, 'error name'); if (allocated(error)) return
        end do
        call check(error, zip_error_name(ZIP_ERR_UNSAFE_PATH + 1), 'unknown error'); if (allocated(error)) return
        call z%open(fixture('does-not-exist.zip'), stat=ist, errmsg=msg)
        call check(error, ist, ZIP_ERR_IO, 'missing file'); if (allocated(error)) return
        call check(error, .not. z%is_open(), 'not open after failure'); if (allocated(error)) return
        call z%open(fixture('stored.zip'), mode='x', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'unknown mode'); if (allocated(error)) return

        call open_ok(z, 'stored.zip', error); if (allocated(error)) return
        call z%open(fixture('stored.zip'), stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'open twice'); if (allocated(error)) return
        call check(error, z%is_open(), 'first open survives'); if (allocated(error)) return

        ! Without stat, the error is still available afterwards.
        call z%extract('nope.txt', to_string=s)
        err = z%last_error()
        call check(error, err%code, ZIP_ERR_NOT_FOUND, 'last_error'); if (allocated(error)) return
        call z%close()
        call check(error, .not. z%is_open() .and. z%count() == 0, 'closed'); if (allocated(error)) return
        ! The same object can be reused.
        call open_ok(z, 'empty.zip', error)
        call z%close()
    end subroutine test_state_errors

    !> An archive with no entries.
    subroutine test_empty_archive(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer :: ist
        call open_ok(z, 'empty.zip', error); if (allocated(error)) return
        call check(error, z%count(), 0, 'no entries'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test')
        call z%close()
    end subroutine test_empty_archive

    !> Entry names flagged as UTF-8 are returned as their UTF-8 bytes.
    subroutine test_utf8(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        character(len=:), allocatable :: s
        integer :: ist
        call open_ok(z, 'utf8.zip', error); if (allocated(error)) return
        call z%get_entry(1, e)
        call check(error, e%name == utf8_name() .and. len(e%name) == len(utf8_name()), 'UTF-8 name bytes')
        if (allocated(error)) return
        call check(error, e%is_utf8, 'UTF-8 flag'); if (allocated(error)) return
        call z%extract(utf8_name(), to_string=s, stat=ist)
        call check(error, ist == ZIP_OK .and. s == utf8_text(), 'extract by UTF-8 name')
        call z%close()
    end subroutine test_utf8

    !> Archive and entry comments.
    subroutine test_comments(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        call open_ok(z, 'comments.zip', error); if (allocated(error)) return
        call check(error, z%get_comment(), 'archive comment', 'archive comment'); if (allocated(error)) return
        call z%get_entry(1, e)
        call check(error, e%comment, 'entry comment', 'entry comment')
        call z%close()
    end subroutine test_comments

    !> An archive with data prepended (like a self-extractor) is read correctly.
    subroutine test_prefixed(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer(int8), allocatable :: b(:)
        integer :: ist
        call open_ok(z, 'prefixed.zip', error); if (allocated(error)) return
        call check(error, z%count(), 5, 'entries'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test'); if (allocated(error)) return
        call z%extract('dir/sub/big.bin', to_bytes=b, stat=ist)
        call check(error, ist == ZIP_OK .and. same_bytes(b, big_data()), 'contents')
        call z%close()
    end subroutine test_prefixed

    !> Entries written with data descriptors (sizes after the data).
    subroutine test_descriptor(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer(int8), allocatable :: b(:)
        character(len=:), allocatable :: s
        integer :: ist
        call open_ok(z, 'descriptor.zip', error); if (allocated(error)) return
        call z%extract('hello.txt', to_string=s, stat=ist)
        call check(error, ist == ZIP_OK .and. s == hello_text(), 'hello'); if (allocated(error)) return
        call z%extract('dir/binary.bin', to_bytes=b, stat=ist)
        call check(error, ist == ZIP_OK .and. same_bytes(b, binary_data()), 'binary')
        call z%close()
    end subroutine test_descriptor

    !> Encrypted entries are listed but not extracted.
    subroutine test_encrypted(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        character(len=:), allocatable :: s
        integer :: ist
        call open_ok(z, 'encrypted.zip', error); if (allocated(error)) return
        call z%get_entry(1, e)
        call check(error, e%is_encrypted, 'encrypted flag'); if (allocated(error)) return
        call z%extract(1, to_string=s, stat=ist)
        call check(error, ist, ZIP_ERR_UNSUPPORTED, 'extract encrypted')
        call z%close()
    end subroutine test_encrypted

    !> Deflated entries (written by zlib via Python) extract to the same data as stored.zip.
    subroutine test_deflated(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        call check_deflated_files('deflated.zip', error)
    end subroutine test_deflated

    !> The same files in ZIP64 form: ZIP64 local and central extra fields
    !> and a ZIP64 end record.
    subroutine test_zip64(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        call check_deflated_files('zip64.zip', error); if (allocated(error)) return
        call open_ok(z, 'zip64.zip', error); if (allocated(error)) return
        call check(error, z%get_comment(), 'zip64 fixture', 'comment')
        call z%close()
    end subroutine test_zip64

    !> ZIP64 with data in front: the ZIP64 end record is not where its locator says.
    subroutine test_zip64_prefixed(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        call check_deflated_files('zip64_prefixed.zip', error)
    end subroutine test_zip64_prefixed

    !> Open a fixture holding the standard files, deflated, and check them all.
    subroutine check_deflated_files(name, error)
        character(len=*), intent(in) :: name  !! fixture file name
        type(error_type), allocatable, intent(out) :: error  !! set if the check fails
        type(zip_archive) :: z
        type(zip_entry) :: e
        character(len=:), allocatable :: s
        integer(int8), allocatable :: b(:)
        integer :: ist
        call open_ok(z, name, error); if (allocated(error)) return
        call check(error, z%count(), 5, 'entries'); if (allocated(error)) return
        call z%get_entry(5, e)
        call check(error, e%method == zip_method_deflated .and. e%size == 100000 .and. &
                          e%compressed_size < e%size, 'big.bin is deflated'); if (allocated(error)) return
        call z%extract('hello.txt', to_string=s, stat=ist)
        call check(error, ist == ZIP_OK .and. s == hello_text(), 'hello.txt'); if (allocated(error)) return
        call z%extract('empty.txt', to_string=s, stat=ist)
        call check(error, ist == ZIP_OK .and. len(s) == 0, 'empty.txt'); if (allocated(error)) return
        call z%extract('dir/binary.bin', to_bytes=b, stat=ist)
        call check(error, ist == ZIP_OK .and. same_bytes(b, binary_data()), 'binary.bin'); if (allocated(error)) return
        call z%extract('dir/sub/big.bin', to_bytes=b, stat=ist)
        call check(error, ist == ZIP_OK .and. same_bytes(b, big_data()), 'big.bin'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test')
        call z%close()
    end subroutine check_deflated_files

    !> Each malformed fixture fails with a specific code, either when opened
    !> or (if the damage is inside an entry) when its entries are tested.
    subroutine test_malformed(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type :: case_t
            character(len=40) :: file
            integer :: open_code    !! expected from open
            integer :: test_code    !! expected from test() if open succeeds
        end type case_t
        type(case_t), parameter :: cases(*) = [ &
            case_t('not_a_zip.zip',               ZIP_ERR_NOT_ZIP,     0), &
            case_t('too_short.zip',               ZIP_ERR_NOT_ZIP,     0), &
            case_t('truncated_eocd.zip',          ZIP_ERR_NOT_ZIP,     0), &
            case_t('truncated_data.zip',          ZIP_ERR_NOT_ZIP,     0), &
            case_t('cd_offset_out_of_range.zip',  ZIP_ERR_FORMAT,      0), &
            case_t('cd_size_too_big.zip',         ZIP_ERR_FORMAT,      0), &
            case_t('too_many_entries.zip',        ZIP_ERR_FORMAT,      0), &
            case_t('multi_disk.zip',              ZIP_ERR_UNSUPPORTED, 0), &
            case_t('cd_name_overflow.zip',        ZIP_ERR_FORMAT,      0), &
            case_t('lfh_offset_out_of_range.zip', ZIP_ERR_FORMAT,      0), &
            case_t('bad_local_signature.zip',     ZIP_OK, ZIP_ERR_FORMAT), &
            case_t('local_name_mismatch.zip',     ZIP_OK, ZIP_ERR_FORMAT), &
            case_t('data_overlaps_cd.zip',        ZIP_ERR_FORMAT,      0), &
            case_t('overlapping_entries.zip',     ZIP_ERR_FORMAT,      0), &
            case_t('stored_size_mismatch.zip',    ZIP_OK, ZIP_ERR_FORMAT), &
            case_t('bad_crc.zip',                 ZIP_OK, ZIP_ERR_CRC), &
            case_t('unknown_method.zip',          ZIP_OK, ZIP_ERR_UNSUPPORTED), &
            case_t('impossible_ratio.zip',        ZIP_OK, ZIP_ERR_FORMAT), &
            case_t('bad_deflate_data.zip',        ZIP_OK, ZIP_ERR_FORMAT), &
            case_t('zstd_impossible_ratio.zip',   ZIP_OK, ZIP_ERR_FORMAT), &
            case_t('zip64_bad_record_signature.zip', ZIP_ERR_FORMAT,  0), &
            case_t('zip64_bad_record_size.zip',   ZIP_ERR_FORMAT,      0), &
            case_t('zip64_multi_disk.zip',        ZIP_ERR_UNSUPPORTED, 0), &
            case_t('zip64_huge_count.zip',        ZIP_ERR_FORMAT,      0), &
            case_t('zip64_value_out_of_range.zip', ZIP_ERR_FORMAT,     0), &
            case_t('zip64_missing_extra.zip',     ZIP_ERR_FORMAT,      0), &
            case_t('zip64_short_extra.zip',       ZIP_ERR_FORMAT,      0), &
            case_t('zip64_local_mismatch.zip',    ZIP_OK, ZIP_ERR_FORMAT) ]
        type(zip_archive) :: z
        type(case_t) :: c
        character(len=:), allocatable :: msg, f
        integer :: i, ist

        do i = 1, size(cases)
            c = cases(i)
            f = trim(c%file)
            call z%open(fixture('bad/'//f), stat=ist, errmsg=msg)
            call check(error, ist, c%open_code, f//': open ('//zip_error_name(ist)//')')
            if (allocated(error)) return
            if (ist /= ZIP_OK) then
                call check(error, allocated(msg), f//': errmsg set'); if (allocated(error)) return
                call check(error, .not. z%is_open(), f//': closed after failed open'); if (allocated(error)) return
                cycle
            end if
            call z%test(stat=ist, errmsg=msg)
            call check(error, ist, c%test_code, f//': test ('//zip_error_name(ist)//')')
            call z%close()
            if (allocated(error)) return
        end do
    end subroutine test_malformed

    !> A failed extraction to a file must not leave a partial file behind.
    subroutine test_no_partial_output(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer :: ist
        call zip_make_dir('build/tmp', ist)
        call z%open(fixture('bad/bad_crc.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return
        call z%extract('hello.txt', to_file=scratch('bad_crc.txt'), stat=ist)
        call check(error, ist, ZIP_ERR_CRC, 'CRC error'); if (allocated(error)) return
        call check(error, .not. zip_file_exists(scratch('bad_crc.txt')), 'no partial file')
        call z%close()
    end subroutine test_no_partial_output

    !> A failed extraction leaves an existing destination file untouched.
    subroutine test_keeps_existing(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer :: ist, iunit
        character(len=8) :: before
        call zip_make_dir('build/tmp', ist)
        open(newunit=iunit, file=scratch('keep.txt'), status='replace', access='stream', form='unformatted')
        write(iunit) 'original'
        close(iunit)
        call z%open(fixture('bad/bad_crc.zip'), stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return
        call z%extract('hello.txt', to_file=scratch('keep.txt'), stat=ist)
        call z%close()
        call check(error, ist, ZIP_ERR_CRC, 'CRC error'); if (allocated(error)) return
        open(newunit=iunit, file=scratch('keep.txt'), status='old', access='stream', form='unformatted')
        read(iunit) before
        close(iunit)
        call check(error, before, 'original', 'existing file was changed')
        if (allocated(error)) return
        call check(error, .not. zip_file_exists(scratch('keep.txt')//'.zip-fortran-tmp'), 'temporary file left behind')
    end subroutine test_keeps_existing

end module test_read
