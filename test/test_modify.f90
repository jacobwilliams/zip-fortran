!> Modifying archives (mode 'a'): append, remove, rename, extract with
!> removal, commit, and failures that must leave the original untouched.
module test_modify
    use testdrive, only: new_unittest, unittest_type, error_type, check, test_failed
    use zip_kinds, only: int8, int64
    use zip_fortran
    use zip_os, only: zip_make_dirs, zip_make_dir, zip_file_exists, zip_delete_file
    use fixture_data
    implicit none
    private

    public :: collect_modify_tests

contains

    !> Collect the modification tests.
    subroutine collect_modify_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)  !! the tests in this suite
        testsuite = [ &
            new_unittest('append', test_append), &
            new_unittest('append-to-empty', test_append_to_empty), &
            new_unittest('remove', test_remove), &
            new_unittest('rename', test_rename), &
            new_unittest('extract-remove', test_extract_remove), &
            new_unittest('extract-all-remove', test_extract_all_remove), &
            new_unittest('failed-extraction-keeps-entry', test_failed_extract_keeps), &
            new_unittest('staged-entries', test_staged), &
            new_unittest('commit-keeps-open', test_commit), &
            new_unittest('foreign-archives-preserved', test_foreign), &
            new_unittest('no-edits-no-rewrite', test_no_edits), &
            new_unittest('discard', test_discard), &
            new_unittest('failure-bad-entry', test_failure_bad_entry), &
            new_unittest('failure-cannot-create', test_failure_cannot_create), &
            new_unittest('append-creates', test_append_creates), &
            new_unittest('wrong-mode', test_wrong_mode), &
            new_unittest('force-zip64', test_force_zip64) ]
    end subroutine collect_modify_tests

    ! --- helpers ---------------------------------------------------------------

    !> Whole contents of a file, as bytes (empty if it does not exist).
    function read_file_bytes(path) result(b)
        character(len=*), intent(in) :: path  !! file to read
        integer(int8), allocatable :: b(:)
        integer :: u, n, ios
        open(newunit=u, file=path, status='old', access='stream', form='unformatted', action='read', iostat=ios)
        if (ios /= 0) then
            allocate(b(0))
            return
        end if
        inquire(unit=u, size=n)
        allocate(b(n))
        if (n > 0) read(u) b
        close(u)
    end function read_file_bytes

    !> Write `b` to the file at `path`, replacing it.
    subroutine write_file_bytes(path, b)
        character(len=*), intent(in) :: path  !! file to write
        integer(int8), intent(in) :: b(:)  !! contents
        integer :: u
        open(newunit=u, file=path, status='replace', access='stream', form='unformatted', action='write')
        write(u) b
        close(u)
    end subroutine write_file_bytes

    !> Scratch copy of a fixture, returning its path.
    function copy_fixture(name, copy) result(path)
        character(len=*), intent(in) :: name  !! fixture file name (may include 'bad/')
        character(len=*), intent(in) :: copy  !! scratch file name
        character(len=:), allocatable :: path
        integer :: ios
        call zip_make_dirs(scratch(''), ios)
        path = scratch(copy)
        call write_file_bytes(path, read_file_bytes(fixture(name)))
    end function copy_fixture

    !> True if no staging or temporary file is left next to `path`.
    logical function no_leftovers(path)
        character(len=*), intent(in) :: path  !! archive path
        no_leftovers = .not. (zip_file_exists(path//'.zip-fortran-tmp') .or. &
                              zip_file_exists(path//'.zip-fortran-new') .or. &
                              zip_file_exists(path//'.zip-fortran-bak'))
    end function no_leftovers

    !> Create a scratch archive with entries a.txt, b.txt, d/ and d/c.txt.
    subroutine make_base(path, error)
        character(len=*), intent(in) :: path  !! scratch archive path
        type(error_type), allocatable, intent(out) :: error  !! set on failure
        type(zip_archive) :: z
        integer :: ist
        call zip_make_dirs(scratch(''), ist)
        call z%open(path, mode='w', stat=ist)
        call check(error, ist, ZIP_OK, 'open base archive'); if (allocated(error)) return
        call z%add_string('a.txt', 'alpha', stat=ist)
        call z%add_bytes('b.txt', big_data(), stat=ist)
        call z%add_dir('d', stat=ist)
        call z%add_string('d/c.txt', 'gamma', stat=ist)
        call z%set_comment('base comment', stat=ist)
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'make base archive')
    end subroutine make_base

    !> Entry names of an archive file, joined with ','.
    function names_of(path) result(s)
        character(len=*), intent(in) :: path  !! archive path
        character(len=:), allocatable :: s
        type(zip_archive) :: z
        type(zip_entry) :: e
        integer :: i, ist
        s = ''
        call z%open(path, stat=ist)
        if (ist /= ZIP_OK) then
            s = '<cannot open>'
            return
        end if
        do i = 1, z%count()
            call z%get_entry(i, e)
            if (i > 1) s = s//','
            s = s//e%name
        end do
        call z%close()
    end function names_of

    !> Open `path`, test every CRC and close.
    integer function test_file(path) result(ist)
        character(len=*), intent(in) :: path  !! archive path
        type(zip_archive) :: z
        call z%open(path, stat=ist)
        if (ist /= ZIP_OK) return
        call z%test(stat=ist)
        call z%close()
    end function test_file

    ! --- tests -----------------------------------------------------------------

    !> Entries added in mode 'a' follow the existing ones.
    subroutine test_append(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path, s
        integer(int8), allocatable :: b(:)
        integer :: ist
        path = scratch('m_append.zip')
        call make_base(path, error); if (allocated(error)) return
        call z%open(path, mode='a', stat=ist)
        call check(error, ist, ZIP_OK, 'open a'); if (allocated(error)) return
        call check(error, z%count(), 4, 'count'); if (allocated(error)) return
        call z%add_string('e.txt', 'epsilon', stat=ist)
        call check(error, ist, ZIP_OK, 'add'); if (allocated(error)) return
        call z%add_string('a.txt', 'again', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'duplicate of existing'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, no_leftovers(path), 'no temporary files'); if (allocated(error)) return
        call check(error, names_of(path), 'a.txt,b.txt,d/,d/c.txt,e.txt', 'names'); if (allocated(error)) return
        call check(error, test_file(path), ZIP_OK, 'test()'); if (allocated(error)) return
        call z%open(path)
        call check(error, z%get_comment(), 'base comment', 'comment kept'); if (allocated(error)) return
        call z%extract('e.txt', to_string=s)
        call check(error, s, 'epsilon', 'new entry'); if (allocated(error)) return
        call z%extract('b.txt', to_bytes=b)
        call check(error, all(b == big_data()), 'old entry'); if (allocated(error)) return
        call z%close()
    end subroutine test_append

    !> Entries can be added to an archive opened in mode 'a' with no entries
    !> (its record array starts with size 0 and must still grow).
    subroutine test_append_to_empty(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path, s
        character(len=16) :: name
        integer :: i, ist
        path = scratch('m_append_empty.zip')
        call zip_make_dirs(scratch(''), ist)
        call z%open(path, mode='w', stat=ist)
        call check(error, ist, ZIP_OK, 'open w'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close empty'); if (allocated(error)) return
        call z%open(path, mode='a', stat=ist)
        call check(error, ist, ZIP_OK, 'open a'); if (allocated(error)) return
        call check(error, z%count(), 0, 'count before'); if (allocated(error)) return
        do i = 1, 40   ! past the first few growth steps
            write(name, '(a,i0,a)') 'f', i, '.txt'
            call z%add_string(trim(name), trim(name), stat=ist)
            call check(error, ist, ZIP_OK, 'add '//trim(name)); if (allocated(error)) return
        end do
        call check(error, z%count(), 40, 'count after'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, no_leftovers(path), 'no temporary files'); if (allocated(error)) return
        call check(error, test_file(path), ZIP_OK, 'test()'); if (allocated(error)) return
        call z%open(path)
        call check(error, z%count(), 40, 'count reopened'); if (allocated(error)) return
        call z%extract('f40.txt', to_string=s)
        call check(error, s, 'f40.txt', 'last entry'); if (allocated(error)) return
        call z%close()
    end subroutine test_append_to_empty

    !> Removing entries.
    subroutine test_remove(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path, s
        integer :: ist
        path = scratch('m_remove.zip')
        call make_base(path, error); if (allocated(error)) return
        call z%open(path, mode='a')
        call z%remove('b.txt', stat=ist)
        call check(error, ist, ZIP_OK, 'remove'); if (allocated(error)) return
        call check(error, z%count(), 3, 'count after remove'); if (allocated(error)) return
        call check(error, .not. z%has_entry('b.txt'), 'gone at once'); if (allocated(error)) return
        call check(error, z%find('d/c.txt'), 3, 'indices shift'); if (allocated(error)) return
        call z%remove('b.txt', stat=ist)
        call check(error, ist, ZIP_ERR_NOT_FOUND, 'remove twice'); if (allocated(error)) return
        call z%extract('d/c.txt', to_string=s, stat=ist)
        call check(error, ist == ZIP_OK .and. s == 'gamma', 'extract after remove'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, names_of(path), 'a.txt,d/,d/c.txt', 'names'); if (allocated(error)) return
        call check(error, test_file(path), ZIP_OK, 'test()'); if (allocated(error)) return
    end subroutine test_remove

    !> Renaming entries.
    subroutine test_rename(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path, s
        type(zip_entry) :: e
        integer :: ist
        path = scratch('m_rename.zip')
        call make_base(path, error); if (allocated(error)) return
        call z%open(path, mode='a')
        call z%rename('a.txt', 'x\renamed.txt', stat=ist)
        call check(error, ist, ZIP_OK, 'rename'); if (allocated(error)) return
        call check(error, z%find('x/renamed.txt'), 1, 'new name, same index'); if (allocated(error)) return
        call check(error, .not. z%has_entry('a.txt'), 'old name gone'); if (allocated(error)) return
        call z%extract('x/renamed.txt', to_string=s, stat=ist)
        call check(error, ist == ZIP_OK .and. s == 'alpha', 'extract before commit'); if (allocated(error)) return
        call z%rename('d/', 'e', stat=ist)
        call check(error, ist, ZIP_OK, 'rename dir'); if (allocated(error)) return
        call check(error, z%has_entry('e/'), 'dir keeps slash'); if (allocated(error)) return
        call z%rename('b.txt', 'd/c.txt', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'to existing name'); if (allocated(error)) return
        call z%rename('b.txt', 'b.txt', stat=ist)
        call check(error, ist, ZIP_OK, 'to same name'); if (allocated(error)) return
        call z%rename('b.txt', '../b.txt', stat=ist)
        call check(error, ist, ZIP_ERR_UNSAFE_PATH, 'unsafe'); if (allocated(error)) return
        call z%rename('nope.txt', 'n.txt', stat=ist)
        call check(error, ist, ZIP_ERR_NOT_FOUND, 'missing'); if (allocated(error)) return
        call z%rename('b.txt', 'b'//char(195)//char(169)//'.txt', stat=ist)
        call check(error, ist, ZIP_OK, 'non-ASCII name'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, names_of(path), 'x/renamed.txt,b'//char(195)//char(169)//'.txt,e/,d/c.txt', 'names')
        if (allocated(error)) return
        call check(error, test_file(path), ZIP_OK, 'test()'); if (allocated(error)) return
        call z%open(path)
        call z%get_entry(2, e)
        call check(error, e%is_utf8, 'UTF-8 flag set'); if (allocated(error)) return
        call z%close()
    end subroutine test_rename

    !> extract(..., remove=.true.)
    subroutine test_extract_remove(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path, s
        integer :: ist
        path = scratch('m_xremove.zip')
        call make_base(path, error); if (allocated(error)) return
        call z%open(path, mode='a')
        call z%extract('a.txt', to_string=s, remove=.true., stat=ist)
        call check(error, ist == ZIP_OK .and. s == 'alpha', 'extract'); if (allocated(error)) return
        call check(error, .not. z%has_entry('a.txt'), 'removed'); if (allocated(error)) return
        call z%extract(1, to_file=scratch('m_xremove_b.bin'), remove=.true., stat=ist)
        call check(error, ist, ZIP_OK, 'extract by index'); if (allocated(error)) return
        call check(error, z%count(), 2, 'count'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, names_of(path), 'd/,d/c.txt', 'names'); if (allocated(error)) return
        call check(error, all(read_file_bytes(scratch('m_xremove_b.bin')) == big_data()), 'file written')
        if (allocated(error)) return

        call z%open(path)
        call z%extract('d/c.txt', to_string=s, remove=.true., stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'remove in mode r'); if (allocated(error)) return
        call check(error, .not. allocated(s), 'nothing extracted'); if (allocated(error)) return
        call z%close()
    end subroutine test_extract_remove

    !> extract_all(dir, remove=.true.) empties the archive.
    subroutine test_extract_all_remove(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path
        integer :: ist
        path = scratch('m_xall.zip')
        call make_base(path, error); if (allocated(error)) return
        call z%open(path, mode='a')
        call z%extract_all(scratch('m_xall_out'), remove=.true., stat=ist)
        call check(error, ist, ZIP_OK, 'extract_all'); if (allocated(error)) return
        call check(error, z%count(), 0, 'empty'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, size(read_file_bytes(path)), 22 + 12, 'just an end record and comment')
        if (allocated(error)) return
        call check(error, names_of(path), '', 'no entries'); if (allocated(error)) return
        call check(error, all(read_file_bytes(scratch('m_xall_out/b.txt')) == big_data()), 'extracted')
    end subroutine test_extract_all_remove

    !> An entry whose extraction fails stays in the archive.
    subroutine test_failed_extract_keeps(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path, s
        integer :: ist
        path = copy_fixture('bad/bad_crc.zip', 'm_badcrc.zip')
        call z%open(path, mode='a')
        call z%extract('hello.txt', to_string=s, remove=.true., stat=ist)
        call check(error, ist, ZIP_ERR_CRC, 'bad entry'); if (allocated(error)) return
        call check(error, z%has_entry('hello.txt'), 'still there'); if (allocated(error)) return
        call z%extract_all(scratch('m_badcrc_out'), remove=.true., stat=ist)
        call check(error, ist, ZIP_ERR_CRC, 'extract_all'); if (allocated(error)) return
        call check(error, z%count(), 2, 'nothing removed'); if (allocated(error)) return
        call z%extract('dir/binary.bin', to_string=s, remove=.true., stat=ist)
        call check(error, ist, ZIP_OK, 'good entry'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, names_of(path), 'hello.txt', 'bad entry kept, raw'); if (allocated(error)) return
        call check(error, test_file(path), ZIP_ERR_CRC, 'still bad (copied unchanged)')
    end subroutine test_failed_extract_keeps

    !> Entries added in this session can be read, renamed and removed before commit.
    subroutine test_staged(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path, s
        integer :: ist
        path = scratch('m_staged.zip')
        call make_base(path, error); if (allocated(error)) return
        call z%open(path, mode='a')
        call z%add_string('n1.txt', 'new one', stat=ist)
        call z%add_bytes('n2.bin', big_data(), level=9, stat=ist)
        call z%add_string('n3.txt', 'new three', stat=ist)
        call check(error, ist, ZIP_OK, 'adds'); if (allocated(error)) return
        call z%extract('n2.bin', to_string=s, stat=ist)
        call check(error, ist, ZIP_OK, 'extract staged'); if (allocated(error)) return
        call z%test(stat=ist)
        call check(error, ist, ZIP_OK, 'test staged and original'); if (allocated(error)) return
        call z%rename('n1.txt', 'renamed1.txt', stat=ist)
        call check(error, ist, ZIP_OK, 'rename staged'); if (allocated(error)) return
        call z%remove('n3.txt', stat=ist)
        call check(error, ist, ZIP_OK, 'remove staged'); if (allocated(error)) return
        call z%remove('a.txt', stat=ist)
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, names_of(path), 'b.txt,d/,d/c.txt,renamed1.txt,n2.bin', 'names'); if (allocated(error)) return
        call check(error, test_file(path), ZIP_OK, 'test()'); if (allocated(error)) return
        call z%open(path)
        call z%extract('renamed1.txt', to_string=s)
        call check(error, s, 'new one', 'renamed staged contents'); if (allocated(error)) return
        call z%close()
    end subroutine test_staged

    !> commit() writes the file and keeps the archive open for more edits.
    subroutine test_commit(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path
        integer :: ist
        path = scratch('m_commit.zip')
        call make_base(path, error); if (allocated(error)) return
        call z%open(path, mode='a')
        call z%remove('a.txt')
        call z%add_string('f.txt', 'phi')
        call z%commit(stat=ist)
        call check(error, ist, ZIP_OK, 'commit'); if (allocated(error)) return
        call check(error, z%is_open(), 'still open'); if (allocated(error)) return
        call check(error, no_leftovers(path), 'no temporary files'); if (allocated(error)) return
        call check(error, names_of(path), 'b.txt,d/,d/c.txt,f.txt', 'file after commit'); if (allocated(error)) return
        call z%add_string('g.txt', 'gee', stat=ist)
        call check(error, ist, ZIP_OK, 'add after commit'); if (allocated(error)) return
        call z%rename('f.txt', 'f2.txt', stat=ist)
        call check(error, ist, ZIP_OK, 'rename after commit'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, names_of(path), 'b.txt,d/,d/c.txt,f2.txt,g.txt', 'file after close'); if (allocated(error)) return
        call check(error, test_file(path), ZIP_OK, 'test()'); if (allocated(error)) return

        call z%open(path, mode='w')
        call z%add_string('only.txt', 'w mode')
        call z%commit(stat=ist)
        call check(error, ist, ZIP_OK, 'commit in mode w'); if (allocated(error)) return
        call z%add_string('second.txt', 'now a')
        call z%close(stat=ist)
        call check(error, names_of(path), 'only.txt,second.txt', 'w then a'); if (allocated(error)) return
    end subroutine test_commit

    !> Archives from other tools keep their entry comments, CP437 names and
    !> data (descriptor entries get plain local headers).
    subroutine test_foreign(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=18), parameter :: names(5) = [character(len=18) :: 'comments.zip', 'descriptor.zip', &
                                                      'cp437.zip', 'zip64.zip', 'levels.zip']
        type(zip_archive) :: z, ref
        type(zip_entry) :: e, eref
        character(len=:), allocatable :: path, s, sref
        integer :: k, i, ist
        do k = 1, size(names)
            path = copy_fixture(trim(names(k)), 'm_foreign.zip')
            call z%open(path, mode='a', stat=ist)
            call check(error, ist, ZIP_OK, trim(names(k))//': open'); if (allocated(error)) return
            call z%add_string('added.txt', 'added', stat=ist)
            call check(error, ist, ZIP_OK, trim(names(k))//': add'); if (allocated(error)) return
            call z%close(stat=ist)
            call check(error, ist, ZIP_OK, trim(names(k))//': close'); if (allocated(error)) return
            call check(error, test_file(path), ZIP_OK, trim(names(k))//': test()'); if (allocated(error)) return

            call z%open(path)
            call ref%open(fixture(trim(names(k))))
            call check(error, z%count(), ref%count() + 1, trim(names(k))//': count'); if (allocated(error)) return
            call check(error, z%get_comment(), ref%get_comment(), trim(names(k))//': comment')
            if (allocated(error)) return
            do i = 1, ref%count()
                call z%get_entry(i, e)
                call ref%get_entry(i, eref)
                call check(error, e%name == eref%name .and. e%comment == eref%comment .and. e%crc == eref%crc &
                           .and. e%compressed_size == eref%compressed_size .and. e%method == eref%method, &
                           trim(names(k))//': entry '//eref%name)
                if (allocated(error)) return
                call z%extract(i, to_string=s)
                call ref%extract(i, to_string=sref)
                call check(error, s == sref .and. len(s) == len(sref), trim(names(k))//': data of '//eref%name)
                if (allocated(error)) return
            end do
            call z%close()
            call ref%close()
        end do
    end subroutine test_foreign

    !> Opening in mode 'a' and closing without edits leaves the file alone.
    subroutine test_no_edits(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path
        integer(int8), allocatable :: before(:)
        integer :: ist
        path = copy_fixture('descriptor.zip', 'm_noedit.zip')
        before = read_file_bytes(path)
        call z%open(path, mode='a')
        call z%test(stat=ist)
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, same(read_file_bytes(path), before), 'unchanged'); if (allocated(error)) return
    end subroutine test_no_edits

    !> close(discard=.true.) drops the edits and the staging file.
    subroutine test_discard(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path
        integer(int8), allocatable :: before(:)
        integer :: ist
        path = scratch('m_discard.zip')
        call make_base(path, error); if (allocated(error)) return
        before = read_file_bytes(path)
        call z%open(path, mode='a')
        call z%add_string('x.txt', 'x')
        call z%remove('a.txt')
        call z%close(discard=.true., stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, same(read_file_bytes(path), before), 'unchanged'); if (allocated(error)) return
        call check(error, no_leftovers(path), 'no temporary files'); if (allocated(error)) return
    end subroutine test_discard

    !> Simulated failure part-way through the rewrite: an entry whose local
    !> header is damaged cannot be copied. The original must be untouched.
    subroutine test_failure_bad_entry(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path
        integer(int8), allocatable :: before(:)
        integer :: ist
        path = copy_fixture('bad/bad_local_signature.zip', 'm_fail.zip')
        before = read_file_bytes(path)
        call z%open(path, mode='a', stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return
        call z%add_string('new.txt', 'new')
        call z%commit(stat=ist)
        call check(error, ist, ZIP_ERR_FORMAT, 'commit fails'); if (allocated(error)) return
        call check(error, z%is_open(), 'still open after failed commit'); if (allocated(error)) return
        call check(error, z%has_entry('new.txt'), 'edits still pending'); if (allocated(error)) return
        call check(error, same(read_file_bytes(path), before), 'unchanged after commit'); if (allocated(error)) return
        call z%close(stat=ist)
        call check(error, ist, ZIP_ERR_FORMAT, 'close fails'); if (allocated(error)) return
        call check(error, .not. z%is_open(), 'closed after failed close'); if (allocated(error)) return
        call check(error, same(read_file_bytes(path), before), 'unchanged after close'); if (allocated(error)) return
        call check(error, no_leftovers(path), 'no temporary files'); if (allocated(error)) return
    end subroutine test_failure_bad_entry

    !> Simulated failure: the new file cannot be created (a directory is in
    !> the way). The original must be untouched. The directory cannot be
    !> removed in standard Fortran, so it stays; the archive is made under
    !> another name and copied.
    subroutine test_failure_cannot_create(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path
        integer(int8), allocatable :: before(:)
        integer :: ist
        path = scratch('m_blocked.zip')
        call make_base(scratch('m_blocked_src.zip'), error); if (allocated(error)) return
        call write_file_bytes(path, read_file_bytes(scratch('m_blocked_src.zip')))
        call zip_make_dir(path//'.zip-fortran-tmp', ist)
        before = read_file_bytes(path)
        call z%open(path, mode='a')
        call z%remove('a.txt')
        call z%close(stat=ist)
        call check(error, ist, ZIP_ERR_IO, 'close fails'); if (allocated(error)) return
        call check(error, same(read_file_bytes(path), before), 'unchanged'); if (allocated(error)) return
        call check(error, names_of(path), 'a.txt,b.txt,d/,d/c.txt', 'still readable'); if (allocated(error)) return
    end subroutine test_failure_cannot_create

    !> Mode 'a' on a missing file creates a new archive.
    subroutine test_append_creates(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path
        integer :: ist
        call zip_make_dirs(scratch(''), ist)
        path = scratch('m_created.zip')
        call zip_delete_file(path, ist)
        call z%open(path, mode='a', stat=ist)
        call check(error, ist, ZIP_OK, 'open'); if (allocated(error)) return
        call z%add_string('a.txt', 'a')
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        call check(error, names_of(path), 'a.txt', 'names')
    end subroutine test_append_creates

    !> remove, rename and remove= need mode 'a'.
    subroutine test_wrong_mode(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        integer :: ist
        call z%remove('a.txt', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'closed'); if (allocated(error)) return
        call z%open(fixture('stored.zip'))
        call z%remove('hello.txt', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'remove in r'); if (allocated(error)) return
        call z%rename('hello.txt', 'x.txt', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'rename in r'); if (allocated(error)) return
        call z%commit(stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'commit in r'); if (allocated(error)) return
        call z%extract_all(scratch('m_wrong'), remove=.true., stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'extract_all remove in r'); if (allocated(error)) return
        call z%close()
        call z%open(scratch('m_wrong.zip'), mode='w')
        call z%add_string('a.txt', 'a')
        call z%remove('a.txt', stat=ist)
        call check(error, ist, ZIP_ERR_ARGUMENT, 'remove in w'); if (allocated(error)) return
        call z%close(discard=.true.)
    end subroutine test_wrong_mode

    !> force_zip64 applies to the rewritten archive.
    subroutine test_force_zip64(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        type(zip_archive) :: z
        character(len=:), allocatable :: path
        integer(int8), allocatable :: b(:)
        integer :: ist, i, n
        path = scratch('m_zip64.zip')
        call make_base(path, error); if (allocated(error)) return
        call z%open(path, mode='a', force_zip64=.true.)
        call z%remove('a.txt')
        call z%close(stat=ist)
        call check(error, ist, ZIP_OK, 'close'); if (allocated(error)) return
        b = read_file_bytes(path)
        n = 0
        do i = 1, size(b) - 3
            if (all(b(i:i+3) == [80_int8, 75_int8, 6_int8, 6_int8])) n = n + 1
        end do
        call check(error, n, 1, 'ZIP64 end record'); if (allocated(error)) return
        call check(error, test_file(path), ZIP_OK, 'test()')
    end subroutine test_force_zip64

    !> Same length and bytes.
    pure logical function same(a, b)
        integer(int8), intent(in) :: a(:)  !! first array
        integer(int8), intent(in) :: b(:)  !! second array
        same = size(a) == size(b)
        if (same) same = all(a == b)
    end function same

end module test_modify
