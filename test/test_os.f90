!> Tests for the operating-system layer. These exist mainly to prove that the
!> C bindings link and behave the same on Linux, macOS and Windows.
module test_os
    use testdrive, only: new_unittest, unittest_type, error_type, check
    use zip_os, only: zip_rename_file, zip_make_dir, zip_make_dirs, zip_delete_file, zip_file_exists
    implicit none
    private

    public :: collect_os_tests

    !> Scratch area, relative to the directory fpm runs tests from (gitignored).
    character(len=*), parameter :: tmp = 'build/tmp'

contains

    !> Collect the tests of the OS layer.
    subroutine collect_os_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)  !! the tests in this suite
        testsuite = [ &
            new_unittest('make-dir', test_make_dir), &
            new_unittest('make-dir-existing', test_make_dir_existing), &
            new_unittest('make-dirs-existing', test_make_dirs_existing), &
            new_unittest('make-dirs-absolute', test_make_dirs_absolute), &
            new_unittest('make-dir-over-file', test_make_dir_over_file), &
            new_unittest('delete-file', test_delete_file), &
            new_unittest('delete-missing-file', test_delete_missing), &
            new_unittest('rename-file', test_rename_file), &
            new_unittest('rename-missing-file', test_rename_missing) ]
    end subroutine collect_os_tests

    !> Create (or replace) a file containing `text`.
    subroutine write_file(path, text)
        character(len=*), intent(in) :: path  !! file to write
        character(len=*), intent(in) :: text  !! contents
        integer :: iunit
        open(newunit=iunit, file=path, status='replace', access='stream', form='unformatted', action='write')
        write(iunit) text
        close(iunit)
    end subroutine write_file

    !> Whole contents of a file, as a string.
    function read_file(path) result(text)
        character(len=*), intent(in) :: path  !! file to read
        character(len=:), allocatable :: text
        integer :: iunit, n
        open(newunit=iunit, file=path, status='old', access='stream', form='unformatted', action='read')
        inquire(unit=iunit, size=n)
        allocate(character(len=n) :: text)
        if (n > 0) read(iunit) text
        close(iunit)
    end function read_file

    !> Create the scratch directory used by the OS tests.
    subroutine setup(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer :: stat
        call zip_make_dirs(tmp, stat)
        call write_file(tmp//'/setup.txt', 'x')
        call check(error, zip_file_exists(tmp//'/setup.txt'), 'could not create scratch directory '//tmp)
    end subroutine setup

    !> A new directory can be created, and files created inside it.
    subroutine test_make_dir(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer :: stat
        call setup(error); if (allocated(error)) return
        ! stat is nonzero if newdir is left from an earlier run, so check
        ! that a file can be created inside it instead.
        call zip_make_dir(tmp//'/newdir', stat)
        call write_file(tmp//'/newdir/f.txt', 'x')
        call check(error, zip_file_exists(tmp//'/newdir/f.txt'), 'file not created in new dir')
        call zip_delete_file(tmp//'/newdir/f.txt', stat)
    end subroutine test_make_dir

    !> zip_make_dir reports mkdir's result, so a second call fails; the
    !> directory is still there and usable.
    subroutine test_make_dir_existing(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer :: stat
        call setup(error); if (allocated(error)) return
        call zip_make_dir(tmp//'/again', stat)
        call zip_make_dir(tmp//'/again', stat)
        call check(error, stat /= 0, 'mkdir of an existing directory reports failure'); if (allocated(error)) return
        call write_file(tmp//'/again/f.txt', 'x')
        call check(error, zip_file_exists(tmp//'/again/f.txt'), 'directory still usable')
        call zip_delete_file(tmp//'/again/f.txt', stat)
    end subroutine test_make_dir_existing

    !> zip_make_dirs on directories that already exist succeeds and writes
    !> nothing into them.
    subroutine test_make_dirs_existing(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer :: stat
        call setup(error); if (allocated(error)) return
        call zip_make_dirs(tmp//'/ro/x', stat)
        call zip_make_dirs(tmp//'/ro/x', stat)
        call check(error, stat, 0, 'existing directories'); if (allocated(error)) return
        call check(error, .not. zip_file_exists(tmp//'/ro/.zip_fortran_probe'), 'no probe file left')
    end subroutine test_make_dirs_existing

    !> Absolute paths work, although their first components (such as /Users
    !> or /home) exist and cannot be written to. Skipped where the current
    !> directory is not in PWD.
    subroutine test_make_dirs_absolute(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        character(len=4096) :: cwd
        integer :: n, stat
        call setup(error); if (allocated(error)) return
        call get_environment_variable('PWD', cwd, length=n, status=stat)
        if (stat /= 0 .or. n == 0 .or. cwd(1:1) /= '/') return
        call zip_make_dirs(cwd(1:n)//'/'//tmp//'/abs/a/b', stat)
        call check(error, stat, 0, 'make_dirs with an absolute path'); if (allocated(error)) return
        call write_file(tmp//'/abs/a/b/f.txt', 'x')
        call check(error, zip_file_exists(tmp//'/abs/a/b/f.txt'), 'file not created in new dir')
        call zip_delete_file(tmp//'/abs/a/b/f.txt', stat)
    end subroutine test_make_dirs_absolute

    !> A path that names an existing file is not a directory.
    subroutine test_make_dir_over_file(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer :: stat
        call setup(error); if (allocated(error)) return
        call write_file(tmp//'/plain.txt', 'x')
        call zip_make_dir(tmp//'/plain.txt', stat)
        call check(error, stat /= 0, 'a file is not a directory')
        call zip_delete_file(tmp//'/plain.txt', stat)
    end subroutine test_make_dir_over_file

    !> An existing file can be deleted.
    subroutine test_delete_file(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer :: stat
        call setup(error); if (allocated(error)) return
        call write_file(tmp//'/del.txt', 'delete me')
        call zip_delete_file(tmp//'/del.txt', stat)
        call check(error, stat, 0, 'delete failed'); if (allocated(error)) return
        call check(error, .not. zip_file_exists(tmp//'/del.txt'), 'file still exists after delete')
    end subroutine test_delete_file

    !> Deleting a missing file reports an error.
    subroutine test_delete_missing(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer :: stat
        call setup(error); if (allocated(error)) return
        call zip_delete_file(tmp//'/does-not-exist.txt', stat)
        call check(error, stat /= 0, 'deleting a missing file should report an error')
    end subroutine test_delete_missing

    !> Renaming a file moves its contents to the new name.
    subroutine test_rename_file(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer :: stat
        call setup(error); if (allocated(error)) return
        call zip_delete_file(tmp//'/b.txt', stat)   ! leftover from an earlier run
        call write_file(tmp//'/a.txt', 'hello')
        call zip_rename_file(tmp//'/a.txt', tmp//'/b.txt', stat)
        call check(error, stat, 0, 'rename failed'); if (allocated(error)) return
        call check(error, .not. zip_file_exists(tmp//'/a.txt'), 'source still exists'); if (allocated(error)) return
        call check(error, read_file(tmp//'/b.txt'), 'hello', 'renamed file has wrong contents')
        call zip_delete_file(tmp//'/b.txt', stat)
    end subroutine test_rename_file

    !> Renaming a missing file reports an error.
    subroutine test_rename_missing(error)
        type(error_type), allocatable, intent(out) :: error  !! set if the test fails
        integer :: stat
        call setup(error); if (allocated(error)) return
        call zip_rename_file(tmp//'/nope.txt', tmp//'/nope2.txt', stat)
        call check(error, stat /= 0, 'renaming a missing file should report an error')
    end subroutine test_rename_missing

end module test_os
