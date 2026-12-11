!> Tests for the operating-system layer. These exist mainly to prove that the
!> C bindings link and behave the same on Linux, macOS and Windows.
module test_os
    use testdrive, only: new_unittest, unittest_type, error_type, check
    use zip_os, only: zip_rename_file, zip_make_dir, zip_delete_file, zip_file_exists
    implicit none
    private

    public :: collect_os_tests

    !> Scratch area, relative to the directory fpm runs tests from (gitignored).
    character(len=*), parameter :: tmp = 'test/tmp'

contains

    subroutine collect_os_tests(testsuite)
        type(unittest_type), allocatable, intent(out) :: testsuite(:)
        testsuite = [ &
            new_unittest('make-dir', test_make_dir), &
            new_unittest('make-dir-existing', test_make_dir_existing), &
            new_unittest('delete-file', test_delete_file), &
            new_unittest('delete-missing-file', test_delete_missing), &
            new_unittest('rename-file', test_rename_file), &
            new_unittest('rename-missing-file', test_rename_missing) ]
    end subroutine collect_os_tests

    subroutine write_file(path, text)
        character(len=*), intent(in) :: path, text
        integer :: iunit
        open(newunit=iunit, file=path, status='replace', access='stream', form='unformatted', action='write')
        write(iunit) text
        close(iunit)
    end subroutine write_file

    function read_file(path) result(text)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: text
        integer :: iunit, n
        open(newunit=iunit, file=path, status='old', access='stream', form='unformatted', action='read')
        inquire(unit=iunit, size=n)
        allocate(character(len=n) :: text)
        if (n > 0) read(iunit) text
        close(iunit)
    end function read_file

    subroutine setup(error)
        type(error_type), allocatable, intent(out) :: error
        integer :: stat
        call zip_make_dir('test', stat)
        call zip_make_dir(tmp, stat)
        call check(error, stat, 0, 'could not create scratch directory '//tmp)
    end subroutine setup

    subroutine test_make_dir(error)
        type(error_type), allocatable, intent(out) :: error
        integer :: stat
        call setup(error); if (allocated(error)) return
        call zip_make_dir(tmp//'/newdir', stat)
        call check(error, stat, 0, 'mkdir failed'); if (allocated(error)) return
        ! A file can be created inside it:
        call write_file(tmp//'/newdir/f.txt', 'x')
        call check(error, zip_file_exists(tmp//'/newdir/f.txt'), 'file not created in new dir')
        call zip_delete_file(tmp//'/newdir/f.txt', stat)
    end subroutine test_make_dir

    subroutine test_make_dir_existing(error)
        type(error_type), allocatable, intent(out) :: error
        integer :: stat
        call setup(error); if (allocated(error)) return
        call zip_make_dir(tmp//'/again', stat)
        call zip_make_dir(tmp//'/again', stat)
        call check(error, stat, 0, 'mkdir on an existing directory should succeed')
    end subroutine test_make_dir_existing

    subroutine test_delete_file(error)
        type(error_type), allocatable, intent(out) :: error
        integer :: stat
        call setup(error); if (allocated(error)) return
        call write_file(tmp//'/del.txt', 'delete me')
        call zip_delete_file(tmp//'/del.txt', stat)
        call check(error, stat, 0, 'delete failed'); if (allocated(error)) return
        call check(error, .not. zip_file_exists(tmp//'/del.txt'), 'file still exists after delete')
    end subroutine test_delete_file

    subroutine test_delete_missing(error)
        type(error_type), allocatable, intent(out) :: error
        integer :: stat
        call setup(error); if (allocated(error)) return
        call zip_delete_file(tmp//'/does-not-exist.txt', stat)
        call check(error, stat /= 0, 'deleting a missing file should report an error')
    end subroutine test_delete_missing

    subroutine test_rename_file(error)
        type(error_type), allocatable, intent(out) :: error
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

    subroutine test_rename_missing(error)
        type(error_type), allocatable, intent(out) :: error
        integer :: stat
        call setup(error); if (allocated(error)) return
        call zip_rename_file(tmp//'/nope.txt', tmp//'/nope2.txt', stat)
        call check(error, stat /= 0, 'renaming a missing file should report an error')
    end subroutine test_rename_missing

end module test_os
