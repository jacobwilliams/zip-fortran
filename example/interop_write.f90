!> Writes one archive per compression level for the Python cross-check
!> (test/interop/check_interop.py, run with `pixi run -e py interop`).
!>
!> Usage: interop_write OUTDIR FILE...
!>
!> Creates OUTDIR/level0.zip .. OUTDIR/level9.zip, each holding every FILE
!> (named by its path) plus a directory, an empty file, a non-ASCII name
!> and an archive comment.
program interop_write
    use zip_fortran
    implicit none

    type(zip_archive) :: z
    character(len=:), allocatable :: outdir, errmsg
    integer :: level, i, ist
    character(len=16) :: zipname

    if (command_argument_count() < 1) then
        write(*, '(a)') 'usage: interop_write OUTDIR FILE...'
        error stop 2
    end if
    outdir = argument(1)

    do level = 0, 9
        write(zipname, '(a,i0,a)') 'level', level, '.zip'
        call z%open(outdir//'/'//trim(zipname), mode='w', stat=ist, errmsg=errmsg)
        call check('open')
        do i = 2, command_argument_count()
            call z%add_file(argument(i), level=level, stat=ist, errmsg=errmsg)
            call check('add_file '//argument(i))
        end do
        call z%add_dir('extras', stat=ist, errmsg=errmsg)
        call check('add_dir')
        call z%add_string('extras/empty.txt', '', level=level, stat=ist, errmsg=errmsg)
        call check('add_string empty')
        ! "naïve café.txt" in UTF-8
        call z%add_string('extras/na'//char(195)//char(175)//'ve caf'//char(195)//char(169)//'.txt', &
                          'unicode name'//achar(10), level=level, stat=ist, errmsg=errmsg)
        call check('add_string utf8')
        call z%set_comment('zip-fortran interop, level '//achar(48 + level), stat=ist, errmsg=errmsg)
        call check('set_comment')
        call z%close(stat=ist, errmsg=errmsg)
        call check('close')
    end do

contains

    !> Command-line argument i.
    function argument(i) result(a)
        integer, intent(in) :: i  !! argument number
        character(len=:), allocatable :: a
        integer :: n
        call get_command_argument(i, length=n)
        allocate(character(len=n) :: a)
        call get_command_argument(i, a)
    end function argument

    !> Stop with a message if the last call failed.
    subroutine check(what)
        character(len=*), intent(in) :: what  !! what was being done
        if (ist /= ZIP_OK) then
            write(*, '(a)') 'interop_write: '//what//': '//errmsg
            error stop 1
        end if
    end subroutine check

end program interop_write
