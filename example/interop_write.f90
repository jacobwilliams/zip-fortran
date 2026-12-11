!> Writes one archive per compression level for the Python cross-check
!> (test/interop/check_interop.py, run with `pixi run -e py interop`).
!>
!> Usage: interop_write OUTDIR FILE...
!>        interop_write --large OUTDIR
!>        interop_write --modify ARCHIVE
!>
!> Creates OUTDIR/level0.zip .. OUTDIR/level9.zip, each holding every FILE
!> (named by its path) plus a directory, an empty file, a non-ASCII name
!> and an archive comment; OUTDIR/zip64.zip, the same at level 6 with
!> ZIP64 records forced; and OUTDIR/many.zip, with 70000 small entries.
!>
!> With --large, creates only OUTDIR/large.zip: a stored and a deflated
!> entry of 4 GiB + 12345 bytes (zeros ending in 'x') and a small entry
!> after them, so sizes and offsets need ZIP64. Needs about 4.5 GB of disk.
!>
!> With --modify, edits ARCHIVE in place (mode 'a'): removes remove_me.txt,
!> renames rename_me.txt to renamed/done.txt, extracts and removes
!> extract_me.txt, and adds added.txt and the directory added_dir/.
program interop_write
    use, intrinsic :: iso_fortran_env, only: int64
    use zip_fortran
    implicit none

    type(zip_archive) :: z
    character(len=:), allocatable :: outdir, errmsg
    integer :: level, lev, i, ist
    character(len=16) :: zipname

    if (command_argument_count() < 1) then
        write(*, '(a)') 'usage: interop_write OUTDIR FILE... | interop_write --large OUTDIR'
        error stop 2
    end if
    if (argument(1) == '--large') then
        call write_large(argument(2))
        stop
    end if
    if (argument(1) == '--modify') then
        call modify(argument(2))
        stop
    end if
    outdir = argument(1)

    do level = 0, 10
        ! level 10 = the level 6 archive again, with ZIP64 forced
        lev = merge(6, level, level == 10)
        if (level == 10) then
            call z%open(outdir//'/zip64.zip', mode='w', force_zip64=.true., stat=ist, errmsg=errmsg)
        else
            write(zipname, '(a,i0,a)') 'level', level, '.zip'
            call z%open(outdir//'/'//trim(zipname), mode='w', stat=ist, errmsg=errmsg)
        end if
        call check('open')
        do i = 2, command_argument_count()
            call z%add_file(argument(i), level=lev, stat=ist, errmsg=errmsg)
            call check('add_file '//argument(i))
        end do
        call z%add_dir('extras', stat=ist, errmsg=errmsg)
        call check('add_dir')
        call z%add_string('extras/empty.txt', '', level=lev, stat=ist, errmsg=errmsg)
        call check('add_string empty')
        ! "naïve café.txt" in UTF-8
        call z%add_string('extras/na'//char(195)//char(175)//'ve caf'//char(195)//char(169)//'.txt', &
                          'unicode name'//achar(10), level=lev, stat=ist, errmsg=errmsg)
        call check('add_string utf8')
        call z%set_comment('zip-fortran interop, level '//achar(48 + lev), stat=ist, errmsg=errmsg)
        call check('set_comment')
        call z%close(stat=ist, errmsg=errmsg)
        call check('close')
    end do

    call z%open(outdir//'/many.zip', mode='w', stat=ist, errmsg=errmsg)
    call check('open many')
    do i = 1, 70000
        write(zipname, '(a,i0,a)') 'm/', i, '.txt'
        call z%add_string(trim(zipname), trim(zipname), stat=ist, errmsg=errmsg)
        call check('add many')
    end do
    call z%close(stat=ist, errmsg=errmsg)
    call check('close many')

contains

    !> Edit an archive written by another tool (see the program description).
    subroutine modify(path)
        character(len=*), intent(in) :: path  !! archive to edit in place
        character(len=:), allocatable :: text
        call z%open(path, mode='a', stat=ist, errmsg=errmsg)
        call check('open for modify')
        call z%remove('remove_me.txt', stat=ist, errmsg=errmsg)
        call check('remove')
        call z%rename('rename_me.txt', 'renamed/done.txt', stat=ist, errmsg=errmsg)
        call check('rename')
        call z%extract('extract_me.txt', to_string=text, remove=.true., stat=ist, errmsg=errmsg)
        call check('extract and remove')
        call z%add_string('added.txt', 'extracted: '//text, stat=ist, errmsg=errmsg)
        call check('add')
        call z%add_dir('added_dir', stat=ist, errmsg=errmsg)
        call check('add dir')
        call z%close(stat=ist, errmsg=errmsg)
        call check('close modified')
    end subroutine modify

    !> Write OUTDIR/large.zip (see the program description).
    subroutine write_large(dir)
        character(len=*), intent(in) :: dir  !! output directory
        integer(int64), parameter :: big = 4_int64 * 1024**3 + 12345
        character(len=:), allocatable :: src
        integer :: u
        src = dir//'/large_src.bin'
        open(newunit=u, file=src, status='replace', access='stream', form='unformatted', action='write')
        write(u, pos=big) 'x'     ! sparse where the file system allows
        close(u)
        call z%open(dir//'/large.zip', mode='w', stat=ist, errmsg=errmsg)
        call check('open large')
        call z%add_file(src, as='stored.bin', level=0, stat=ist, errmsg=errmsg)
        call check('add stored')
        call z%add_file(src, as='deflated.bin', level=1, stat=ist, errmsg=errmsg)
        call check('add deflated')
        call z%add_string('after.txt', 'after'//achar(10), stat=ist, errmsg=errmsg)
        call check('add after')
        call z%close(stat=ist, errmsg=errmsg)
        call check('close large')
        open(newunit=u, file=src, status='old')
        close(u, status='delete')
    end subroutine write_large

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
