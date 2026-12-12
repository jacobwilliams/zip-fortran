!> Writes one archive per compression level for the Python cross-check
!> (test/interop/check_interop.py, run with `pixi run -e py interop`).
!>
!> Usage: interop_write OUTDIR FILE...
!>        interop_write --large OUTDIR
!>        interop_write --modify ARCHIVE
!>
!> Creates OUTDIR/level0.zip .. OUTDIR/level9.zip, each holding every FILE
!> (named by its path) plus a directory, an empty file, a non-ASCII name
!> and an archive comment; OUTDIR/zstd1.zip, zstd3.zip, zstd9.zip and
!> zstd19.zip, the same compressed with Zstandard at those levels;
!> OUTDIR/zip64.zip, the same at deflate level 6 with ZIP64 records
!> forced; and OUTDIR/many.zip, with 70000 small entries.
!>
!> With --large, creates only OUTDIR/large.zip: a stored, a deflated and a
!> Zstandard entry of 4 GiB + 12345 bytes (zeros ending in 'x') and a small
!> entry after them, so sizes and offsets need ZIP64. Needs about 4.5 GB of
!> disk.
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
    integer :: level, i, ist
    character(len=16) :: zipname
    integer, parameter :: zstd_levels(4) = [1, 3, 9, 19]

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

    do level = 0, 9
        write(zipname, '(a,i0,a)') 'level', level, '.zip'
        call write_set(trim(zipname), level, zip_method_deflated, .false., 'level')
    end do
    do i = 1, size(zstd_levels)
        write(zipname, '(a,i0,a)') 'zstd', zstd_levels(i), '.zip'
        call write_set(trim(zipname), zstd_levels(i), zip_method_zstd, .false., 'zstd level')
    end do
    call write_set('zip64.zip', 6, zip_method_deflated, .true., 'level')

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

    !> Write OUTDIR/NAME: every FILE, a directory, an empty file and a
    !> non-ASCII name, with the comment 'zip-fortran interop, LABEL LEVEL'.
    subroutine write_set(name, lev, method, force64, label)
        character(len=*), intent(in) :: name  !! archive file name
        integer, intent(in) :: lev  !! compression level
        integer, intent(in) :: method  !! compression method
        logical, intent(in) :: force64  !! force ZIP64 records
        character(len=*), intent(in) :: label  !! comment text before the level
        character(len=8) :: num
        integer :: k
        call z%open(outdir//'/'//name, mode='w', force_zip64=force64, stat=ist, errmsg=errmsg)
        call check('open '//name)
        do k = 2, command_argument_count()
            call z%add_file(argument(k), level=lev, method=method, stat=ist, errmsg=errmsg)
            call check('add_file '//argument(k))
        end do
        call z%add_dir('extras', stat=ist, errmsg=errmsg)
        call check('add_dir')
        call z%add_string('extras/empty.txt', '', level=lev, method=method, stat=ist, errmsg=errmsg)
        call check('add_string empty')
        ! "naïve café.txt" in UTF-8
        call z%add_string('extras/na'//char(195)//char(175)//'ve caf'//char(195)//char(169)//'.txt', &
                          'unicode name'//achar(10), level=lev, method=method, stat=ist, errmsg=errmsg)
        call check('add_string utf8')
        write(num, '(i0)') lev
        call z%set_comment('zip-fortran interop, '//label//' '//trim(num), stat=ist, errmsg=errmsg)
        call check('set_comment')
        call z%close(stat=ist, errmsg=errmsg)
        call check('close '//name)
    end subroutine write_set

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
        call z%add_file(src, as='zstd.bin', level=1, method=zip_method_zstd, stat=ist, errmsg=errmsg)
        call check('add zstd')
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
