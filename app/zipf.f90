!> zipf: command-line front end for zip-fortran.
!>
!>     zipf l ARCHIVE                     list entries
!>     zipf t ARCHIVE                     test every entry's CRC
!>     zipf x ARCHIVE [-d DIR] [NAME...]  extract everything, or the named entries, under DIR
!>     zipf p ARCHIVE NAME                print an entry to standard output
!>     zipf c ARCHIVE [OPTIONS] FILE...   create ARCHIVE (replacing it) from files
!>     zipf a ARCHIVE [OPTIONS] FILE...   add files to ARCHIVE (created if missing)
!>     zipf d ARCHIVE NAME...             delete entries
!>     zipf r ARCHIVE OLD NEW             rename an entry
!>
!> Options of c and a: -0 .. -9 set the deflate level (default 6; -0
!> stores); --zstd compresses with Zstandard instead, with levels -1 ..
!> -19 (default 3).
!>
!> Files are stored under their path as given, without any drive letter or
!> leading '/'. Directories cannot be added recursively: standard Fortran
!> cannot list a directory.
!>
!> Exit status: 0 on success, 1 if an operation failed, 2 for a usage error.
program zipf
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit, int64
    use zip_fortran
    implicit none

    !> One command-line operand (names may end with spaces, so no fixed length).
    type :: operand
        character(len=:), allocatable :: s  !! the operand
    end type operand

    character(len=:), allocatable :: cmd, archive, dir, errmsg
    type(operand), allocatable :: args(:)    ! operands after the archive, options removed
    type(zip_archive) :: z
    integer :: level, method, ist, nargs    ! level -1: the method's default

    call parse()
    select case (cmd)
    case ('l', 'list')
        call list()
    case ('t', 'test')
        call open_archive('r')
        call z%test(stat=ist, errmsg=errmsg)
        call check('test')
        write(output_unit, '(a,i0,a)') 'OK: ', z%count(), ' entries tested'
        call z%close()
    case ('x', 'extract')
        call extract()
    case ('p', 'print')
        call print_entry()
    case ('c', 'create')
        call add('w')
    case ('a', 'add')
        call add('a')
    case ('d', 'delete')
        call delete()
    case ('r', 'rename')
        call rename()
    case default
        call usage('unknown command "'//cmd//'"')
    end select

contains

    !> Read the command line into cmd, archive, dir, level, method and args.
    subroutine parse()
        character(len=:), allocatable :: a
        integer :: i, n
        n = command_argument_count()
        level = -1
        method = zip_method_deflated
        dir = '.'
        nargs = 0
        allocate(args(max(n, 1)))
        if (n >= 1) then
            a = argument(1)
            if (a == '-h' .or. a == '--help') call usage('')
            if (a == '-V' .or. a == '--version') then
                write(output_unit, '(a)') 'zipf (zip-fortran '//zip_fortran_version//')'
                stop
            end if
        end if
        if (n < 2) call usage('missing command or archive')
        cmd = argument(1)
        archive = argument(2)
        i = 3
        do while (i <= n)
            a = argument(i)
            if (a == '-d') then
                if (i == n) call usage('-d needs a directory')
                dir = argument(i + 1)
                i = i + 2
                cycle
            end if
            if (a == '--zstd') then
                method = zip_method_zstd
                i = i + 1
                cycle
            end if
            if (len(a) == 2 .or. len(a) == 3) then
                if (a(1:1) == '-' .and. verify(a(2:), '0123456789') == 0) then
                    read(a(2:), *) level
                    i = i + 1
                    cycle
                end if
            end if
            if (a == '--') then
                i = i + 1
                exit
            end if
            nargs = nargs + 1
            args(nargs)%s = a
            i = i + 1
        end do
        do while (i <= n)
            nargs = nargs + 1
            args(nargs)%s = argument(i)
            i = i + 1
        end do
    end subroutine parse

    !> Command-line argument i.
    function argument(i) result(a)
        integer, intent(in) :: i  !! argument number
        character(len=:), allocatable :: a
        integer :: n
        call get_command_argument(i, length=n)
        allocate(character(len=n) :: a)
        call get_command_argument(i, a)
    end function argument

    !> Print usage (with an error message, unless empty) and stop.
    subroutine usage(msg)
        character(len=*), intent(in) :: msg  !! what was wrong, or '' for --help
        integer :: u
        u = output_unit
        if (len(msg) > 0) then
            u = error_unit
            write(u, '(a)') 'zipf: '//msg
        end if
        write(u, '(a)') 'usage: zipf l ARCHIVE                     list entries', &
                        '       zipf t ARCHIVE                     test every entry', &
                        '       zipf x ARCHIVE [-d DIR] [NAME...]  extract (all, or the named entries)', &
                        '       zipf p ARCHIVE NAME                print an entry to standard output', &
                        '       zipf c ARCHIVE [OPTIONS] FILE...   create ARCHIVE from files', &
                        '       zipf a ARCHIVE [OPTIONS] FILE...   add files to ARCHIVE', &
                        '       zipf d ARCHIVE NAME...             delete entries', &
                        '       zipf r ARCHIVE OLD NEW             rename an entry', &
                        '       zipf --version', &
                        'options of c and a: -0 .. -9  deflate level (default 6, -0 stores)', &
                        '                    --zstd    use Zstandard, levels -1 .. -19 (default 3)'
        if (len(msg) > 0) stop 2, quiet=.true.
        stop
    end subroutine usage

    !> Stop with status 1 if the last operation failed.
    subroutine check(what)
        character(len=*), intent(in) :: what  !! what was being done
        if (ist /= ZIP_OK) then
            write(error_unit, '(a)') 'zipf: '//what//': '//errmsg
            stop 1, quiet=.true.
        end if
    end subroutine check

    !> Open the archive in the given mode, or stop.
    subroutine open_archive(mode)
        character(len=*), intent(in) :: mode  !! 'r', 'w' or 'a'
        call z%open(archive, mode=mode, stat=ist, errmsg=errmsg)
        call check('cannot open '//archive)
    end subroutine open_archive

    !> zipf l: one line per entry, like `unzip -l`.
    subroutine list()
        type(zip_entry) :: e
        integer(int64) :: total, ctotal
        character(len=7) :: mname
        character(len=16) :: when
        integer :: i
        call open_archive('r')
        write(output_unit, '(a12,1x,a12,1x,a7,1x,a16,2x,a)') 'Length', 'Compressed', 'Method', 'Modified', 'Name'
        write(output_unit, '(a12,1x,a12,1x,a7,1x,a16,2x,a)') repeat('-', 12), repeat('-', 12), repeat('-', 7), &
                                                              repeat('-', 16), repeat('-', 4)
        total = 0
        ctotal = 0
        do i = 1, z%count()
            call z%get_entry(i, e)
            select case (e%method)
            case (zip_method_stored)
                mname = 'Stored'
            case (zip_method_deflated)
                mname = 'Deflate'
            case (zip_method_zstd)
                mname = 'Zstd'
            case default
                write(mname, '(a,i0)') 'M', e%method
            end select
            write(when, '(i4.4,"-",i2.2,"-",i2.2,1x,i2.2,":",i2.2)') e%mtime%year, e%mtime%month, e%mtime%day, &
                                                                      e%mtime%hour, e%mtime%minute
            write(output_unit, '(i12,1x,i12,1x,a7,1x,a16,2x,a)') e%size, e%compressed_size, mname, when, e%name
            total = total + e%size
            ctotal = ctotal + e%compressed_size
        end do
        write(output_unit, '(a12,1x,a12,26x,a)') repeat('-', 12), repeat('-', 12), repeat('-', 4)
        write(output_unit, '(i12,1x,i12,26x,i0,a)') total, ctotal, z%count(), ' entries'
        if (len(z%get_comment()) > 0) write(output_unit, '(a)') 'Comment: '//z%get_comment()
        call z%close()
    end subroutine list

    !> zipf x: extract everything, or the named entries, under dir.
    subroutine extract()
        integer :: i
        call open_archive('r')
        if (nargs == 0) then
            call z%extract_all(dir, stat=ist, errmsg=errmsg)
            call check('extract')
        else
            do i = 1, nargs
                call z%extract(args(i)%s, to_dir=dir, stat=ist, errmsg=errmsg)
                call check('extract '//args(i)%s)
            end do
        end if
        call z%close()
    end subroutine extract

    !> zipf p: write one entry's bytes to standard output.
    subroutine print_entry()
        character(len=:), allocatable :: text
        if (nargs /= 1) call usage('p needs exactly one entry name')
        call open_archive('r')
        call z%extract(args(1)%s, to_string=text, stat=ist, errmsg=errmsg)
        call check('extract '//args(1)%s)
        write(output_unit, '(a)', advance='no') text
        flush(output_unit)
        call z%close()
    end subroutine print_entry

    !> zipf c / zipf a: add files.
    subroutine add(mode)
        character(len=*), intent(in) :: mode  !! 'w' to create, 'a' to add
        integer :: i
        if (nargs == 0) call usage('no files to add')
        call open_archive(mode)
        do i = 1, nargs
            if (level >= 0) then
                call z%add_file(args(i)%s, level=level, method=method, stat=ist, errmsg=errmsg)
            else
                call z%add_file(args(i)%s, method=method, stat=ist, errmsg=errmsg)
            end if
            if (ist /= ZIP_OK) call z%close(discard=.true.)
            call check('add '//args(i)%s)
        end do
        call z%close(stat=ist, errmsg=errmsg)
        call check('write '//archive)
    end subroutine add

    !> zipf d: remove entries.
    subroutine delete()
        integer :: i
        if (nargs == 0) call usage('no entries to delete')
        call open_archive('a')
        do i = 1, nargs
            call z%remove(args(i)%s, stat=ist, errmsg=errmsg)
            if (ist /= ZIP_OK) call z%close(discard=.true.)
            call check('delete '//args(i)%s)
        end do
        call z%close(stat=ist, errmsg=errmsg)
        call check('write '//archive)
    end subroutine delete

    !> zipf r: rename one entry.
    subroutine rename()
        if (nargs /= 2) call usage('r needs OLD and NEW names')
        call open_archive('a')
        call z%rename(args(1)%s, args(2)%s, stat=ist, errmsg=errmsg)
        if (ist /= ZIP_OK) call z%close(discard=.true.)
        call check('rename')
        call z%close(stat=ist, errmsg=errmsg)
        call check('write '//archive)
    end subroutine rename

end program zipf
