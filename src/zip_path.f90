!> Entry names: character sets and safe extraction paths.
!>
!> Names inside an archive are '/'-separated. Names not flagged as UTF-8 are,
!> by the specification, in IBM code page 437; they are converted to UTF-8 so
!> that callers always see UTF-8.
!>
!> Before an entry is written to disk its name is checked: absolute paths,
!> drive letters, '..' components, control characters and ':' are rejected,
!> and '\' is treated as a separator. The rules are the same on every
!> platform, so an archive extracts identically everywhere.
module zip_path
    use zip_kinds, only: int32
    use zip_errors, only: zip_error, ZIP_ERR_UNSAFE_PATH
    implicit none
    private

    public :: cp437_to_utf8
    public :: safe_entry_path
    public :: join_path
    public :: parent_dir

    !> Unicode code points of CP437 bytes 128..255.
    integer(int32), parameter :: cp437_high(128:255) = [ &
        int(z'00C7'), int(z'00FC'), int(z'00E9'), int(z'00E2'), int(z'00E4'), int(z'00E0'), int(z'00E5'), int(z'00E7'), &
        int(z'00EA'), int(z'00EB'), int(z'00E8'), int(z'00EF'), int(z'00EE'), int(z'00EC'), int(z'00C4'), int(z'00C5'), &
        int(z'00C9'), int(z'00E6'), int(z'00C6'), int(z'00F4'), int(z'00F6'), int(z'00F2'), int(z'00FB'), int(z'00F9'), &
        int(z'00FF'), int(z'00D6'), int(z'00DC'), int(z'00A2'), int(z'00A3'), int(z'00A5'), int(z'20A7'), int(z'0192'), &
        int(z'00E1'), int(z'00ED'), int(z'00F3'), int(z'00FA'), int(z'00F1'), int(z'00D1'), int(z'00AA'), int(z'00BA'), &
        int(z'00BF'), int(z'2310'), int(z'00AC'), int(z'00BD'), int(z'00BC'), int(z'00A1'), int(z'00AB'), int(z'00BB'), &
        int(z'2591'), int(z'2592'), int(z'2593'), int(z'2502'), int(z'2524'), int(z'2561'), int(z'2562'), int(z'2556'), &
        int(z'2555'), int(z'2563'), int(z'2551'), int(z'2557'), int(z'255D'), int(z'255C'), int(z'255B'), int(z'2510'), &
        int(z'2514'), int(z'2534'), int(z'252C'), int(z'251C'), int(z'2500'), int(z'253C'), int(z'255E'), int(z'255F'), &
        int(z'255A'), int(z'2554'), int(z'2569'), int(z'2566'), int(z'2560'), int(z'2550'), int(z'256C'), int(z'2567'), &
        int(z'2568'), int(z'2564'), int(z'2565'), int(z'2559'), int(z'2558'), int(z'2552'), int(z'2553'), int(z'256B'), &
        int(z'256A'), int(z'2518'), int(z'250C'), int(z'2588'), int(z'2584'), int(z'258C'), int(z'2590'), int(z'2580'), &
        int(z'03B1'), int(z'00DF'), int(z'0393'), int(z'03C0'), int(z'03A3'), int(z'03C3'), int(z'00B5'), int(z'03C4'), &
        int(z'03A6'), int(z'0398'), int(z'03A9'), int(z'03B4'), int(z'221E'), int(z'03C6'), int(z'03B5'), int(z'2229'), &
        int(z'2261'), int(z'00B1'), int(z'2265'), int(z'2264'), int(z'2320'), int(z'2321'), int(z'00F7'), int(z'2248'), &
        int(z'00B0'), int(z'2219'), int(z'00B7'), int(z'221A'), int(z'207F'), int(z'00B2'), int(z'25A0'), int(z'00A0') ]

contains

    !> Convert a CP437 name to UTF-8. Bytes below 128 are unchanged.
    pure function cp437_to_utf8(s) result(u)
        character(len=*), intent(in) :: s  !! name in code page 437
        character(len=:), allocatable :: u
        integer :: i, c, cp, n
        character(len=3*len(s)) :: buf
        n = 0
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c < 128) then
                n = n + 1
                buf(n:n) = s(i:i)
                cycle
            end if
            cp = cp437_high(c)
            if (cp < int(z'800')) then
                buf(n+1:n+2) = achar(ior(192, shiftr(cp, 6))) // achar(ior(128, iand(cp, 63)))
                n = n + 2
            else
                buf(n+1:n+3) = achar(ior(224, shiftr(cp, 12))) // achar(ior(128, iand(shiftr(cp, 6), 63))) &
                               // achar(ior(128, iand(cp, 63)))
                n = n + 3
            end if
        end do
        u = buf(1:n)
    end function cp437_to_utf8

    !> Check an entry name and turn it into a relative '/'-separated path.
    !>
    !> '\' counts as a separator; empty and '.' components are dropped. The
    !> name is rejected (ZIP_ERR_UNSAFE_PATH) if it is absolute, starts with
    !> a drive letter, has a '..' component, or contains a control character
    !> or ':'. The result is '' for a name such as './' that names nothing.
    subroutine safe_entry_path(name, path, err)
        character(len=*), intent(in) :: name  !! entry name from the archive
        character(len=:), allocatable, intent(out) :: path  !! safe relative path (no trailing '/')
        type(zip_error), intent(inout) :: err  !! set if the name is unsafe
        integer :: i, start, c
        character(len=:), allocatable :: comp

        path = ''
        if (len(name) == 0) then
            call err%set(ZIP_ERR_UNSAFE_PATH, 'empty entry name')
            return
        end if
        if (name(1:1) == '/' .or. name(1:1) == '\') then
            call err%set(ZIP_ERR_UNSAFE_PATH, 'absolute path: "'//name//'"')
            return
        end if
        do i = 1, len(name)
            c = iachar(name(i:i))
            if (c < 32 .or. c == 127 .or. name(i:i) == ':') then
                call err%set(ZIP_ERR_UNSAFE_PATH, 'drive letter or forbidden character in "'//printable(name)//'"')
                return
            end if
        end do
        start = 1
        do i = 1, len(name) + 1
            if (i <= len(name)) then
                if (name(i:i) /= '/' .and. name(i:i) /= '\') cycle
            end if
            comp = name(start:i-1)
            start = i + 1
            if (len(comp) == 0 .or. comp == '.') cycle
            if (comp == '..') then
                call err%set(ZIP_ERR_UNSAFE_PATH, 'path goes up a directory: "'//name//'"')
                path = ''
                return
            end if
            if (len(path) == 0) then
                path = comp
            else
                path = path//'/'//comp
            end if
        end do
    end subroutine safe_entry_path

    !> `dir` and `rel` joined with '/' ('' dir means the current directory).
    pure function join_path(dir, rel) result(path)
        character(len=*), intent(in) :: dir  !! directory (may end with '/' or '\')
        character(len=*), intent(in) :: rel  !! relative path inside it
        character(len=:), allocatable :: path
        if (len(dir) == 0) then
            path = rel
        else if (dir(len(dir):len(dir)) == '/' .or. dir(len(dir):len(dir)) == '\') then
            path = dir//rel
        else
            path = dir//'/'//rel
        end if
    end function join_path

    !> Everything before the last '/' or '\' of `path` ('' if there is none).
    pure function parent_dir(path) result(dir)
        character(len=*), intent(in) :: path  !! a file path
        character(len=:), allocatable :: dir
        integer :: k
        k = max(index(path, '/', back=.true.), index(path, '\', back=.true.))
        dir = path(1:max(k - 1, 0))
    end function parent_dir

    !> `s` with control characters replaced by '?', for error messages.
    pure function printable(s) result(p)
        character(len=*), intent(in) :: s  !! any string
        character(len=len(s)) :: p
        integer :: i
        p = s
        do i = 1, len(s)
            if (iachar(s(i:i)) < 32 .or. iachar(s(i:i)) == 127) p(i:i) = '?'
        end do
    end function printable

end module zip_path
