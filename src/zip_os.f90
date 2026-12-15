!> Operating-system layer.
!>
!> This is the only module that calls the C library, and only for what
!> standard Fortran cannot do: renaming a file (ISO C `rename`) and creating
!> a directory (`mkdir`, which is POSIX rather than ISO C, but has that name
!> in every C library: glibc, macOS, MinGW and Microsoft's, so gfortran and
!> ifx both link it on Linux, macOS and Windows). Nothing asks whether a
!> directory exists: neither standard Fortran nor standard C can.
!> Everything else (delete, exists, size, copy) is plain Fortran.
!>
!> No preprocessor is used, so the same source builds everywhere, including
!> when zip-fortran is compiled as a dependency of another fpm package.
!>
!> Cross-platform notes:
!>  * Paths are passed to the C library unchanged. The Windows C runtime
!>    accepts both '/' and '\', so the library always builds paths with '/'.
!>  * `mkdir` is bound with the POSIX signature `int mkdir(const char*, mode_t)`.
!>    On Windows (MinGW), `mkdir` is the 1-argument alias of `_mkdir`. Under the
!>    x64 and ARM64 register calling conventions the extra argument is simply
!>    ignored, so one binding works on every supported platform.
module zip_os
    use, intrinsic :: iso_c_binding, only: c_int, c_char, c_null_char
    implicit none
    private

    public :: zip_rename_file
    public :: zip_make_dir
    public :: zip_make_dirs
    public :: zip_replace_file
    public :: zip_delete_file
    public :: zip_file_exists

    interface
        !> C `int rename(const char *old, const char *new)`. Returns 0 on success.
        function c_rename(old, new) bind(C, name='rename') result(r)
            import :: c_int, c_char
            character(kind=c_char), dimension(*), intent(in) :: old  !! current path, null-terminated
            character(kind=c_char), dimension(*), intent(in) :: new  !! new path, null-terminated
            integer(c_int) :: r
        end function c_rename

        !> C `int mkdir(const char *path, mode_t mode)`. Returns 0 on success.
        function c_mkdir(path, mode) bind(C, name='mkdir') result(r)
            import :: c_int, c_char
            character(kind=c_char), dimension(*), intent(in) :: path  !! directory to create, null-terminated
            integer(c_int), value :: mode  !! permission bits (ignored on Windows)
            integer(c_int) :: r
        end function c_mkdir
    end interface

    !> Permissions for new directories (rwxr-xr-x before umask; ignored on Windows).
    integer(c_int), parameter :: default_dir_mode = int(o'755', c_int)

contains

    !> Rename (move) a file. Fails if `new` exists on Windows, but replaces it
    !> on POSIX: callers needing identical behavior must delete `new` first.
    subroutine zip_rename_file(old, new, stat)
        character(len=*), intent(in) :: old  !! existing file
        character(len=*), intent(in) :: new  !! name to give it
        integer, intent(out) :: stat  !! 0 on success, nonzero on failure
        stat = int(c_rename(old//c_null_char, new//c_null_char))
    end subroutine zip_rename_file

    !> Create one directory (not its parents).
    !>
    !> `stat` is `mkdir`'s result: nonzero also when the directory already
    !> exists, as the two cases cannot be told apart portably (that needs
    !> `errno` or a directory query). Callers that only need the directory
    !> to exist should use `zip_make_dirs`.
    subroutine zip_make_dir(path, stat)
        character(len=*), intent(in) :: path  !! directory to create; its parent must exist
        integer, intent(out) :: stat  !! 0 if this call created it, nonzero otherwise
        stat = int(c_mkdir(path//c_null_char, default_dir_mode))
    end subroutine zip_make_dir

    !> Create a directory and any missing parents (like `mkdir -p`).
    !> Both '/' and '\' separate components.
    !>
    !> `mkdir` fails for components that already exist (such as `/home`),
    !> and that cannot be told apart from a real failure, so failures are
    !> not reported here. A directory that could not be created shows up as
    !> an error when a file is created in it. Nothing is written into
    !> existing directories, so read-only parents and several threads making
    !> the same directories are fine.
    subroutine zip_make_dirs(path, stat)
        character(len=*), intent(in) :: path  !! directory to create
        integer, intent(out) :: stat  !! always 0 (kept for compatibility)
        integer :: i, ios
        stat = 0
        if (len(path) == 0) return
        do i = 2, len(path)
            if (path(i:i) /= '/' .and. path(i:i) /= '\') cycle
            if (path(i-1:i-1) == '/' .or. path(i-1:i-1) == '\' .or. path(i-1:i-1) == ':') cycle  ! '//', root, 'C:\'
            call zip_make_dir(path(1:i-1), ios)
        end do
        if (path(len(path):len(path)) /= '/' .and. path(len(path):len(path)) /= '\') call zip_make_dir(path, ios)
    end subroutine zip_make_dirs

    !> Move `tmp` to `dest`, replacing `dest` if it exists, the same way on
    !> Windows and POSIX. `dest` is never lost: either it is replaced, or on
    !> failure it is left as it was.
    !>
    !> On POSIX the first `rename` replaces `dest` atomically. Where `rename`
    !> will not replace an existing file (Windows), `dest` is first renamed
    !> to a backup, which is put back if `tmp` cannot take its place.
    subroutine zip_replace_file(tmp, dest, stat)
        character(len=*), intent(in) :: tmp  !! finished file to move into place
        character(len=*), intent(in) :: dest  !! final name
        integer, intent(out) :: stat  !! 0 on success, nonzero on failure
        character(len=:), allocatable :: bak
        integer :: ios
        call zip_rename_file(tmp, dest, stat)
        if (stat == 0 .or. .not. zip_file_exists(dest)) return
        bak = dest//'.zip-fortran-bak'
        if (zip_file_exists(bak)) call zip_delete_file(bak, ios)
        call zip_rename_file(dest, bak, stat)
        if (stat /= 0) return
        call zip_rename_file(tmp, dest, stat)
        if (stat /= 0) then
            call zip_rename_file(bak, dest, ios)
            return
        end if
        call zip_delete_file(bak, ios)
    end subroutine zip_replace_file

    !> Delete a file. `stat` is nonzero if it did not exist or could not be removed.
    subroutine zip_delete_file(path, stat)
        character(len=*), intent(in) :: path  !! file to delete
        integer, intent(out) :: stat  !! 0 on success, nonzero on failure
        integer :: iunit
        open(newunit=iunit, file=path, status='old', iostat=stat)
        if (stat /= 0) return
        close(iunit, status='delete', iostat=stat)
    end subroutine zip_delete_file

    !> True if `path` names an existing file.
    logical function zip_file_exists(path) result(exists)
        character(len=*), intent(in) :: path  !! file to look for
        inquire(file=path, exist=exists)
    end function zip_file_exists

end module zip_os
