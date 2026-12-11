!> The `zip_archive` type: open an archive, list it, and extract entries.
!>
!> Phase 1: read-only access to stored (method 0) entries. Deflate, writing
!> and modification arrive in later phases.
!>
!> Every public procedure takes optional `stat` and `errmsg` arguments. The
!> most recent error is also kept in the archive (see `last_error`), so a
!> caller that omits `stat` can still find out what went wrong. The library
!> never stops the program.
module zip_archives
    use zip_kinds
    use zip_errors
    use zip_bytes, only: read_at, bytes_to_string
    use zip_crc32, only: crc32_update
    use zip_format, only: zip_datetime, eocd_record, central_record, dos_to_datetime, &
                          find_eocd, parse_central_directory, read_local_header
    implicit none
    private

    !> Public description of one archive entry.
    type, public :: zip_entry
        integer :: index = 0                       !! position in the archive (1-based)
        character(len=:), allocatable :: name      !! path inside the archive, '/'-separated
        character(len=:), allocatable :: comment
        integer(int64) :: size = 0                 !! uncompressed size in bytes
        integer(int64) :: compressed_size = 0
        integer(int64) :: crc = 0                  !! CRC-32 of the uncompressed data
        integer :: method = 0                      !! zip_method_stored, zip_method_deflated, ...
        type(zip_datetime) :: mtime
        logical :: is_dir = .false.
        logical :: is_encrypted = .false.
        logical :: is_utf8 = .false.               !! name/comment flagged as UTF-8
    end type zip_entry

    type, public :: zip_archive
        private
        character(len=:), allocatable :: filename
        logical :: opened = .false.
        integer :: unit = 0                       !! NEWUNIT values are negative: use `opened`
        character(len=1) :: mode = ' '
        integer(int64) :: file_size = 0
        integer(int64) :: cd_start = 0
        type(central_record), allocatable :: records(:)
        character(len=:), allocatable :: comment
        integer, allocatable :: hash_slots(:)       !! open addressing; 0 = empty, else record index
        type(zip_error) :: err
    contains
        procedure :: open => za_open
        procedure :: close => za_close
        procedure :: is_open => za_is_open
        procedure :: count => za_count
        procedure :: get_entry => za_get_entry
        procedure :: find => za_find
        procedure :: has_entry => za_has_entry
        procedure :: get_comment => za_get_comment
        procedure, private :: za_extract_name
        procedure, private :: za_extract_index
        generic :: extract => za_extract_name, za_extract_index
        procedure :: test => za_test
        procedure :: last_error => za_last_error
    end type zip_archive

    !> Where extracted bytes go.
    type :: sink_type
        logical :: to_file = .false.
        integer :: unit = 0
        integer(int8), allocatable :: buf(:)       !! memory sink otherwise
        integer(int64) :: pos = 0
        logical :: discard = .false.               !! verify only (test)
    end type sink_type

contains

    ! ------------------------------------------------------------------------
    ! open / close
    ! ------------------------------------------------------------------------

    !> Open an archive. `mode` is 'r' (read, default); 'w' and 'a' come later.
    subroutine za_open(self, filename, mode, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! the archive object; must not already be open
        character(len=*), intent(in) :: filename  !! path of the ZIP file
        character(len=*), intent(in), optional :: mode  !! 'r' to read (default); 'w' and 'a' are not available yet
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)

        type(eocd_record) :: eocd
        character(len=1) :: m
        integer :: ios
        character(len=256) :: iomsg

        call self%err%clear()
        m = 'r'
        if (present(mode)) m = mode
        if (self%opened) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is already open: '//self%filename)
        else if (m /= 'r') then
            call self%err%set(ZIP_ERR_UNSUPPORTED, 'only mode ''r'' is supported so far')
        else
            open(newunit=self%unit, file=filename, status='old', action='read', &
                 access='stream', form='unformatted', iostat=ios, iomsg=iomsg)
            if (ios /= 0) then
                call self%err%set(ZIP_ERR_IO, 'cannot open "'//filename//'": '//trim(iomsg))
            else
                self%opened = .true.
                self%filename = filename
                self%mode = m
                inquire(unit=self%unit, size=self%file_size)
                call find_eocd(self%unit, self%file_size, eocd, self%err)
                if (self%err%ok()) &
                    call parse_central_directory(self%unit, self%file_size, eocd, self%records, self%cd_start, self%err)
                if (self%err%ok()) then
                    self%comment = eocd%comment
                    call build_index(self)
                else
                    call close_quietly(self)
                end if
            end if
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_open

    !> Close the archive and release its memory.
    subroutine za_close(self, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! the archive to close (closing a closed archive is fine)
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        call self%err%clear()
        call close_quietly(self)
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_close

    !> Release everything; never fails.
    subroutine close_quietly(self)
        class(zip_archive), intent(inout) :: self  !! the archive to reset
        integer :: ios
        if (self%opened) close(self%unit, iostat=ios)
        self%opened = .false.
        self%unit = 0
        self%mode = ' '
        self%file_size = 0
        self%cd_start = 0
        if (allocated(self%records)) deallocate(self%records)
        if (allocated(self%hash_slots)) deallocate(self%hash_slots)
        if (allocated(self%comment)) deallocate(self%comment)
        if (allocated(self%filename)) deallocate(self%filename)
    end subroutine close_quietly

    !> True if the archive is open.
    logical function za_is_open(self)
        class(zip_archive), intent(in) :: self  !! the archive
        za_is_open = self%opened
    end function za_is_open

    ! ------------------------------------------------------------------------
    ! inspection
    ! ------------------------------------------------------------------------

    !> Number of entries (0 if not open).
    integer function za_count(self)
        class(zip_archive), intent(in) :: self  !! the archive
        za_count = 0
        if (allocated(self%records)) za_count = size(self%records)
    end function za_count

    !> Archive comment ('' if none or not open).
    function za_get_comment(self) result(comment)
        class(zip_archive), intent(in) :: self  !! the archive
        character(len=:), allocatable :: comment
        comment = ''
        if (allocated(self%comment)) comment = self%comment
    end function za_get_comment

    !> Describe entry number `index`.
    subroutine za_get_entry(self, index, entry, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an open archive
        integer, intent(in) :: index  !! 1-based entry number
        type(zip_entry), intent(out) :: entry  !! receives the description of the entry
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)

        call self%err%clear()
        if (check_index(self, index)) then
            associate (r => self%records(index))
                entry%index           = index
                entry%name            = r%name
                entry%comment         = r%comment
                entry%size            = r%usize
                entry%compressed_size = r%csize
                entry%crc             = r%crc
                entry%method          = r%method
                entry%mtime           = dos_to_datetime(r%dos_time, r%dos_date)
                entry%is_dir          = is_dir_name(r%name)
                entry%is_encrypted    = btest(r%flags, flag_encrypted)
                entry%is_utf8         = btest(r%flags, flag_utf8)
            end associate
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_get_entry

    !> Index of the entry called `name`, or 0 if there is none. If several
    !> entries share a name, the last one wins (as in other ZIP tools).
    integer function za_find(self, name)
        class(zip_archive), intent(in) :: self  !! the archive
        character(len=*), intent(in) :: name  !! exact entry name (case-sensitive)
        integer :: slot, mask
        za_find = 0
        if (.not. allocated(self%hash_slots)) return
        mask = size(self%hash_slots) - 1
        slot = iand(name_hash(name), mask)
        do
            if (self%hash_slots(slot) == 0) return
            if (self%records(self%hash_slots(slot))%name == name .and. &
                len(self%records(self%hash_slots(slot))%name) == len(name)) then
                za_find = self%hash_slots(slot)
                return
            end if
            slot = iand(slot + 1, mask)
        end do
    end function za_find

    !> True if there is an entry called `name`.
    logical function za_has_entry(self, name)
        class(zip_archive), intent(in) :: self  !! the archive
        character(len=*), intent(in) :: name  !! exact entry name (case-sensitive)
        za_has_entry = self%find(name) > 0
    end function za_has_entry

    !> The error from the most recent call on this archive (code ZIP_OK if it succeeded).
    function za_last_error(self) result(err)
        class(zip_archive), intent(in) :: self  !! the archive
        type(zip_error) :: err
        err = self%err
    end function za_last_error

    ! ------------------------------------------------------------------------
    ! extraction
    ! ------------------------------------------------------------------------

    !> Extract the entry called `name` to exactly one of: a file, a string, a byte array.
    subroutine za_extract_name(self, name, to_file, to_string, to_bytes, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an open archive
        character(len=*), intent(in) :: name  !! exact name of the entry to extract
        character(len=*), intent(in), optional :: to_file  !! write the data to this file (replaced if it exists)
        character(len=:), allocatable, intent(out), optional :: to_string  !! receive the data as a string
        integer(int8), allocatable, intent(out), optional :: to_bytes(:)  !! receive the data as bytes
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        integer :: i

        call self%err%clear()
        i = 0
        if (.not. self%opened) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is not open')
        else
            i = self%find(name)
            if (i == 0) call self%err%set(ZIP_ERR_NOT_FOUND, '"'//name//'"')
        end if
        if (self%err%ok()) call extract_to(self, i, to_file, to_string, to_bytes)
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_extract_name

    !> Extract entry number `index` (1-based); same destinations as by name.
    subroutine za_extract_index(self, index, to_file, to_string, to_bytes, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an open archive
        integer, intent(in) :: index  !! 1-based number of the entry to extract
        character(len=*), intent(in), optional :: to_file  !! write the data to this file (replaced if it exists)
        character(len=:), allocatable, intent(out), optional :: to_string  !! receive the data as a string
        integer(int8), allocatable, intent(out), optional :: to_bytes(:)  !! receive the data as bytes
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)

        call self%err%clear()
        if (check_index(self, index)) call extract_to(self, index, to_file, to_string, to_bytes)
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_extract_index

    !> Check the CRC of every entry without writing anything.
    !> Stops at the first bad entry.
    subroutine za_test(self, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an open archive
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        type(sink_type) :: sink
        integer(int64) :: data_offset
        integer :: i

        call self%err%clear()
        if (.not. self%opened) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is not open')
        else
            sink%discard = .true.
            do i = 1, size(self%records)
                call prepare_entry(self, i, data_offset)
                if (self%err%ok()) call stream_entry(self, i, data_offset, sink)
                if (.not. self%err%ok()) exit
            end do
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_test

    !> Extract entry i to the one destination given; sets the archive's error on failure.
    subroutine extract_to(self, i, to_file, to_string, to_bytes)
        class(zip_archive), intent(inout) :: self  !! an open archive
        integer, intent(in) :: i  !! valid 1-based entry number
        character(len=*), intent(in), optional :: to_file  !! write the data to this file (replaced if it exists)
        character(len=:), allocatable, intent(out), optional :: to_string  !! receive the data as a string
        integer(int8), allocatable, intent(out), optional :: to_bytes(:)  !! receive the data as bytes

        type(sink_type) :: sink
        integer(int64) :: data_offset
        integer :: ios, n_dest
        character(len=256) :: iomsg

        n_dest = count([present(to_file), present(to_string), present(to_bytes)])
        if (n_dest /= 1) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'give exactly one of to_file, to_string, to_bytes')
            return
        end if

        ! Validate everything we can before creating output or allocating memory.
        call prepare_entry(self, i, data_offset)
        if (.not. self%err%ok()) return

        associate (r => self%records(i))
            if (present(to_file)) then
                open(newunit=sink%unit, file=to_file, status='replace', action='write', &
                     access='stream', form='unformatted', iostat=ios, iomsg=iomsg)
                sink%to_file = (ios == 0)
                if (ios /= 0) then
                    call self%err%set(ZIP_ERR_IO, 'cannot create "'//to_file//'": '//trim(iomsg))
                    return
                end if
                call stream_entry(self, i, data_offset, sink)
                if (self%err%ok()) then
                    close(sink%unit, iostat=ios, iomsg=iomsg)
                    if (ios /= 0) call self%err%set(ZIP_ERR_IO, 'cannot write "'//to_file//'": '//trim(iomsg))
                else
                    close(sink%unit, status='delete', iostat=ios)   ! no partial output
                end if
            else
                ! Memory: prepare_entry has bounded the size by the data
                ! actually present in the file.
                if (r%usize > huge(0)) then
                    call self%err%set(ZIP_ERR_LIMIT, '"'//r%name//'" is too large to extract to memory')
                    return
                end if
                allocate(sink%buf(r%usize))
                call stream_entry(self, i, data_offset, sink)
                if (.not. self%err%ok()) return
                if (present(to_bytes)) then
                    call move_alloc(sink%buf, to_bytes)
                else
                    to_string = bytes_to_string(sink%buf)
                end if
            end if
        end associate
    end subroutine extract_to

    !> Check that entry i can be extracted, and find its data.
    !>
    !> After this succeeds the entry's sizes are known to be consistent and its
    !> compressed data is known to lie inside the file, so they are safe to
    !> allocate from.
    subroutine prepare_entry(self, i, data_offset)
        class(zip_archive), intent(inout) :: self  !! an open archive; its error is set on failure
        integer, intent(in) :: i  !! valid 1-based entry number
        integer(int64), intent(out) :: data_offset  !! 0-based offset of the entry's data (-1 on failure)

        data_offset = -1
        associate (r => self%records(i))
            if (btest(r%flags, flag_encrypted) .or. btest(r%flags, flag_strong_encryption)) then
                call self%err%set(ZIP_ERR_UNSUPPORTED, '"'//r%name//'" is encrypted')
                return
            end if
            select case (r%method)
            case (zip_method_stored)
                if (r%csize /= r%usize) then
                    call self%err%set(ZIP_ERR_FORMAT, 'stored entry "'//r%name//'" has different compressed and uncompressed sizes')
                    return
                end if
            case (zip_method_deflated)
                call self%err%set(ZIP_ERR_UNSUPPORTED, 'deflate is not supported yet: "'//r%name//'"')
                return
            case default
                call self%err%set(ZIP_ERR_UNSUPPORTED, 'compression method '//itoa(r%method)//' of "'//r%name//'"')
                return
            end select

            call read_local_header(self%unit, self%file_size, self%cd_start, r, data_offset, self%err)
        end associate
    end subroutine prepare_entry

    !> Read entry i's data (prepared by prepare_entry), check its CRC, and
    !> send it to `sink`.
    subroutine stream_entry(self, i, data_offset, sink)
        class(zip_archive), intent(inout) :: self  !! an open archive; its error is set on failure
        integer, intent(in) :: i  !! valid 1-based entry number, already prepared
        integer(int64), intent(in) :: data_offset  !! 0-based offset of the entry's data, from prepare_entry
        type(sink_type), intent(inout) :: sink  !! where the data goes

        integer(int8), allocatable :: chunk(:)
        integer(int64) :: done, n, crc

        associate (r => self%records(i))
            allocate(chunk(min(r%csize, int(zip_chunk_size, int64))))
            crc = 0
            done = 0
            do while (done < r%csize)
                n = min(r%csize - done, int(zip_chunk_size, int64))
                call read_at(self%unit, self%file_size, data_offset + done, chunk(1:n), self%err)
                if (.not. self%err%ok()) return
                crc = crc32_update(crc, chunk(1:n))
                call sink_write(self, sink, chunk(1:n))
                if (.not. self%err%ok()) return
                done = done + n
            end do

            if (crc /= r%crc) then
                call self%err%set(ZIP_ERR_CRC, '"'//r%name//'"')
                return
            end if
        end associate
    end subroutine stream_entry

    !> Send the next piece of extracted data to the sink.
    subroutine sink_write(self, sink, data)
        class(zip_archive), intent(inout) :: self  !! the archive; its error is set on failure
        type(sink_type), intent(inout) :: sink  !! where the data goes
        integer(int8), intent(in) :: data(:)  !! next piece of uncompressed data
        integer :: ios
        character(len=256) :: iomsg

        if (sink%discard) then
            continue
        else if (sink%to_file) then
            write(sink%unit, iostat=ios, iomsg=iomsg) data
            if (ios /= 0) call self%err%set(ZIP_ERR_IO, 'write failed: '//trim(iomsg))
        else
            if (sink%pos + size(data) > size(sink%buf, kind=int64)) then
                call self%err%set(ZIP_ERR_FORMAT, 'entry data is longer than its declared size')
                return
            end if
            sink%buf(sink%pos + 1 : sink%pos + size(data)) = data
        end if
        sink%pos = sink%pos + size(data)
    end subroutine sink_write

    ! ------------------------------------------------------------------------
    ! helpers
    ! ------------------------------------------------------------------------

    !> True if the archive is open and `index` names an entry; otherwise sets the error.
    logical function check_index(self, index) result(ok)
        class(zip_archive), intent(inout) :: self  !! the archive; its error is set if the index is not usable
        integer, intent(in) :: index  !! 1-based entry number to check
        ok = .false.
        if (.not. self%opened) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is not open')
        else if (index < 1 .or. index > size(self%records)) then
            call self%err%set(ZIP_ERR_NOT_FOUND, 'index '//itoa(index)//' (archive has '//itoa(size(self%records))//' entries)')
        else
            ok = .true.
        end if
    end function check_index

    !> Hash table over entry names: power-of-two size, at most half full.
    subroutine build_index(self)
        class(zip_archive), intent(inout) :: self  !! an archive whose records have been read
        integer :: n, i, slot, mask
        n = 16
        do while (n < 2 * size(self%records))
            n = 2 * n
        end do
        allocate(self%hash_slots(0:n-1), source=0)
        mask = n - 1
        do i = 1, size(self%records)
            slot = iand(name_hash(self%records(i)%name), mask)
            do
                if (self%hash_slots(slot) == 0) exit
                if (self%records(self%hash_slots(slot))%name == self%records(i)%name .and. &
                    len(self%records(self%hash_slots(slot))%name) == len(self%records(i)%name)) exit
                slot = iand(slot + 1, mask)
            end do
            self%hash_slots(slot) = i    ! duplicates: later entry replaces earlier
        end do
    end subroutine build_index

    !> FNV-1a, folded to a non-negative default integer.
    pure integer function name_hash(s)
        character(len=*), intent(in) :: s  !! entry name
        integer(int64) :: h
        integer :: i
        h = int(z'811C9DC5', int64)
        do i = 1, len(s)
            h = iand(ieor(h, int(iachar(s(i:i)), int64)) * 16777619_int64, int(z'FFFFFFFF', int64))
        end do
        name_hash = int(iand(h, int(huge(0), int64)))
    end function name_hash

    !> True if an entry name denotes a directory (ends with '/').
    pure logical function is_dir_name(name)
        character(len=*), intent(in) :: name  !! entry name
        is_dir_name = .false.
        if (len(name) > 0) is_dir_name = name(len(name):len(name)) == '/'
    end function is_dir_name

    !> Decimal representation of an integer, without padding.
    pure function itoa(i) result(s)
        integer, intent(in) :: i  !! value to format
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write(buf, '(i0)') i
        s = trim(buf)
    end function itoa

end module zip_archives
