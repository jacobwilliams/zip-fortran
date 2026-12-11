!> The `zip_archive` type: open an archive, list it, and extract entries.
!>
!> Read-only access to stored (method 0) and deflated (method 8) entries.
!> Writing and modification arrive in later phases.
!>
!> Every public procedure takes optional `stat` and `errmsg` arguments. The
!> most recent error is also kept in the archive (see `last_error`), so a
!> caller that omits `stat` can still find out what went wrong. The library
!> never stops the program.
!>
!> Protection against hostile archives:
!>  * every offset and length is checked before use (see zip_format);
!>  * entries whose data overlap are rejected when the archive is opened
!>    (this defeats "overlapping file" zip bombs);
!>  * output must match the declared size and CRC exactly, and stops as soon
!>    as it exceeds the declared size; a declared size larger than deflate
!>    could possibly produce from the compressed size is rejected up front;
!>  * optional limits on entry size and total extracted size (`set_limits`);
!>  * memory buffers grow with the real output, not the declared size;
!>  * names are checked before anything is written to a directory (zip slip);
!>  * files are written under a temporary name and only replace the
!>    destination once complete and verified.
module zip_archives
    use zip_kinds
    use zip_errors
    use zip_bytes, only: bytes_to_string
    use zip_crc32, only: crc32_update
    use zip_stream, only: byte_sink, file_source, memory_sink
    use zip_inflate, only: inflate
    use zip_format, only: zip_datetime, eocd_record, central_record, dos_to_datetime, &
                          find_eocd, parse_central_directory, read_local_header
    use zip_path, only: safe_entry_path, join_path, parent_dir
    use zip_os, only: zip_make_dirs, zip_replace_file
    implicit none
    private

    !> Public description of one archive entry.
    type, public :: zip_entry
        integer :: index = 0                       !! position in the archive (1-based)
        character(len=:), allocatable :: name      !! path inside the archive, '/'-separated, UTF-8
        character(len=:), allocatable :: comment   !! entry comment, UTF-8
        integer(int64) :: size = 0                 !! uncompressed size in bytes
        integer(int64) :: compressed_size = 0      !! size of the stored (compressed) data in bytes
        integer(int64) :: crc = 0                  !! CRC-32 of the uncompressed data
        integer :: method = 0                      !! zip_method_stored, zip_method_deflated, ...
        type(zip_datetime) :: mtime                !! modification time (local time)
        logical :: is_dir = .false.                !! entry is a directory (name ends with '/')
        logical :: is_encrypted = .false.          !! entry is encrypted (cannot be extracted)
        logical :: is_utf8 = .false.               !! name/comment were flagged as UTF-8 (else converted from CP437)
    end type zip_entry

    type, public :: zip_archive
        private
        character(len=:), allocatable :: filename
        logical :: opened = .false.
        integer :: unit = 0                        !! NEWUNIT values are negative: use `opened`
        character(len=1) :: mode = ' '
        integer(int64) :: file_size = 0
        integer(int64) :: cd_start = 0
        type(central_record), allocatable :: records(:)
        character(len=:), allocatable :: comment
        integer, allocatable :: hash_slots(:)      !! open addressing; 0 = empty, else record index
        integer(int64) :: max_entry_size = huge(0_int64)
        integer(int64) :: max_total_size = huge(0_int64)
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
        procedure :: set_limits => za_set_limits
        procedure, private :: za_extract_name
        procedure, private :: za_extract_index
        generic :: extract => za_extract_name, za_extract_index
        procedure :: extract_all => za_extract_all
        procedure :: test => za_test
        procedure :: last_error => za_last_error
    end type zip_archive

    integer, parameter :: to_nowhere = 0, to_disk = 1, to_memory = 2

    !> Receives an entry's data: checks size and CRC, then passes it on.
    type, extends(byte_sink) :: entry_sink
        integer :: target = to_nowhere          !! to_nowhere (test only), to_disk or to_memory
        integer :: unit = 0                     !! file unit when target is to_disk
        type(memory_sink) :: mem                !! buffer when target is to_memory
        integer(int64) :: expected = 0          !! declared uncompressed size
        integer(int64) :: total = 0             !! bytes received so far
        integer(int64) :: crc = 0               !! CRC-32 of the bytes received so far
    contains
        procedure :: put => entry_sink_put
    end type entry_sink

    !> Largest expansion deflate can achieve: a 258-byte match in 2 bits.
    integer(int64), parameter :: max_deflate_ratio = 1032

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
                if (self%err%ok()) call check_overlaps(self)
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

    !> Release everything except the limits; never fails.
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

    !> Set safety limits for extraction. They persist across open/close.
    !> A limit that is not given is left unchanged; the defaults are unlimited.
    subroutine za_set_limits(self, max_entry_size, max_total_size)
        class(zip_archive), intent(inout) :: self  !! the archive
        integer(int64), intent(in), optional :: max_entry_size  !! largest uncompressed entry to extract, in bytes
        integer(int64), intent(in), optional :: max_total_size  !! largest total for extract_all, in bytes
        if (present(max_entry_size)) self%max_entry_size = max_entry_size
        if (present(max_total_size)) self%max_total_size = max_total_size
    end subroutine za_set_limits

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
        character(len=*), intent(in) :: name  !! exact entry name (case-sensitive, UTF-8)
        integer :: slot, mask
        za_find = 0
        if (.not. allocated(self%hash_slots)) return
        mask = size(self%hash_slots) - 1
        slot = iand(name_hash(name), mask)
        do
            if (self%hash_slots(slot) == 0) return
            if (same_name(self%records(self%hash_slots(slot))%name, name)) then
                za_find = self%hash_slots(slot)
                return
            end if
            slot = iand(slot + 1, mask)
        end do
    end function za_find

    !> True if there is an entry called `name`.
    logical function za_has_entry(self, name)
        class(zip_archive), intent(in) :: self  !! the archive
        character(len=*), intent(in) :: name  !! exact entry name (case-sensitive, UTF-8)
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

    !> Extract the entry called `name` to exactly one destination: a file, a
    !> directory (keeping the entry's path), a string or a byte array.
    subroutine za_extract_name(self, name, to_file, to_dir, to_string, to_bytes, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an open archive
        character(len=*), intent(in) :: name  !! exact name of the entry to extract
        character(len=*), intent(in), optional :: to_file  !! write the data to this file (replaced if it exists)
        character(len=*), intent(in), optional :: to_dir  !! write under this directory, at the entry's own path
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
        if (self%err%ok()) call extract_one(self, i, to_file, to_dir, to_string, to_bytes)
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_extract_name

    !> Extract entry number `index` (1-based); same destinations as by name.
    subroutine za_extract_index(self, index, to_file, to_dir, to_string, to_bytes, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an open archive
        integer, intent(in) :: index  !! 1-based number of the entry to extract
        character(len=*), intent(in), optional :: to_file  !! write the data to this file (replaced if it exists)
        character(len=*), intent(in), optional :: to_dir  !! write under this directory, at the entry's own path
        character(len=:), allocatable, intent(out), optional :: to_string  !! receive the data as a string
        integer(int8), allocatable, intent(out), optional :: to_bytes(:)  !! receive the data as bytes
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)

        call self%err%clear()
        if (check_index(self, index)) call extract_one(self, index, to_file, to_dir, to_string, to_bytes)
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_extract_index

    !> Extract every entry under directory `dir`, creating subdirectories.
    !>
    !> All entry names and the total size are checked before anything is
    !> written, so an archive containing an unsafe name writes nothing.
    !> Extraction stops at the first entry that fails.
    subroutine za_extract_all(self, dir, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an open archive
        character(len=*), intent(in) :: dir  !! destination directory (created if missing)
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        character(len=:), allocatable :: rel
        integer(int64) :: total
        integer :: i

        call self%err%clear()
        if (.not. self%opened) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is not open')
        else
            total = 0
            do i = 1, size(self%records)
                call safe_entry_path(self%records(i)%name, rel, self%err)
                if (.not. self%err%ok()) exit
                total = total + self%records(i)%usize
                if (total > self%max_total_size) then
                    call self%err%set(ZIP_ERR_LIMIT, 'total size exceeds the limit set with set_limits')
                    exit
                end if
            end do
            do i = 1, size(self%records)
                if (.not. self%err%ok()) exit
                call extract_one(self, i, to_dir=dir)
            end do
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_extract_all

    !> Check the CRC of every entry without writing anything.
    !> Stops at the first bad entry.
    subroutine za_test(self, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an open archive
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        type(entry_sink) :: sink
        integer(int64) :: data_offset
        integer :: i

        call self%err%clear()
        if (.not. self%opened) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is not open')
        else
            do i = 1, size(self%records)
                call prepare_entry(self, i, data_offset)
                if (self%err%ok()) then
                    sink = entry_sink(target=to_nowhere)
                    call stream_entry(self, i, data_offset, sink)
                end if
                if (.not. self%err%ok()) exit
            end do
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_test

    !> Extract entry i to the one destination given; sets the archive's error on failure.
    subroutine extract_one(self, i, to_file, to_dir, to_string, to_bytes)
        class(zip_archive), intent(inout) :: self  !! an open archive
        integer, intent(in) :: i  !! valid 1-based entry number
        character(len=*), intent(in), optional :: to_file  !! write the data to this file (replaced if it exists)
        character(len=*), intent(in), optional :: to_dir  !! write under this directory, at the entry's own path
        character(len=:), allocatable, intent(out), optional :: to_string  !! receive the data as a string
        integer(int8), allocatable, intent(out), optional :: to_bytes(:)  !! receive the data as bytes

        type(entry_sink) :: sink
        integer(int64) :: data_offset
        character(len=:), allocatable :: rel, path
        integer :: ios

        if (count([present(to_file), present(to_dir), present(to_string), present(to_bytes)]) /= 1) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'give exactly one of to_file, to_dir, to_string, to_bytes')
            return
        end if

        if (present(to_dir)) then
            call safe_entry_path(self%records(i)%name, rel, self%err)
            if (.not. self%err%ok()) return
            path = join_path(to_dir, rel)
            if (is_dir_name(self%records(i)%name) .or. len(rel) == 0) then
                call zip_make_dirs(path, ios)
                if (ios /= 0) call self%err%set(ZIP_ERR_IO, 'cannot create directory "'//path//'"')
                return
            end if
            call zip_make_dirs(parent_dir(path), ios)
            if (ios /= 0) then
                call self%err%set(ZIP_ERR_IO, 'cannot create directory "'//parent_dir(path)//'"')
                return
            end if
        else if (present(to_file)) then
            path = to_file
        end if

        ! Validate everything we can before creating output or allocating memory.
        call prepare_entry(self, i, data_offset)
        if (.not. self%err%ok()) return

        if (allocated(path)) then
            call extract_to_file(self, i, data_offset, path)
        else
            sink = entry_sink(target=to_memory)
            ! Start with the declared size (bounded by prepare_entry), at most 16 MiB;
            ! the buffer grows with the real output if needed.
            allocate(sink%mem%data(max(1_int64, min(self%records(i)%usize, 16777216_int64))))
            call stream_entry(self, i, data_offset, sink)
            if (.not. self%err%ok()) return
            if (present(to_bytes)) then
                to_bytes = sink%mem%bytes()
            else
                to_string = bytes_to_string(sink%mem%data(1:sink%mem%n))
            end if
        end if
    end subroutine extract_one

    !> Extract entry i to `path` via a temporary file, which replaces `path`
    !> only after the data has been fully written and verified.
    subroutine extract_to_file(self, i, data_offset, path)
        class(zip_archive), intent(inout) :: self  !! an open archive; its error is set on failure
        integer, intent(in) :: i  !! valid 1-based entry number, already prepared
        integer(int64), intent(in) :: data_offset  !! 0-based offset of the entry's data, from prepare_entry
        character(len=*), intent(in) :: path  !! destination file
        type(entry_sink) :: sink
        character(len=:), allocatable :: tmp
        integer :: ios
        character(len=256) :: iomsg

        tmp = path//'.zip-fortran-tmp'
        sink = entry_sink(target=to_disk)
        open(newunit=sink%unit, file=tmp, status='replace', action='write', &
             access='stream', form='unformatted', iostat=ios, iomsg=iomsg)
        if (ios /= 0) then
            call self%err%set(ZIP_ERR_IO, 'cannot create "'//tmp//'": '//trim(iomsg))
            return
        end if
        call stream_entry(self, i, data_offset, sink)
        if (.not. self%err%ok()) then
            close(sink%unit, status='delete', iostat=ios)
            return
        end if
        close(sink%unit, iostat=ios, iomsg=iomsg)
        if (ios /= 0) then
            call self%err%set(ZIP_ERR_IO, 'cannot write "'//tmp//'": '//trim(iomsg))
            return
        end if
        call zip_replace_file(tmp, path, ios)
        if (ios /= 0) call self%err%set(ZIP_ERR_IO, 'cannot rename "'//tmp//'" to "'//path//'"')
    end subroutine extract_to_file

    !> Check that entry i can be extracted, and find its data.
    !>
    !> After this succeeds the entry's compressed data is known to lie inside
    !> the file, and its declared size is consistent with it and within the
    !> limits, so the size is safe to allocate from.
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
                if (r%usize > max_deflate_ratio * r%csize) then
                    call self%err%set(ZIP_ERR_FORMAT, 'declared size of "'//r%name//'" is impossible for its compressed size')
                    return
                end if
            case default
                call self%err%set(ZIP_ERR_UNSUPPORTED, 'compression method '//itoa(r%method)//' of "'//r%name//'"')
                return
            end select
            if (r%usize > self%max_entry_size) then
                call self%err%set(ZIP_ERR_LIMIT, '"'//r%name//'" is larger than the limit set with set_limits')
                return
            end if
            call read_local_header(self%unit, self%file_size, self%cd_start, r, data_offset, self%err)
        end associate
    end subroutine prepare_entry

    !> Decompress entry i's data (prepared by prepare_entry) into `sink`, then
    !> check its size and CRC.
    subroutine stream_entry(self, i, data_offset, sink)
        class(zip_archive), intent(inout) :: self  !! an open archive; its error is set on failure
        integer, intent(in) :: i  !! valid 1-based entry number, already prepared
        integer(int64), intent(in) :: data_offset  !! 0-based offset of the entry's data, from prepare_entry
        type(entry_sink), intent(inout) :: sink  !! where the data goes

        type(file_source) :: src
        integer(int8), allocatable :: chunk(:)
        integer :: n

        associate (r => self%records(i))
            src = file_source(unit=self%unit, file_size=self%file_size, offset=data_offset, remaining=r%csize)
            sink%expected = r%usize
            sink%total = 0
            sink%crc = 0
            select case (r%method)
            case (zip_method_stored)
                allocate(chunk(zip_chunk_size))
                do
                    call src%read(chunk, n, self%err)
                    if (n == 0 .or. .not. self%err%ok()) exit
                    call sink%put(chunk(1:n), self%err)
                    if (.not. self%err%ok()) exit
                end do
            case (zip_method_deflated)
                call inflate(src, sink, self%err)
            end select
            if (.not. self%err%ok()) then
                self%err%message = self%err%message//' (in "'//r%name//'")'
                return
            end if
            if (sink%total /= r%usize) then
                call self%err%set(ZIP_ERR_FORMAT, '"'//r%name//'" is shorter than its declared size')
            else if (sink%crc /= r%crc) then
                call self%err%set(ZIP_ERR_CRC, '"'//r%name//'"')
            end if
        end associate
    end subroutine stream_entry

    !> Check and forward the next piece of an entry's data.
    subroutine entry_sink_put(self, data, err)
        class(entry_sink), intent(inout) :: self  !! the sink
        integer(int8), intent(in) :: data(:)  !! next piece of uncompressed data
        type(zip_error), intent(inout) :: err  !! set on failure
        integer :: ios
        character(len=256) :: iomsg

        if (self%total + size(data) > self%expected) then
            call err%set(ZIP_ERR_FORMAT, 'data is longer than its declared size')
            return
        end if
        self%total = self%total + size(data)
        self%crc = crc32_update(self%crc, data)
        select case (self%target)
        case (to_disk)
            write(self%unit, iostat=ios, iomsg=iomsg) data
            if (ios /= 0) call err%set(ZIP_ERR_IO, 'write failed: '//trim(iomsg))
        case (to_memory)
            call self%mem%put(data, err)
        end select
    end subroutine entry_sink_put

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

    !> Reject archives in which two entries' data overlap, or run into the
    !> central directory. Each entry occupies at least its local header,
    !> name and compressed data, so overlap of those ranges is real overlap.
    subroutine check_overlaps(self)
        class(zip_archive), intent(inout) :: self  !! an archive whose records have been read; its error is set on failure
        integer(int64), allocatable :: first(:), last(:)
        integer, allocatable :: order(:)
        integer :: k, n

        n = size(self%records)
        allocate(first(n), last(n))
        do k = 1, n
            first(k) = self%records(k)%local_offset
            last(k) = first(k) + local_header_size + len(self%records(k)%raw_name) + self%records(k)%csize
            if (last(k) > self%cd_start) then
                call self%err%set(ZIP_ERR_FORMAT, 'data of "'//self%records(k)%name//'" overlaps the central directory')
                return
            end if
        end do
        call sort_index(first, order)
        do k = 1, n - 1
            if (first(order(k + 1)) < last(order(k))) then
                call self%err%set(ZIP_ERR_FORMAT, 'entries "'//self%records(order(k))%name//'" and "'// &
                                  self%records(order(k + 1))%name//'" overlap')
                return
            end if
        end do
    end subroutine check_overlaps

    !> Permutation that sorts `keys` into ascending order (heapsort, O(n log n)).
    subroutine sort_index(keys, order)
        integer(int64), intent(in) :: keys(:)  !! values to sort by
        integer, allocatable, intent(out) :: order(:)  !! keys(order) is ascending
        integer :: n, i, last, tmp
        n = size(keys)
        order = [(i, i = 1, n)]
        do i = n / 2, 1, -1
            call sift(i, n)
        end do
        do last = n, 2, -1
            tmp = order(1)
            order(1) = order(last)
            order(last) = tmp
            call sift(1, last - 1)
        end do
    contains
        !> Restore the max-heap property below position `root` within order(1:hi).
        subroutine sift(root, hi)
            integer, intent(in) :: root  !! position to sift down from
            integer, intent(in) :: hi  !! last position in the heap
            integer :: r, c, t
            r = root
            do
                c = 2 * r
                if (c > hi) exit
                if (c < hi) then
                    if (keys(order(c + 1)) > keys(order(c))) c = c + 1
                end if
                if (keys(order(r)) >= keys(order(c))) exit
                t = order(r)
                order(r) = order(c)
                order(c) = t
                r = c
            end do
        end subroutine sift
    end subroutine sort_index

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
                if (same_name(self%records(self%hash_slots(slot))%name, self%records(i)%name)) exit
                slot = iand(slot + 1, mask)
            end do
            self%hash_slots(slot) = i    ! duplicates: later entry replaces earlier
        end do
    end subroutine build_index

    !> Exact comparison (Fortran's == ignores trailing blanks).
    pure logical function same_name(a, b)
        character(len=*), intent(in) :: a  !! first name
        character(len=*), intent(in) :: b  !! second name
        same_name = len(a) == len(b)
        if (same_name) same_name = a == b
    end function same_name

    !> FNV-1a hash of an entry name, folded to a non-negative default integer.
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
