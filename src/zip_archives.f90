!> The `zip_archive` type: open an archive, list it, and extract entries.
!>
!> Reading: stored (method 0), deflated (method 8) and Zstandard (method
!> 93) entries.
!> Writing: mode 'w' creates a new archive. Entries are written to a
!> temporary file, which replaces the target only when `close` succeeds;
!> each entry's local header is written after its data, with the CRC and
!> sizes filled in (no data descriptors). Entries are deflated (levels
!> 1-9, the default) or compressed with Zstandard (`method=zip_method_zstd`,
!> levels 1-19); entries that compression does not shrink are stored.
!>
!> Modifying: mode 'a' opens an existing archive for reading and editing.
!> Entries can be added, removed, renamed, or extracted and removed. Edits
!> take effect in memory at once (indices shift after a removal); added
!> data goes to a staging file. `commit` or `close` then writes a complete
!> new archive (kept entries are copied byte for byte, not recompressed)
!> and only then replaces the original, so a failure at any point leaves
!> the original archive as it was.
!>
!> Progress: `set_progress` gives the archive an object (extending
!> `zip_progress`, module zip_monitor) that receives reports from
!> extracting, testing, adding and committing, and can cancel them; a
!> cancelled operation fails with `ZIP_ERR_CANCELLED`, leaving the same
!> state as any other failure.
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
!>    or Zstandard could possibly produce from the compressed size is
!>    rejected up front;
!>  * optional limits on entry size and total extracted size (`set_limits`);
!>  * memory buffers grow with the real output, not the declared size;
!>  * names are checked before anything is written to a directory (zip slip);
!>  * files are written under a temporary name and only replace the
!>    destination once complete and verified.
module zip_archives
    use zip_kinds
    use zip_errors
    use zip_bytes, only: bytes_to_string, string_to_bytes, read_at
    use zip_crc32, only: crc32_update
    use zip_stream, only: byte_source, byte_sink, file_source, memory_source, memory_sink
    use zip_deflate, only: deflate
    use zip_inflate, only: inflate
    use zip_zstd_encode, only: zstd_compress
    use zip_zstd_decode, only: zstd_decompress
    use zip_format, only: zip_datetime, eocd_record, central_record, dos_to_datetime, datetime_to_dos, &
                          find_eocd, parse_central_directory, read_local_header, &
                          local_header_bytes, central_header_bytes, eocd_bytes, zip64_end_bytes, &
                          zip64_local_extra_size, zip64_version
    use zip_path, only: safe_entry_path, join_path, parent_dir
    use zip_os, only: zip_make_dirs, zip_replace_file, zip_rename_file, zip_delete_file, zip_file_exists
    use zip_monitor, only: zip_progress
    implicit none
    private

    !> Where one operation reports its progress, and how far it is.
    type :: progress_state
        class(zip_progress), pointer :: to => null()   !! the caller's progress object (none: no reports)
        character(len=:), allocatable :: name           !! entry being processed
        integer(int64) :: base = 0                      !! bytes of the entries before the current one
        integer(int64) :: total = 0                     !! bytes the operation processes in all
        integer(int64) :: reported = 0                  !! largest `done` reported (it never decreases)
    end type progress_state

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
        type(central_record), allocatable :: records(:)    !! records(1:n_records) are in use
        integer :: n_records = 0
        character(len=:), allocatable :: comment
        character(len=:), allocatable :: tmp_name           !! mode 'w': file being written; 'a': staging file
        integer :: out_unit = 0                              !! unit entries are written to ('w': same as unit)
        logical :: staging = .false.                         !! mode 'a': staging file is open
        logical :: dirty = .false.                           !! mode 'a': there are edits to commit
        integer(int64) :: write_pos = 0                      !! mode 'w': where the next entry goes
        integer(int64) :: high_water = 0                     !! mode 'w': furthest byte ever written
        logical :: force_zip64 = .false.                     !! mode 'w': ZIP64 records even when not needed
        integer, allocatable :: hash_slots(:)      !! open addressing; 0 = empty, else record index
        integer(int64) :: max_entry_size = huge(0_int64)
        integer(int64) :: max_total_size = huge(0_int64)
        class(zip_progress), pointer :: progress => null()  !! set_progress: receives reports (kept across open/close)
        type(progress_state) :: prog                         !! the operation in progress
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
        procedure :: set_progress => za_set_progress
        procedure, private :: za_extract_name
        procedure, private :: za_extract_index
        generic :: extract => za_extract_name, za_extract_index
        procedure :: extract_all => za_extract_all
        procedure :: test => za_test
        procedure :: add_file => za_add_file
        procedure :: add_string => za_add_string
        procedure :: add_bytes => za_add_bytes
        procedure :: add_dir => za_add_dir
        procedure :: set_comment => za_set_comment
        procedure :: remove => za_remove
        procedure :: rename => za_rename
        procedure :: commit => za_commit
        procedure :: last_error => za_last_error
    end type zip_archive

    integer, parameter :: to_nowhere = 0, to_disk = 1, to_memory = 2

    !> Receives an entry's data: checks size and CRC, then passes it on.
    type, extends(byte_sink) :: entry_sink
        integer :: target = to_nowhere          !! to_nowhere (test only), to_disk or to_memory
        integer :: unit = 0                     !! file unit when target is to_disk
        !> Buffer when target is to_memory. The explicit initializer lets
        !> `entry_sink(target=...)` omit it (ifx rejects that otherwise).
        type(memory_sink) :: mem = memory_sink()
        integer(int64) :: expected = 0          !! declared uncompressed size
        integer(int64) :: total = 0             !! bytes received so far
        integer(int64) :: crc = 0               !! CRC-32 of the bytes received so far
        type(progress_state) :: prog = progress_state()  !! reports after each piece
    contains
        procedure :: put => entry_sink_put
    end type entry_sink

    !> Data being added to an archive: counts bytes and computes the CRC.
    type, extends(byte_source) :: counting_source
        class(byte_source), allocatable :: inner    !! where the data comes from
        integer(int64) :: total = 0                 !! bytes read so far
        integer(int64) :: crc = 0                   !! CRC-32 of the bytes read so far
        type(progress_state) :: prog = progress_state()  !! reports after each piece
    contains
        procedure :: read => counting_source_read
    end type counting_source

    !> Writes an entry's data into the archive file at a given position.
    type, extends(byte_sink) :: archive_sink
        integer :: unit = 0                         !! the archive file
        integer(int64) :: pos = 0                   !! 0-based offset of the next byte
    contains
        procedure :: put => archive_sink_put
    end type archive_sink

    !> Largest expansion deflate can achieve: a 258-byte match in 2 bits.
    integer(int64), parameter :: max_deflate_ratio = 1032
    !> Largest expansion Zstandard can achieve: a 128 KiB RLE block in 4 bytes.
    integer(int64), parameter :: max_zstd_ratio = 32768

    !> "Version made by": Unix (3), specification 2.0, so external attributes are Unix permissions.
    integer, parameter :: version_made_by = 3 * 256 + 20
    integer(int64), parameter :: file_attr = int(o'100644', int64) * 65536     !! regular file, rw-r--r--
    integer(int64), parameter :: dir_attr = int(o'40755', int64) * 65536 + 16  !! directory, rwxr-xr-x, DOS dir bit
    integer, parameter :: default_level = 6       !! deflate level when none is given
    integer, parameter :: default_zstd_level = 3  !! Zstandard level when none is given
    integer, parameter :: max_zstd_level = 19     !! strongest Zstandard level
    integer, parameter :: zstd_version_needed = 63  !! "version needed" of Zstandard entries (as Python writes)
    !> Inputs within 4 MiB of 4 GiB get ZIP64 local headers: deflate output can
    !> exceed its input by 5 bytes per block of at least 16384 bytes (under 0.1%),
    !> Zstandard output by 3 bytes per 128 KiB block and an 18-byte frame header.
    integer(int64), parameter :: zip64_threshold = max_u32 - 4194304_int64

contains

    ! ------------------------------------------------------------------------
    ! open / close
    ! ------------------------------------------------------------------------

    !> Open an archive: 'r' to read an existing one, 'w' to create a new one,
    !> 'a' to modify an existing one (or create it if there is no such file).
    !> In modes 'w' and 'a' the file at `filename` changes only when `close`
    !> (or `commit`) succeeds.
    !>
    !> ZIP64 records are read whenever present, and written whenever needed:
    !> for entries or offsets of 4 GiB or more, and for 65535 entries or more.
    !> `force_zip64` writes them for every entry, for readers or tests that
    !> want them.
    subroutine za_open(self, filename, mode, force_zip64, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! the archive object; must not already be open
        character(len=*), intent(in) :: filename  !! path of the ZIP file
        character(len=*), intent(in), optional :: mode  !! 'r' read (default), 'w' create (replacing any file), 'a' modify
        logical, intent(in), optional :: force_zip64  !! modes 'w', 'a': always write ZIP64 records (default .false.)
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
        else if (m == 'w' .or. (m == 'a' .and. .not. zip_file_exists(filename))) then
            call open_for_writing(self, filename)
            if (present(force_zip64)) self%force_zip64 = force_zip64
        else if (m /= 'r' .and. m /= 'a') then
            call self%err%set(ZIP_ERR_ARGUMENT, 'mode must be ''r'', ''w'' or ''a''')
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
                if (self%err%ok()) self%n_records = size(self%records)
                if (self%err%ok()) call check_overlaps(self)
                if (self%err%ok()) then
                    self%comment = eocd%comment
                    if (present(force_zip64)) self%force_zip64 = force_zip64
                    call build_index(self)
                else
                    call close_quietly(self)
                end if
            end if
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_open

    !> Close the archive and release its memory.
    !>
    !> In mode 'w' this writes the central directory and moves the finished
    !> archive into place; in mode 'a' it commits any edits (see `commit`).
    !> With `discard=.true.` the new archive or the edits are thrown away
    !> instead and any existing file is left as it was. After a failure the
    !> archive is closed and the file on disk is as it was before.
    subroutine za_close(self, discard, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! the archive to close (closing a closed archive is fine)
        logical, intent(in), optional :: discard  !! modes 'w', 'a': abandon the changes (default .false.)
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        logical :: drop
        integer :: ios
        call self%err%clear()
        drop = .false.
        if (present(discard)) drop = discard
        if (self%opened .and. self%mode == 'w') then
            if (drop) then
                close(self%unit, status='delete', iostat=ios)
                self%opened = .false.
            else
                call finish_writing(self)
            end if
        else if (self%opened .and. self%mode == 'a' .and. self%dirty .and. .not. drop) then
            call rewrite_archive(self)
        end if
        call close_quietly(self)
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_close

    !> Release everything except the limits; never fails.
    subroutine close_quietly(self)
        class(zip_archive), intent(inout) :: self  !! the archive to reset
        integer :: ios
        if (self%staging) close(self%out_unit, status='delete', iostat=ios)
        if (self%opened) close(self%unit, iostat=ios)
        self%opened = .false.
        self%staging = .false.
        self%dirty = .false.
        self%out_unit = 0
        self%unit = 0
        self%mode = ' '
        self%file_size = 0
        self%cd_start = 0
        if (allocated(self%records)) deallocate(self%records)
        self%n_records = 0
        self%write_pos = 0
        self%high_water = 0
        self%force_zip64 = .false.
        if (allocated(self%tmp_name)) deallocate(self%tmp_name)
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

    !> Report the progress of long operations to `progress`, which can also
    !> cancel them (see zip_monitor); without an argument, stop reporting.
    !>
    !> Reports come from `extract`, `extract_all`, `test`, `add_file`,
    !> `add_string`, `add_bytes`, and `commit` or `close` when they rewrite
    !> an archive (mode 'a'). A cancelled operation fails with
    !> `ZIP_ERR_CANCELLED` and leaves things as any failure does: no partial
    !> output file, no added entry, the original archive unchanged with the
    !> edits still pending.
    !>
    !> The archive keeps a pointer: `progress` must have the TARGET attribute
    !> and exist as long as it is set. Like the limits, it stays set across
    !> open and close.
    subroutine za_set_progress(self, progress)
        class(zip_archive), intent(inout) :: self  !! the archive
        class(zip_progress), intent(inout), target, optional :: progress  !! receives the reports (omit to stop)
        if (present(progress)) then
            self%progress => progress
        else
            nullify(self%progress)
        end if
    end subroutine za_set_progress

    ! ------------------------------------------------------------------------
    ! inspection
    ! ------------------------------------------------------------------------

    !> Number of entries (0 if not open).
    integer function za_count(self)
        class(zip_archive), intent(in) :: self  !! the archive
        za_count = 0
        za_count = self%n_records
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
    subroutine za_extract_name(self, name, to_file, to_dir, to_string, to_bytes, remove, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an open archive
        character(len=*), intent(in) :: name  !! exact name of the entry to extract
        character(len=*), intent(in), optional :: to_file  !! write the data to this file (replaced if it exists)
        character(len=*), intent(in), optional :: to_dir  !! write under this directory, at the entry's own path
        character(len=:), allocatable, intent(out), optional :: to_string  !! receive the data as a string
        integer(int8), allocatable, intent(out), optional :: to_bytes(:)  !! receive the data as bytes
        logical, intent(in), optional :: remove  !! mode 'a': also remove the entry, if extraction succeeds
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
        if (self%err%ok()) call extract_and_remove(self, i, to_file, to_dir, to_string, to_bytes, remove)
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_extract_name

    !> Extract entry number `index` (1-based); same destinations as by name.
    subroutine za_extract_index(self, index, to_file, to_dir, to_string, to_bytes, remove, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an open archive
        integer, intent(in) :: index  !! 1-based number of the entry to extract
        character(len=*), intent(in), optional :: to_file  !! write the data to this file (replaced if it exists)
        character(len=*), intent(in), optional :: to_dir  !! write under this directory, at the entry's own path
        character(len=:), allocatable, intent(out), optional :: to_string  !! receive the data as a string
        integer(int8), allocatable, intent(out), optional :: to_bytes(:)  !! receive the data as bytes
        logical, intent(in), optional :: remove  !! mode 'a': also remove the entry, if extraction succeeds
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)

        call self%err%clear()
        if (check_index(self, index)) call extract_and_remove(self, index, to_file, to_dir, to_string, to_bytes, remove)
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_extract_index

    !> Extract every entry under directory `dir`, creating subdirectories.
    !>
    !> All entry names and the total size are checked before anything is
    !> written, so an archive containing an unsafe name writes nothing.
    !> Extraction stops at the first entry that fails. With `remove=.true.`
    !> (mode 'a') the entries extracted before that are removed; the one that
    !> failed and those after it stay in the archive.
    subroutine za_extract_all(self, dir, remove, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an open archive
        character(len=*), intent(in) :: dir  !! destination directory (created if missing)
        logical, intent(in), optional :: remove  !! mode 'a': remove each entry once extracted (empties the archive)
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        character(len=:), allocatable :: rel
        type(zip_error) :: failure
        logical, allocatable :: done(:)
        logical :: rm
        integer(int64) :: total
        integer :: i

        call self%err%clear()
        rm = .false.
        if (present(remove)) rm = remove
        if (rm) then
            if (.not. modifiable(self)) then
                call zip_error_report(self%err, stat, errmsg)
                return
            end if
        end if
        if (.not. readable(self)) then
            continue
        else
            total = 0
            do i = 1, self%n_records
                call safe_entry_path(self%records(i)%name, rel, self%err)
                if (.not. self%err%ok()) exit
                total = total + self%records(i)%usize
                if (total > self%max_total_size) then
                    call self%err%set(ZIP_ERR_LIMIT, 'total size exceeds the limit set with set_limits')
                    exit
                end if
            end do
            allocate(done(self%n_records), source=.false.)
            call begin_progress(self, total)
            do i = 1, self%n_records
                if (.not. self%err%ok()) exit
                call extract_one(self, i, to_dir=dir)
                done(i) = self%err%ok()
            end do
            if (rm) then
                failure = self%err
                call remove_records(self, done)
                self%err = failure
            end if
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
        if (.not. readable(self)) then
            continue
        else
            call begin_progress(self, sum(self%records(1:self%n_records)%usize))
            do i = 1, self%n_records
                call start_entry(self, i)
                if (self%err%ok()) call prepare_entry(self, i, data_offset)
                if (self%err%ok()) then
                    sink = entry_sink(target=to_nowhere)
                    call stream_entry(self, i, data_offset, sink)
                end if
                if (.not. self%err%ok()) exit
            end do
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_test

    !> Extract entry i, then remove it if asked to and extraction succeeded.
    subroutine extract_and_remove(self, i, to_file, to_dir, to_string, to_bytes, remove)
        class(zip_archive), intent(inout) :: self  !! an open archive; its error is set on failure
        integer, intent(in) :: i  !! valid 1-based entry number
        character(len=*), intent(in), optional :: to_file  !! write the data to this file
        character(len=*), intent(in), optional :: to_dir  !! write under this directory
        character(len=:), allocatable, intent(out), optional :: to_string  !! receive the data as a string
        integer(int8), allocatable, intent(out), optional :: to_bytes(:)  !! receive the data as bytes
        logical, intent(in), optional :: remove  !! remove the entry afterwards (mode 'a')
        logical, allocatable :: drop(:)
        logical :: rm
        rm = .false.
        if (present(remove)) rm = remove
        if (rm) then
            if (.not. modifiable(self)) return
        end if
        call begin_progress(self, self%records(i)%usize)
        call extract_one(self, i, to_file, to_dir, to_string, to_bytes)
        if (rm .and. self%err%ok()) then
            allocate(drop(self%n_records), source=.false.)
            drop(i) = .true.
            call remove_records(self, drop)
        end if
    end subroutine extract_and_remove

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

        if (.not. readable(self)) return
        if (count([present(to_file), present(to_dir), present(to_string), present(to_bytes)]) /= 1) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'give exactly one of to_file, to_dir, to_string, to_bytes')
            return
        end if
        call start_entry(self, i)
        if (.not. self%err%ok()) return

        if (present(to_dir)) then
            call safe_entry_path(self%records(i)%name, rel, self%err)
            if (.not. self%err%ok()) return
            path = join_path(to_dir, rel)
            if (is_dir_name(self%records(i)%name) .or. len(rel) == 0) then
                call zip_make_dirs(path, ios)
                return
            end if
            ! A directory that cannot be made is reported when the file is created.
            call zip_make_dirs(parent_dir(path), ios)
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
            ! the buffer grows with the real output if needed, up to the
            ! declared size, so that it ends exactly full.
            allocate(sink%mem%data(max(1_int64, min(self%records(i)%usize, 16777216_int64))))
            sink%mem%expected = self%records(i)%usize
            call stream_entry(self, i, data_offset, sink)
            if (.not. self%err%ok()) return
            if (present(to_bytes)) then
                if (sink%mem%n == size(sink%mem%data, kind=int64)) then
                    call move_alloc(sink%mem%data, to_bytes)  ! no copy
                else
                    to_bytes = sink%mem%bytes()
                end if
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
            case (zip_method_zstd)
                if (r%usize > max_zstd_ratio * r%csize) then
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
            call locate_data(self, i, data_offset)
        end associate
    end subroutine prepare_entry

    !> Offset of entry i's data: checked once against its local header, then
    !> remembered (renaming changes the name the local header is checked with).
    subroutine locate_data(self, i, data_offset)
        class(zip_archive), intent(inout) :: self  !! an open archive; its error is set on failure
        integer, intent(in) :: i  !! valid 1-based entry number
        integer(int64), intent(out) :: data_offset  !! 0-based offset in the entry's file (-1 on failure)
        associate (r => self%records(i))
            if (r%data_offset < 0) then
                if (r%staged) then
                    call read_local_header(self%out_unit, self%write_pos, self%write_pos, r, data_offset, self%err)
                else
                    call read_local_header(self%unit, self%file_size, self%cd_start, r, data_offset, self%err)
                end if
                if (self%err%ok()) r%data_offset = data_offset
            end if
            data_offset = r%data_offset
        end associate
    end subroutine locate_data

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
            if (r%staged) then
                src = file_source(unit=self%out_unit, file_size=self%write_pos, offset=data_offset, remaining=r%csize)
            else
                src = file_source(unit=self%unit, file_size=self%file_size, offset=data_offset, remaining=r%csize)
            end if
            sink%expected = r%usize
            sink%total = 0
            sink%crc = 0
            sink%prog = self%prog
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
            case (zip_method_zstd)
                call zstd_decompress(src, sink, self%err)
            end select
            self%prog = sink%prog
            self%prog%base = self%prog%base + r%usize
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
        call report(self%prog, self%total, err)
    end subroutine entry_sink_put

    ! ------------------------------------------------------------------------
    ! writing
    ! ------------------------------------------------------------------------

    !> Start a new archive: entries go to a temporary file next to `filename`.
    subroutine open_for_writing(self, filename)
        class(zip_archive), intent(inout) :: self  !! a closed archive; its error is set on failure
        character(len=*), intent(in) :: filename  !! final path of the archive
        integer :: ios
        character(len=256) :: iomsg
        self%tmp_name = filename//'.zip-fortran-tmp'
        open(newunit=self%unit, file=self%tmp_name, status='replace', action='readwrite', &
             access='stream', form='unformatted', iostat=ios, iomsg=iomsg)
        if (ios /= 0) then
            call self%err%set(ZIP_ERR_IO, 'cannot create "'//self%tmp_name//'": '//trim(iomsg))
            deallocate(self%tmp_name)
            return
        end if
        self%opened = .true.
        self%out_unit = self%unit
        self%filename = filename
        self%mode = 'w'
        self%comment = ''
        self%n_records = 0
        self%write_pos = 0
        self%high_water = 0
        allocate(self%records(16))
        call build_index(self)
    end subroutine open_for_writing

    !> Add the file at `path`. Its name in the archive is `as` if given,
    !> otherwise `path` without any drive letter or leading separators.
    !> The modification time defaults to now (standard Fortran cannot read
    !> a file's timestamp).
    subroutine za_add_file(self, path, as, level, method, mtime, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'w'
        character(len=*), intent(in) :: path  !! file to add
        character(len=*), intent(in), optional :: as  !! name to give it in the archive
        integer, intent(in), optional :: level  !! 0 (store), 1 (fastest) .. 9 (deflate) or 19 (Zstandard); default 6 or 3
        integer, intent(in), optional :: method  !! zip_method_deflated (default) or zip_method_zstd
        type(zip_datetime), intent(in), optional :: mtime  !! modification time to record (default now)
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)

        type(counting_source) :: src
        type(file_source) :: fs
        character(len=:), allocatable :: given, name
        integer :: ios
        character(len=256) :: iomsg

        call self%err%clear()
        if (writable(self)) then
            if (present(as)) then
                given = as
            else
                given = default_name(path)
            end if
            call entry_name(self, given, .false., name)
            if (self%err%ok()) then
                open(newunit=fs%unit, file=path, status='old', action='read', &
                     access='stream', form='unformatted', iostat=ios, iomsg=iomsg)
                if (ios /= 0) then
                    call self%err%set(ZIP_ERR_IO, 'cannot open "'//path//'": '//trim(iomsg))
                else
                    inquire(unit=fs%unit, size=fs%file_size)
                    fs%remaining = max(fs%file_size, 0_int64)
                    src%inner = fs
                    call write_entry(self, name, src, fs%remaining, level, method, mtime)
                    close(fs%unit, iostat=ios)
                end if
            end if
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_add_file

    !> Add an entry whose contents are the characters of `str`.
    subroutine za_add_string(self, name, str, level, method, mtime, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'w'
        character(len=*), intent(in) :: name  !! entry name ('/'-separated, UTF-8)
        character(len=*), intent(in) :: str  !! the contents
        integer, intent(in), optional :: level  !! 0 (store), 1 (fastest) .. 9 (deflate) or 19 (Zstandard); default 6 or 3
        integer, intent(in), optional :: method  !! zip_method_deflated (default) or zip_method_zstd
        type(zip_datetime), intent(in), optional :: mtime  !! modification time to record (default now)
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        call add_memory(self, name, string_to_bytes(str), level, method, mtime)
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_add_string

    !> Add an entry whose contents are `bytes`.
    subroutine za_add_bytes(self, name, bytes, level, method, mtime, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'w'
        character(len=*), intent(in) :: name  !! entry name ('/'-separated, UTF-8)
        integer(int8), intent(in) :: bytes(:)  !! the contents
        integer, intent(in), optional :: level  !! 0 (store), 1 (fastest) .. 9 (deflate) or 19 (Zstandard); default 6 or 3
        integer, intent(in), optional :: method  !! zip_method_deflated (default) or zip_method_zstd
        type(zip_datetime), intent(in), optional :: mtime  !! modification time to record (default now)
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        call add_memory(self, name, bytes, level, method, mtime)
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_add_bytes

    !> Add a directory entry (a trailing '/' is added to the name if missing).
    subroutine za_add_dir(self, name, mtime, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'w'
        character(len=*), intent(in) :: name  !! directory name ('/'-separated, UTF-8)
        type(zip_datetime), intent(in), optional :: mtime  !! modification time to record (default now)
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        character(len=:), allocatable :: full
        type(central_record) :: rec
        integer(int8), allocatable :: hdr(:)

        call self%err%clear()
        if (writable(self)) then
            call entry_name(self, name, .true., full)
            if (self%err%ok()) call open_staging(self)
            if (self%err%ok()) then
                call new_record(self, full, mtime, rec)
                rec%version_needed = 20
                if (self%force_zip64 .or. rec%local_offset >= max_u32) then
                    rec%version_needed = zip64_version
                    rec%version_made_by = 3 * 256 + zip64_version
                end if
                rec%external_attr = dir_attr
                hdr = local_header_bytes(rec, self%force_zip64)
                call write_at(self, rec%local_offset, hdr)
                if (self%err%ok()) call commit_record(self, rec, rec%local_offset + size(hdr, kind=int64))
            end if
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_add_dir

    !> Set the archive comment written by `close` (at most 65535 bytes).
    subroutine za_set_comment(self, comment, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'w'
        character(len=*), intent(in) :: comment  !! the comment
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        call self%err%clear()
        if (writable(self)) then
            if (len(comment) > max_comment_len) then
                call self%err%set(ZIP_ERR_ARGUMENT, 'archive comment is longer than 65535 bytes')
            else
                self%comment = comment
                self%dirty = .true.
            end if
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_set_comment

    !> Shared part of add_string and add_bytes.
    subroutine add_memory(self, name, bytes, level, method, mtime)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'w'; its error is set on failure
        character(len=*), intent(in) :: name  !! entry name as given by the caller
        integer(int8), intent(in) :: bytes(:)  !! the contents
        integer, intent(in), optional :: level  !! compression level
        integer, intent(in), optional :: method  !! compression method
        type(zip_datetime), intent(in), optional :: mtime  !! modification time to record
        type(counting_source) :: src
        character(len=:), allocatable :: full
        call self%err%clear()
        if (.not. writable(self)) return
        call entry_name(self, name, .false., full)
        if (.not. self%err%ok()) return
        src%inner = memory_source(data=bytes)
        call write_entry(self, full, src, size(bytes, kind=int64), level, method, mtime)
    end subroutine add_memory

    !> Write one file entry: data first (compressed, or stored if that is
    !> not smaller), then its local header in front of it.
    !>
    !> The header's size must be fixed before the data is written, so whether
    !> it carries ZIP64 sizes is decided from the input size: compressed
    !> output is never more than 0.1% larger than its input, and a larger
    !> result is replaced by the stored data.
    subroutine write_entry(self, name, src, known_size, level, method, mtime)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'w'; its error is set on failure
        character(len=*), intent(in) :: name  !! validated entry name
        type(counting_source), intent(inout) :: src  !! the data, not yet read
        integer(int64), intent(in) :: known_size  !! number of bytes `src` will deliver
        integer, intent(in), optional :: level  !! compression level (default 6 for deflate, 3 for Zstandard)
        integer, intent(in), optional :: method  !! zip_method_deflated (default) or zip_method_zstd
        type(zip_datetime), intent(in), optional :: mtime  !! modification time to record
        type(central_record) :: rec
        type(archive_sink) :: sink
        integer :: lev, meth
        integer(int64) :: data_start
        logical :: local64

        meth = zip_method_deflated
        if (present(method)) meth = method
        select case (meth)
        case (zip_method_deflated)
            lev = default_level
            if (present(level)) lev = level
            if (lev < 0 .or. lev > 9) then
                call self%err%set(ZIP_ERR_ARGUMENT, 'deflate compression level must be 0 to 9, not '//itoa(lev))
                return
            end if
        case (zip_method_zstd)
            lev = default_zstd_level
            if (present(level)) lev = level
            if (lev < 0 .or. lev > max_zstd_level) then
                call self%err%set(ZIP_ERR_ARGUMENT, 'Zstandard compression level must be 0 to 19, not '//itoa(lev))
                return
            end if
        case (zip_method_stored)
            lev = 0
        case default
            call self%err%set(ZIP_ERR_ARGUMENT, 'cannot compress with method '//itoa(meth)// &
                              ' (use zip_method_stored, zip_method_deflated or zip_method_zstd)')
            return
        end select

        call begin_progress(self, known_size)
        self%prog%name = name
        call report(self%prog, 0_int64, self%err)
        if (.not. self%err%ok()) return
        src%prog = self%prog
        call open_staging(self)
        if (.not. self%err%ok()) return
        call new_record(self, name, mtime, rec)
        local64 = self%force_zip64 .or. known_size >= zip64_threshold
        data_start = rec%local_offset + local_header_size + len(rec%raw_name)
        if (local64) data_start = data_start + zip64_local_extra_size()
        sink = archive_sink(unit=self%out_unit, pos=data_start)

        if (lev > 0) then
            rec%method = meth
            if (meth == zip_method_zstd) then
                call zstd_compress(src, sink, lev, self%err, content_size=known_size)
            else
                call deflate(src, sink, lev, self%err)
            end if
            if (self%err%ok() .and. sink%pos - data_start >= src%total) then
                ! Compression did not help: start again and store the data.
                self%high_water = max(self%high_water, sink%pos)
                call rewind_source(src)
                sink%pos = data_start
                lev = 0
            end if
        end if
        if (lev == 0 .and. self%err%ok()) then
            rec%method = zip_method_stored
            call copy_source(src, sink, self%err)
        end if
        self%high_water = max(self%high_water, sink%pos)
        if (.not. self%err%ok()) return

        rec%crc = src%crc
        rec%usize = src%total
        rec%csize = sink%pos - data_start
        if (.not. local64 .and. (rec%usize >= max_u32 .or. rec%csize >= max_u32)) then
            ! Cannot happen for sources of a known size; never write a wrong header.
            call self%err%set(ZIP_ERR_IO, '"'//name//'" delivered more data than its size')
            return
        end if
        select case (rec%method)
        case (zip_method_deflated)
            rec%version_needed = 20
        case (zip_method_zstd)
            rec%version_needed = zstd_version_needed
        case default
            rec%version_needed = 10
        end select
        if (local64 .or. rec%local_offset >= max_u32) rec%version_needed = max(rec%version_needed, zip64_version)
        if (rec%version_needed > 20) rec%version_made_by = 3 * 256 + rec%version_needed
        rec%external_attr = file_attr
        call write_at(self, rec%local_offset, local_header_bytes(rec, local64))
        if (self%err%ok()) call commit_record(self, rec, sink%pos)
    end subroutine write_entry

    !> Fill in the parts of a new record that do not depend on its data.
    subroutine new_record(self, name, mtime, rec)
        class(zip_archive), intent(in) :: self  !! an archive open in mode 'w'
        character(len=*), intent(in) :: name  !! validated entry name
        type(zip_datetime), intent(in), optional :: mtime  !! modification time (default now)
        type(central_record), intent(out) :: rec  !! the record
        type(zip_datetime) :: t
        integer :: v(8), i
        if (present(mtime)) then
            t = mtime
        else
            call date_and_time(values=v)
            t = zip_datetime(year=v(1), month=v(2), day=v(3), hour=v(5), minute=v(6), second=v(7))
        end if
        call datetime_to_dos(t, rec%dos_time, rec%dos_date)
        rec%name = name
        rec%raw_name = name
        rec%comment = ''
        rec%raw_comment = ''
        rec%version_made_by = version_made_by
        rec%flags = 0
        do i = 1, len(name)
            if (iachar(name(i:i)) > 127) then
                rec%flags = ibset(rec%flags, flag_utf8)
                exit
            end if
        end do
        rec%method = zip_method_stored
        rec%local_offset = self%write_pos
        allocate(rec%extra(0))
    end subroutine new_record

    !> Append a finished record and move the write position past its data.
    subroutine commit_record(self, rec, end_pos)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'w'
        type(central_record), intent(in) :: rec  !! the finished record
        integer(int64), intent(in) :: end_pos  !! 0-based offset just past the entry's data
        type(central_record), allocatable :: tmp(:)
        if (self%n_records == size(self%records)) then
            ! max(): an archive opened in mode 'a' with no entries has size 0
            allocate(tmp(max(16, 2 * size(self%records))))
            tmp(1:self%n_records) = self%records(1:self%n_records)
            call move_alloc(tmp, self%records)
        end if
        self%n_records = self%n_records + 1
        self%records(self%n_records) = rec
        if (self%mode == 'a') then
            self%records(self%n_records)%staged = .true.
            self%dirty = .true.
        end if
        call index_insert(self, self%n_records)
        self%write_pos = end_pos
        self%high_water = max(self%high_water, end_pos)
    end subroutine commit_record

    !> Check and normalize a name for a new entry: '\' becomes '/', '.' and
    !> empty components are dropped, directories end with '/'. Unsafe names,
    !> duplicates and too many entries are errors.
    subroutine entry_name(self, name, is_dir, full, ignore)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'w' or 'a'; its error is set on failure
        character(len=*), intent(in) :: name  !! name given by the caller
        logical, intent(in) :: is_dir  !! the entry is a directory
        character(len=:), allocatable, intent(out) :: full  !! the normalized name
        integer, intent(in), optional :: ignore  !! entry that may already have this name (when renaming it)
        integer :: same
        character(len=:), allocatable :: rel
        call safe_entry_path(name, rel, self%err)
        if (.not. self%err%ok()) return
        if (len(rel) == 0) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'entry name "'//name//'" has no file name in it')
            return
        end if
        if (is_dir) then
            full = rel//'/'
        else if (is_dir_name(name)) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'file name "'//name//'" ends with ''/''; use add_dir for directories')
            return
        else
            full = rel
        end if
        if (len(full) > max_u16) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'entry name is longer than 65535 bytes')
        else if (self%find(full) /= 0) then
            same = -1
            if (present(ignore)) same = ignore
            if (self%find(full) /= same) &
                call self%err%set(ZIP_ERR_ARGUMENT, 'the archive already has an entry "'//full//'"')
        else if (self%n_records >= 1073741823) then
            call self%err%set(ZIP_ERR_LIMIT, 'too many entries')
        end if
    end subroutine entry_name

    !> Name for `add_file` without `as`: the path minus any drive letter and
    !> leading separators.
    pure function default_name(path) result(name)
        character(len=*), intent(in) :: path  !! file path as given
        character(len=:), allocatable :: name
        integer :: i
        i = 1
        if (len(path) >= 2) then
            if (path(2:2) == ':') i = 3
        end if
        do while (i <= len(path))
            if (path(i:i) /= '/' .and. path(i:i) /= '\') exit
            i = i + 1
        end do
        name = path(i:)
    end function default_name

    !> Write the central directory and end record (preceded by the ZIP64 end
    !> record and locator when needed), then move the archive into place.
    subroutine finish_writing(self)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'w'; its error is set on failure
        type(memory_sink) :: cd
        integer(int64) :: cd_offset, end_pos
        integer :: ios
        character(len=256) :: iomsg

        cd_offset = self%write_pos
        call archive_end(self, self%records(1:self%n_records), cd_offset, cd)
        if (self%err%ok() .and. cd%n > 0) call write_at(self, cd_offset, cd%data(1:cd%n))
        end_pos = cd_offset + cd%n
        if (self%err%ok()) then
            close(self%unit, iostat=ios, iomsg=iomsg)
            if (ios /= 0) call self%err%set(ZIP_ERR_IO, 'cannot write "'//self%tmp_name//'": '//trim(iomsg))
        else
            close(self%unit, status='delete', iostat=ios)
        end if
        self%opened = .false.
        if (.not. self%err%ok()) return

        ! A failed entry may have left bytes beyond the end; Fortran cannot
        ! truncate a file, so copy the good part to a fresh one.
        if (self%high_water > end_pos) call truncate_copy(self, end_pos)
        if (.not. self%err%ok()) return

        call zip_replace_file(self%tmp_name, self%filename, ios)
        if (ios /= 0) then
            call self%err%set(ZIP_ERR_IO, 'cannot rename "'//self%tmp_name//'" to "'//self%filename//'"')
            call zip_delete_file(self%tmp_name, ios)
        end if
    end subroutine finish_writing

    !> Central directory for `recs`, then the ZIP64 end record and locator
    !> if needed, then the end record: everything after the entries.
    subroutine archive_end(self, recs, cd_offset, cd)
        class(zip_archive), intent(inout) :: self  !! the archive (comment, ZIP64 option); error set on failure
        type(central_record), intent(in) :: recs(:)  !! the entries, in order
        integer(int64), intent(in) :: cd_offset  !! where the central directory will start
        type(memory_sink), intent(out) :: cd  !! receives the bytes
        integer(int64) :: cd_size, n
        integer :: i
        n = size(recs)
        do i = 1, size(recs)
            call cd%put(central_header_bytes(recs(i), self%force_zip64), self%err)
            if (.not. self%err%ok()) return
        end do
        cd_size = cd%n
        if (self%force_zip64 .or. n >= max_u16 .or. cd_size >= max_u32 .or. cd_offset >= max_u32) &
            call cd%put(zip64_end_bytes(n, cd_size, cd_offset), self%err)
        if (self%err%ok()) call cd%put(eocd_bytes(n, cd_size, cd_offset, self%comment), self%err)
    end subroutine archive_end

    !> Replace the (closed) temporary file with its first `n` bytes.
    subroutine truncate_copy(self, n)
        class(zip_archive), intent(inout) :: self  !! an archive whose temporary file is closed; error set on failure
        integer(int64), intent(in) :: n  !! number of bytes to keep
        character(len=:), allocatable :: tmp2
        integer(int8), allocatable :: buf(:)
        integer(int64) :: done
        integer :: uin, uout, k, ios
        character(len=256) :: iomsg

        tmp2 = self%tmp_name//'2'
        open(newunit=uin, file=self%tmp_name, status='old', action='read', &
             access='stream', form='unformatted', iostat=ios, iomsg=iomsg)
        if (ios == 0) open(newunit=uout, file=tmp2, status='replace', action='write', &
                           access='stream', form='unformatted', iostat=ios, iomsg=iomsg)
        if (ios /= 0) then
            call self%err%set(ZIP_ERR_IO, 'cannot copy the new archive: '//trim(iomsg))
            close(uin, iostat=k)
            call zip_delete_file(self%tmp_name, k)
            return
        end if
        allocate(buf(zip_chunk_size))
        done = 0
        do while (done < n .and. ios == 0)
            k = int(min(int(zip_chunk_size, int64), n - done))
            read(uin, pos=done + 1, iostat=ios, iomsg=iomsg) buf(1:k)
            if (ios == 0) write(uout, iostat=ios, iomsg=iomsg) buf(1:k)
            done = done + k
        end do
        if (ios == 0) close(uout, iostat=ios, iomsg=iomsg)
        if (ios /= 0) then
            call self%err%set(ZIP_ERR_IO, 'cannot copy the new archive: '//trim(iomsg))
            close(uout, status='delete', iostat=k)
        end if
        close(uin, status='delete', iostat=k)
        if (self%err%ok()) then
            call zip_rename_file(tmp2, self%tmp_name, ios)
            if (ios /= 0) then
                call self%err%set(ZIP_ERR_IO, 'cannot rename "'//tmp2//'"')
                call zip_delete_file(tmp2, k)
            end if
        end if
    end subroutine truncate_copy

    !> Write `bytes` to the archive file at 0-based offset `pos`.
    subroutine write_at(self, pos, bytes)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'w'; its error is set on failure
        integer(int64), intent(in) :: pos  !! 0-based offset
        integer(int8), intent(in) :: bytes(:)  !! data to write
        integer :: ios
        character(len=256) :: iomsg
        write(self%out_unit, pos=pos + 1, iostat=ios, iomsg=iomsg) bytes
        if (ios /= 0) call self%err%set(ZIP_ERR_IO, 'cannot write "'//self%tmp_name//'": '//trim(iomsg))
    end subroutine write_at

    !> True if the archive is open for writing; otherwise sets the error.
    logical function writable(self)
        class(zip_archive), intent(inout) :: self  !! the archive; its error is set if it cannot be written
        writable = .false.
        if (.not. self%opened) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is not open')
        else if (self%mode /= 'w' .and. self%mode /= 'a') then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is not open for writing (mode ''w'' or ''a'')')
        else
            writable = .true.
        end if
    end function writable

    !> Copy everything left in `src` to `sink` unchanged.
    subroutine copy_source(src, sink, err)
        type(counting_source), intent(inout) :: src  !! the data
        type(archive_sink), intent(inout) :: sink  !! where it goes
        type(zip_error), intent(inout) :: err  !! set on failure
        integer(int8), allocatable :: buf(:)
        integer :: n
        allocate(buf(zip_chunk_size))
        do
            call src%read(buf, n, err)
            if (.not. err%ok() .or. n == 0) exit
            call sink%put(buf(1:n), err)
            if (.not. err%ok()) exit
        end do
    end subroutine copy_source

    !> Go back to the start of the data, forgetting what was counted.
    subroutine rewind_source(src)
        type(counting_source), intent(inout) :: src  !! a source of a kind that can restart
        select type (s => src%inner)
        type is (file_source)
            s%offset = 0
            s%remaining = max(s%file_size, 0_int64)
        type is (memory_source)
            s%pos = 0
        end select
        src%total = 0
        src%crc = 0
    end subroutine rewind_source

    !> Read from the wrapped source, counting bytes and updating the CRC.
    subroutine counting_source_read(self, buf, n, err)
        class(counting_source), intent(inout) :: self  !! the source
        integer(int8), intent(out) :: buf(:)  !! receives the bytes
        integer, intent(out) :: n  !! number of bytes read into buf(1:n)
        type(zip_error), intent(inout) :: err  !! set on failure
        call self%inner%read(buf, n, err)
        if (n > 0) then
            self%crc = crc32_update(self%crc, buf(1:n))
            self%total = self%total + n
            call report(self%prog, self%total, err)
        end if
    end subroutine counting_source_read

    !> Write data into the archive file and advance the position.
    subroutine archive_sink_put(self, data, err)
        class(archive_sink), intent(inout) :: self  !! the sink
        integer(int8), intent(in) :: data(:)  !! bytes to write
        type(zip_error), intent(inout) :: err  !! set on failure
        integer :: ios
        character(len=256) :: iomsg
        if (size(data) == 0) return
        write(self%unit, pos=self%pos + 1, iostat=ios, iomsg=iomsg) data
        if (ios /= 0) then
            call err%set(ZIP_ERR_IO, 'cannot write the archive: '//trim(iomsg))
            return
        end if
        self%pos = self%pos + size(data)
    end subroutine archive_sink_put

    ! ------------------------------------------------------------------------
    ! modifying (mode 'a')
    ! ------------------------------------------------------------------------

    !> Remove the entry called `name`. Later entries move down one index.
    subroutine za_remove(self, name, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'a'
        character(len=*), intent(in) :: name  !! exact name of the entry to remove
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        logical, allocatable :: drop(:)
        integer :: i
        call self%err%clear()
        if (modifiable(self)) then
            i = self%find(name)
            if (i == 0) then
                call self%err%set(ZIP_ERR_NOT_FOUND, '"'//name//'"')
            else
                allocate(drop(self%n_records), source=.false.)
                drop(i) = .true.
                call remove_records(self, drop)
            end if
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_remove

    !> Give the entry called `old` the name `new` (normalized and checked like
    !> a name for a new entry). A directory entry keeps its trailing '/';
    !> entries inside it are not renamed.
    subroutine za_rename(self, old, new, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'a'
        character(len=*), intent(in) :: old  !! exact current name
        character(len=*), intent(in) :: new  !! new name
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        character(len=:), allocatable :: full
        integer(int64) :: data_offset
        integer :: i, k
        call self%err%clear()
        if (modifiable(self)) then
            i = self%find(old)
            if (i == 0) then
                call self%err%set(ZIP_ERR_NOT_FOUND, '"'//old//'"')
            else
                call entry_name(self, new, is_dir_name(old), full, ignore=i)
                ! The local header is checked against the old name, once.
                if (self%err%ok()) call locate_data(self, i, data_offset)
                if (.not. self%err%ok()) then
                    continue
                else if (.not. same_name(full, old)) then
                    associate (r => self%records(i))
                        r%name = full
                        r%raw_name = full
                        do k = 1, len(full)
                            if (iachar(full(k:k)) > 127 .and. .not. btest(r%flags, flag_utf8)) then
                                ! Now UTF-8: the comment must be stored as UTF-8 too.
                                r%flags = ibset(r%flags, flag_utf8)
                                r%raw_comment = r%comment
                                exit
                            end if
                        end do
                    end associate
                    deallocate(self%hash_slots)
                    call build_index(self)
                    self%dirty = .true.
                end if
            end if
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_rename

    !> Write all changes to the file now and keep the archive open, in mode
    !> 'a'. In mode 'a', on failure the file is as it was and the edits are
    !> still pending; in mode 'w' a failure closes the archive, as `close` does.
    subroutine za_commit(self, stat, errmsg)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'a' or 'w'
        integer, intent(out), optional :: stat  !! ZIP_OK on success, otherwise a ZIP_ERR_* code
        character(len=:), allocatable, intent(out), optional :: errmsg  !! description of the error (allocated only on failure)
        character(len=:), allocatable :: filename
        integer(int64) :: max_entry, max_total
        logical :: force
        call self%err%clear()
        if (.not. self%opened) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is not open')
        else if (self%mode == 'r') then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is open read-only (mode ''r'')')
        else if (self%mode == 'w' .or. self%dirty) then
            filename = self%filename
            force = self%force_zip64
            max_entry = self%max_entry_size
            max_total = self%max_total_size
            if (self%mode == 'w') then
                call finish_writing(self)
            else
                call rewrite_archive(self)
            end if
            if (self%err%ok()) then
                ! Start again from the file just written.
                call close_quietly(self)
                call self%open(filename, mode='a', force_zip64=force)
                self%max_entry_size = max_entry
                self%max_total_size = max_total
            else if (self%mode == 'w' .or. .not. self%opened) then
                call close_quietly(self)
            end if
        end if
        call zip_error_report(self%err, stat, errmsg)
    end subroutine za_commit

    !> True if the archive is open in mode 'a'; otherwise sets the error.
    logical function modifiable(self)
        class(zip_archive), intent(inout) :: self  !! the archive; its error is set if it cannot be modified
        modifiable = .false.
        if (.not. self%opened) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is not open')
        else if (self%mode /= 'a') then
            call self%err%set(ZIP_ERR_ARGUMENT, 'removing and renaming entries needs mode ''a''')
        else
            modifiable = .true.
        end if
    end function modifiable

    !> Delete the records marked in `drop` and rebuild the name index.
    subroutine remove_records(self, drop)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'a'
        logical, intent(in) :: drop(:)  !! drop(i) removes record i (size n_records)
        integer :: i, k
        if (.not. any(drop)) return
        k = 0
        do i = 1, self%n_records
            if (drop(i)) cycle
            k = k + 1
            if (k /= i) self%records(k) = self%records(i)
        end do
        self%n_records = k
        deallocate(self%hash_slots)
        call build_index(self)
        self%dirty = .true.
    end subroutine remove_records

    !> In mode 'a', open the staging file that added entries are written to.
    subroutine open_staging(self)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'w' or 'a'; error set on failure
        integer :: ios
        character(len=256) :: iomsg
        if (self%mode /= 'a' .or. self%staging) return
        self%tmp_name = self%filename//'.zip-fortran-new'
        open(newunit=self%out_unit, file=self%tmp_name, status='replace', action='readwrite', &
             access='stream', form='unformatted', iostat=ios, iomsg=iomsg)
        if (ios /= 0) then
            call self%err%set(ZIP_ERR_IO, 'cannot create "'//self%tmp_name//'": '//trim(iomsg))
            return
        end if
        self%staging = .true.
        self%write_pos = 0
        self%high_water = 0
    end subroutine open_staging

    !> Write the edited archive to a new file and put it in place of the
    !> original. Each entry gets a fresh local header (current name, no
    !> data descriptor, no local extra field) followed by its compressed
    !> data copied unchanged. If this fails before the original is replaced,
    !> nothing on disk has changed and the archive's state is as before.
    subroutine rewrite_archive(self)
        class(zip_archive), intent(inout) :: self  !! an archive open in mode 'a'; its error is set on failure
        type(central_record), allocatable :: recs(:)
        type(memory_sink) :: tail
        integer(int8), allocatable :: hdr(:), buf(:)
        integer(int64) :: pos, data_offset, done, src_size
        character(len=:), allocatable :: out_name
        character(len=256) :: iomsg
        integer :: i, u, ios, k, src_unit
        logical :: local64

        out_name = self%filename//'.zip-fortran-tmp'
        open(newunit=u, file=out_name, status='replace', action='write', &
             access='stream', form='unformatted', iostat=ios, iomsg=iomsg)
        if (ios /= 0) then
            call self%err%set(ZIP_ERR_IO, 'cannot create "'//out_name//'": '//trim(iomsg))
            return
        end if
        allocate(buf(zip_chunk_size))
        ios = 0
        pos = 0
        do i = 1, self%n_records
            call locate_data(self, i, data_offset)
            if (.not. self%err%ok()) then
                self%err%message = self%err%message//' (reading "'//self%records(i)%name//'")'
                exit
            end if
        end do
        if (self%err%ok()) then
            recs = self%records(1:self%n_records)
            call begin_progress(self, sum(recs%csize))
        end if
        do i = 1, self%n_records
            if (.not. self%err%ok()) exit
            self%prog%name = recs(i)%name
            call report(self%prog, 0_int64, self%err)
            if (.not. self%err%ok()) exit
            associate (r => recs(i))
                if (r%staged) then
                    src_unit = self%out_unit
                    src_size = self%write_pos
                else
                    src_unit = self%unit
                    src_size = self%file_size
                end if
                data_offset = r%data_offset
                local64 = self%force_zip64 .or. r%usize >= max_u32 .or. r%csize >= max_u32
                r%flags = ibclr(r%flags, flag_data_descriptor)
                if (local64 .or. pos >= max_u32) then
                    r%version_needed = max(r%version_needed, zip64_version)
                    if (iand(r%version_made_by, 255) < zip64_version) &
                        r%version_made_by = iand(r%version_made_by, 65280) + zip64_version
                end if
                hdr = local_header_bytes(r, local64)
                write(u, pos=pos + 1, iostat=ios, iomsg=iomsg) hdr
                r%local_offset = pos
                pos = pos + size(hdr)
                r%data_offset = pos
                r%staged = .false.
                done = 0
                do while (done < r%csize .and. ios == 0 .and. self%err%ok())
                    k = int(min(int(zip_chunk_size, int64), r%csize - done))
                    call read_at(src_unit, src_size, data_offset + done, buf(1:k), self%err)
                    if (self%err%ok()) write(u, iostat=ios, iomsg=iomsg) buf(1:k)
                    done = done + k
                    if (ios == 0) call report(self%prog, done, self%err)
                end do
                self%prog%base = self%prog%base + r%csize
                pos = pos + r%csize
            end associate
            if (ios /= 0) call self%err%set(ZIP_ERR_IO, 'cannot write "'//out_name//'": '//trim(iomsg))
            if (.not. self%err%ok()) self%err%message = self%err%message//' (copying "'//recs(i)%name//'")'
        end do
        if (self%err%ok()) call archive_end(self, recs, pos, tail)
        if (self%err%ok()) then
            write(u, pos=pos + 1, iostat=ios, iomsg=iomsg) tail%data(1:tail%n)
            if (ios == 0) close(u, iostat=ios, iomsg=iomsg)
            if (ios /= 0) call self%err%set(ZIP_ERR_IO, 'cannot write "'//out_name//'": '//trim(iomsg))
        end if
        if (.not. self%err%ok()) then
            close(u, status='delete', iostat=ios)
            return
        end if

        ! The original must be closed before it can be replaced (Windows).
        close(self%unit, iostat=ios)
        call zip_replace_file(out_name, self%filename, ios)
        if (ios /= 0) then
            call self%err%set(ZIP_ERR_IO, 'cannot rename "'//out_name//'" to "'//self%filename//'"')
            call zip_delete_file(out_name, ios)
        end if
        ! Either way the old unit is gone: reopen what is now at filename.
        open(newunit=self%unit, file=self%filename, status='old', action='read', &
             access='stream', form='unformatted', iostat=ios)
        if (ios /= 0) then
            self%opened = .false.
            if (self%err%ok()) call self%err%set(ZIP_ERR_IO, 'cannot reopen "'//self%filename//'"')
        end if
        if (self%err%ok()) then
            self%records(1:self%n_records) = recs
            inquire(unit=self%unit, size=self%file_size)
            self%cd_start = pos
            self%dirty = .false.
        end if
    end subroutine rewrite_archive

    ! ------------------------------------------------------------------------
    ! helpers
    ! ------------------------------------------------------------------------

    !> Start reporting a new operation of `total` bytes.
    subroutine begin_progress(self, total)
        class(zip_archive), intent(inout) :: self  !! the archive
        integer(int64), intent(in) :: total  !! bytes the operation processes in all
        self%prog = progress_state(to=self%progress, name='', total=total)
    end subroutine begin_progress

    !> Report the start of entry i (extraction and testing).
    subroutine start_entry(self, i)
        class(zip_archive), intent(inout) :: self  !! the archive; its error is set if the operation is cancelled
        integer, intent(in) :: i  !! valid 1-based entry number
        self%prog%name = self%records(i)%name
        call report(self%prog, 0_int64, self%err)
    end subroutine start_entry

    !> Tell the progress object (if any) that `done` bytes of the current
    !> entry are done, and fail with ZIP_ERR_CANCELLED if it says to stop.
    !> Nothing is reported once the operation has failed.
    subroutine report(prog, done, err)
        type(progress_state), intent(inout) :: prog  !! the operation
        integer(int64), intent(in) :: done  !! bytes of the current entry processed so far
        type(zip_error), intent(inout) :: err  !! set to ZIP_ERR_CANCELLED on cancellation
        logical :: cancel
        if (.not. associated(prog%to) .or. .not. err%ok()) return
        prog%reported = max(prog%reported, prog%base + done)
        cancel = .false.
        call prog%to%update(prog%name, prog%reported, prog%total, cancel)
        if (cancel) call err%set(ZIP_ERR_CANCELLED, 'stopped by the progress object')
    end subroutine report

    !> True if the archive is open for reading; otherwise sets the error.
    logical function readable(self)
        class(zip_archive), intent(inout) :: self  !! the archive; its error is set if it cannot be read
        readable = .false.
        if (.not. self%opened) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is not open')
        else if (self%mode == 'w') then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is open in mode ''w''; close it and reopen it to read')
        else
            readable = .true.
        end if
    end function readable

    !> True if the archive is open and `index` names an entry; otherwise sets the error.
    logical function check_index(self, index) result(ok)
        class(zip_archive), intent(inout) :: self  !! the archive; its error is set if the index is not usable
        integer, intent(in) :: index  !! 1-based entry number to check
        ok = .false.
        if (.not. self%opened) then
            call self%err%set(ZIP_ERR_ARGUMENT, 'archive is not open')
        else if (index < 1 .or. index > self%n_records) then
            call self%err%set(ZIP_ERR_NOT_FOUND, 'index '//itoa(index)//' (archive has '//itoa(self%n_records)//' entries)')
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

        n = self%n_records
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
        do while (n < 2 * self%n_records)
            n = 2 * n
        end do
        allocate(self%hash_slots(0:n-1), source=0)
        mask = n - 1
        do i = 1, self%n_records
            slot = iand(name_hash(self%records(i)%name), mask)
            do
                if (self%hash_slots(slot) == 0) exit
                if (same_name(self%records(self%hash_slots(slot))%name, self%records(i)%name)) exit
                slot = iand(slot + 1, mask)
            end do
            self%hash_slots(slot) = i    ! duplicates: later entry replaces earlier
        end do
    end subroutine build_index

    !> Add record i to the name index, rebuilding it when it gets half full.
    subroutine index_insert(self, i)
        class(zip_archive), intent(inout) :: self  !! the archive
        integer, intent(in) :: i  !! record to index (normally the newest)
        integer :: slot, mask
        if (allocated(self%hash_slots)) then
            if (2 * self%n_records <= size(self%hash_slots)) then
                mask = size(self%hash_slots) - 1
                slot = iand(name_hash(self%records(i)%name), mask)
                do
                    if (self%hash_slots(slot) == 0) exit
                    if (same_name(self%records(self%hash_slots(slot))%name, self%records(i)%name)) exit
                    slot = iand(slot + 1, mask)
                end do
                self%hash_slots(slot) = i
                return
            end if
            deallocate(self%hash_slots)
        end if
        call build_index(self)
    end subroutine index_insert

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
