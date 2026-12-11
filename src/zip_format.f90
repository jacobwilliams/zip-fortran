!> ZIP records: parsing, validation, serialization and DOS date/time conversion.
!>
!> ZIP64 (APPNOTE 4.5): a ZIP64 end record, found through a locator just
!> before the end record, holds 64-bit entry counts and central directory
!> size and offset. A field holding its 16- or 32-bit maximum (0xFFFF or
!> 0xFFFFFFFF) is then found in the entry's ZIP64 extra field (id 0x0001),
!> which lists only the fields so marked, in the order uncompressed size,
!> compressed size, local header offset, disk number.
!>
!> Every length and offset read from an archive is untrusted. Each is checked
!> against the buffer or file it points into before use; a failed check is a
!> ZIP_ERR_FORMAT error, never an out-of-bounds access.
module zip_format
    use zip_kinds
    use zip_errors, only: zip_error, ZIP_ERR_FORMAT, ZIP_ERR_NOT_ZIP, ZIP_ERR_UNSUPPORTED
    use zip_bytes, only: get_u16, get_u32, get_u64, put_u16, put_u32, put_u64, read_at, &
                         bytes_to_string, string_to_bytes
    use zip_path, only: cp437_to_utf8
    implicit none
    private

    !> A calendar date and time, as stored in ZIP (local time, 2-second resolution).
    type, public :: zip_datetime
        integer :: year   = 1980
        integer :: month  = 1
        integer :: day    = 1
        integer :: hour   = 0
        integer :: minute = 0
        integer :: second = 0
    end type zip_datetime

    !> End-of-central-directory record, with any ZIP64 end record's values applied.
    type, public :: eocd_record
        integer(int64) :: offset = 0           !! 0-based position of the record in the file
        integer(int64) :: cd_end = 0           !! 0-based position where the central directory ends
        integer(int64) :: disk = 0
        integer(int64) :: cd_disk = 0
        integer(int64) :: entries_on_disk = 0
        integer(int64) :: entries_total = 0
        integer(int64) :: cd_size = 0
        integer(int64) :: cd_offset = 0        !! as stored (before any prefix correction)
        logical :: zip64 = .false.             !! values came from a ZIP64 end record
        character(len=:), allocatable :: comment
    end type eocd_record

    !> Header ID of the ZIP64 extended information extra field.
    integer, parameter :: zip64_extra_id = 1
    !> Version needed to extract ZIP64 entries (APPNOTE 4.5).
    integer, parameter, public :: zip64_version = 45

    !> Central directory file header.
    type, public :: central_record
        integer :: version_made_by = 0
        integer :: version_needed = 0
        integer :: flags = 0
        integer :: method = 0
        integer :: dos_time = 0
        integer :: dos_date = 0
        integer(int64) :: crc = 0
        integer(int64) :: csize = 0            !! compressed size
        integer(int64) :: usize = 0            !! uncompressed size
        integer :: disk_start = 0
        integer :: internal_attr = 0
        integer(int64) :: external_attr = 0
        integer(int64) :: local_offset = 0     !! 0-based, already corrected for any prefix
        character(len=:), allocatable :: name      !! UTF-8 name (converted from CP437 if not flagged UTF-8)
        character(len=:), allocatable :: raw_name  !! name bytes exactly as stored
        character(len=:), allocatable :: comment   !! UTF-8 comment (converted like the name)
        character(len=:), allocatable :: raw_comment  !! comment bytes exactly as stored
        integer(int8), allocatable :: extra(:)
        integer(int64) :: data_offset = -1     !! 0-based offset of the data once its local header is checked
        logical :: staged = .false.            !! data is in the staging file of a modified archive
    end type central_record

    public :: dos_to_datetime, datetime_to_dos
    public :: find_eocd
    public :: parse_central_directory
    public :: read_local_header
    public :: local_header_bytes, central_header_bytes, eocd_bytes, zip64_end_bytes
    public :: zip64_local_extra_size

contains

    ! ------------------------------------------------------------------------
    ! DOS date/time
    ! ------------------------------------------------------------------------

    !> Decode a DOS time and date into a calendar date/time.
    pure function dos_to_datetime(dos_time, dos_date) result(dt)
        integer, intent(in) :: dos_time  !! DOS time: hour<<11 | minute<<5 | second/2
        integer, intent(in) :: dos_date  !! DOS date: (year-1980)<<9 | month<<5 | day
        type(zip_datetime) :: dt
        dt%second = 2 * iand(dos_time, 31)
        dt%minute = iand(shiftr(dos_time, 5), 63)
        dt%hour   = iand(shiftr(dos_time, 11), 31)
        dt%day    = iand(dos_date, 31)
        dt%month  = iand(shiftr(dos_date, 5), 15)
        dt%year   = 1980 + iand(shiftr(dos_date, 9), 127)
    end function dos_to_datetime

    !> Encode a date/time in DOS format. Years outside 1980..2107 are clamped,
    !> and seconds are rounded down to an even number (DOS resolution).
    pure subroutine datetime_to_dos(dt, dos_time, dos_date)
        type(zip_datetime), intent(in) :: dt  !! date/time to encode
        integer, intent(out) :: dos_time  !! DOS time: hour<<11 | minute<<5 | second/2
        integer, intent(out) :: dos_date  !! DOS date: (year-1980)<<9 | month<<5 | day
        integer :: year
        year = min(max(dt%year, 1980), 2107)
        dos_date = ior(ior(shiftl(year - 1980, 9), shiftl(min(max(dt%month, 1), 12), 5)), min(max(dt%day, 1), 31))
        dos_time = ior(ior(shiftl(min(max(dt%hour, 0), 23), 11), shiftl(min(max(dt%minute, 0), 59), 5)), &
                       min(max(dt%second, 0), 59) / 2)
    end subroutine datetime_to_dos

    ! ------------------------------------------------------------------------
    ! End of central directory
    ! ------------------------------------------------------------------------

    !> Locate and parse the end-of-central-directory record.
    !>
    !> The record is at most 22 + 65535 bytes from the end of the file. We
    !> search backwards for its signature, preferring a record whose comment
    !> ends exactly at end of file; failing that, the last one whose comment
    !> fits (tolerates trailing junk).
    subroutine find_eocd(unit, file_size, eocd, err)
        integer, intent(in) :: unit  !! unit of the archive, open for unformatted stream reading
        integer(int64), intent(in) :: file_size  !! size of the archive file in bytes
        type(eocd_record), intent(out) :: eocd  !! the record found
        type(zip_error), intent(inout) :: err  !! set on failure

        integer(int8), allocatable :: tail(:)
        integer(int8) :: loc(zip64_locator_size)
        integer(int64) :: tail_start
        integer :: n, p, found, clen

        if (file_size < eocd_size) then
            call err%set(ZIP_ERR_NOT_ZIP, 'file is too small to be a ZIP archive')
            return
        end if

        n = int(min(file_size, int(eocd_size + max_comment_len, int64)))
        tail_start = file_size - n
        allocate(tail(n))
        call read_at(unit, file_size, tail_start, tail, err)
        if (.not. err%ok()) return

        found = 0
        ! Pass 1: comment ends exactly at end of file.
        do p = n - eocd_size + 1, 1, -1
            if (get_u32(tail, p) /= sig_eocd) cycle
            if (p - 1 + eocd_size + get_u16(tail, p + 20) == n) then
                found = p
                exit
            end if
        end do
        ! Pass 2: comment fits, with junk after it.
        if (found == 0) then
            do p = n - eocd_size + 1, 1, -1
                if (get_u32(tail, p) /= sig_eocd) cycle
                if (p - 1 + eocd_size + get_u16(tail, p + 20) <= n) then
                    found = p
                    exit
                end if
            end do
        end if
        if (found == 0) then
            call err%set(ZIP_ERR_NOT_ZIP, 'no end-of-central-directory record')
            return
        end if

        p = found
        eocd%offset          = tail_start + p - 1
        eocd%disk            = get_u16(tail, p + 4)
        eocd%cd_disk         = get_u16(tail, p + 6)
        eocd%entries_on_disk = get_u16(tail, p + 8)
        eocd%entries_total   = get_u16(tail, p + 10)
        eocd%cd_size         = get_u32(tail, p + 12)
        eocd%cd_offset       = get_u32(tail, p + 16)
        clen                 = get_u16(tail, p + 20)
        eocd%comment         = bytes_to_string(tail(p + eocd_size : p + eocd_size + clen - 1))

        eocd%cd_end          = eocd%offset

        ! ZIP64: a locator immediately before the end record points to the
        ! ZIP64 end record, whose values replace the ones above.
        if (eocd%offset >= zip64_locator_size) then
            call read_at(unit, file_size, eocd%offset - zip64_locator_size, loc, err)
            if (.not. err%ok()) return
            if (get_u32(loc, 1) == sig_zip64_locator) then
                call read_zip64_end(unit, file_size, loc, eocd, err)
                if (.not. err%ok()) return
            end if
        end if

        if (eocd%disk /= 0 .or. eocd%cd_disk /= 0 .or. eocd%entries_on_disk /= eocd%entries_total) then
            call err%set(ZIP_ERR_UNSUPPORTED, 'multi-disk (split) archives are not supported')
            return
        end if
    end subroutine find_eocd

    !> Read the ZIP64 end record that the locator `loc` points to, and
    !> replace the counts, sizes and offsets in `eocd` with its values.
    !>
    !> The record must end exactly where the locator starts. It is looked for
    !> at the offset the locator gives and, failing that, at the position it
    !> must have if data was prepended to the archive.
    subroutine read_zip64_end(unit, file_size, loc, eocd, err)
        integer, intent(in) :: unit  !! unit of the archive, open for unformatted stream reading
        integer(int64), intent(in) :: file_size  !! size of the archive file in bytes
        integer(int8), intent(in) :: loc(:)  !! the ZIP64 end-of-central-directory locator
        type(eocd_record), intent(inout) :: eocd  !! the end record; updated from the ZIP64 record
        type(zip_error), intent(inout) :: err  !! set on failure

        integer(int8) :: hdr(zip64_eocd_size)
        integer(int64) :: loc_pos, stored_pos, actual_pos, rec_size
        integer(int64) :: vals(4)

        if (get_u32(loc, 5) /= 0 .or. get_u32(loc, 17) > 1) then
            call err%set(ZIP_ERR_UNSUPPORTED, 'multi-disk (split) archives are not supported')
            return
        end if
        loc_pos = eocd%offset - zip64_locator_size
        stored_pos = get_u64(loc, 9)
        actual_pos = -1
        if (stored_pos >= 0 .and. stored_pos <= loc_pos - zip64_eocd_size) then
            call read_at(unit, file_size, stored_pos, hdr, err)
            if (.not. err%ok()) return
            if (get_u32(hdr, 1) == sig_zip64_eocd) actual_pos = stored_pos
        end if
        if (actual_pos < 0 .and. loc_pos >= zip64_eocd_size) then
            call read_at(unit, file_size, loc_pos - zip64_eocd_size, hdr, err)
            if (.not. err%ok()) return
            if (get_u32(hdr, 1) == sig_zip64_eocd) actual_pos = loc_pos - zip64_eocd_size
        end if
        if (actual_pos < 0) then
            call err%set(ZIP_ERR_FORMAT, 'ZIP64 end record not found where its locator says')
            return
        end if
        rec_size = get_u64(hdr, 5)
        if (rec_size < zip64_eocd_size - 12 .or. rec_size /= loc_pos - actual_pos - 12) then
            call err%set(ZIP_ERR_FORMAT, 'ZIP64 end record has a bad size')
            return
        end if
        vals = [get_u64(hdr, 25), get_u64(hdr, 33), get_u64(hdr, 41), get_u64(hdr, 49)]
        if (any(vals < 0)) then
            call err%set(ZIP_ERR_FORMAT, 'ZIP64 end record value out of range')
            return
        end if
        eocd%disk            = get_u32(hdr, 17)
        eocd%cd_disk         = get_u32(hdr, 21)
        eocd%entries_on_disk = vals(1)
        eocd%entries_total   = vals(2)
        eocd%cd_size         = vals(3)
        eocd%cd_offset       = vals(4)
        eocd%cd_end          = actual_pos
        eocd%zip64           = .true.
    end subroutine read_zip64_end

    ! ------------------------------------------------------------------------
    ! Central directory
    ! ------------------------------------------------------------------------

    !> Read and parse the whole central directory.
    !>
    !> On return `cd_start` is the true 0-based offset of the central directory
    !> and every record's `local_offset` has been corrected by the size of any
    !> data prepended to the archive (e.g. a self-extractor stub).
    subroutine parse_central_directory(unit, file_size, eocd, records, cd_start, err)
        integer, intent(in) :: unit  !! unit of the archive, open for unformatted stream reading
        integer(int64), intent(in) :: file_size  !! size of the archive file in bytes
        type(eocd_record), intent(in) :: eocd  !! the archive's end-of-central-directory record
        type(central_record), allocatable, intent(out) :: records(:)  !! one record per entry, in archive order
        integer(int64), intent(out) :: cd_start  !! actual 0-based offset of the central directory
        type(zip_error), intent(inout) :: err  !! set on failure

        integer(int8), allocatable :: cd(:)
        integer(int64) :: prefix
        integer :: i, p, n

        cd_start = 0
        allocate(records(0))

        ! The central directory sits immediately before the end record (or the
        ! ZIP64 end record). Comparing where it is with where the end record
        ! says it is gives the prefix length.
        if (eocd%cd_size > eocd%cd_end) then
            call err%set(ZIP_ERR_FORMAT, 'central directory size is larger than the file')
            return
        end if
        cd_start = eocd%cd_end - eocd%cd_size
        prefix = cd_start - eocd%cd_offset
        if (prefix < 0) then
            call err%set(ZIP_ERR_FORMAT, 'central directory offset is past its actual position')
            return
        end if
        if (eocd%entries_total > eocd%cd_size / central_header_size) then
            call err%set(ZIP_ERR_FORMAT, 'entry count does not fit in the central directory')
            return
        end if
        if (eocd%cd_size > huge(0) - 1) then
            call err%set(ZIP_ERR_UNSUPPORTED, 'central directories over 2 GiB are not supported')
            return
        end if
        n = int(eocd%entries_total)

        allocate(cd(eocd%cd_size))
        call read_at(unit, file_size, cd_start, cd, err)
        if (.not. err%ok()) return

        deallocate(records)
        allocate(records(n))
        p = 1
        do i = 1, n
            call parse_central_header(cd, p, records(i), err)
            if (.not. err%ok()) then
                err%message = err%message//' (central directory entry '//itoa(i)//')'
                return
            end if
            records(i)%local_offset = records(i)%local_offset + prefix
            if (records(i)%local_offset > cd_start - local_header_size) then
                call err%set(ZIP_ERR_FORMAT, 'local header offset out of range for "'//records(i)%name//'"')
                return
            end if
        end do
    end subroutine parse_central_directory

    !> Parse one central header starting at cd(p); advance p past it.
    subroutine parse_central_header(cd, p, rec, err)
        integer(int8), intent(in) :: cd(:)  !! the whole central directory
        integer, intent(inout) :: p  !! in: 1-based start of the header; out: start of the next one
        type(central_record), intent(out) :: rec  !! the parsed header
        type(zip_error), intent(inout) :: err  !! set on failure

        integer :: n_name, n_extra, n_comment, q

        if (p + central_header_size - 1 > size(cd)) then
            call err%set(ZIP_ERR_FORMAT, 'central directory is truncated')
            return
        end if
        if (get_u32(cd, p) /= sig_central_header) then
            call err%set(ZIP_ERR_FORMAT, 'bad central header signature')
            return
        end if
        rec%version_made_by = get_u16(cd, p + 4)
        rec%version_needed  = get_u16(cd, p + 6)
        rec%flags           = get_u16(cd, p + 8)
        rec%method          = get_u16(cd, p + 10)
        rec%dos_time        = get_u16(cd, p + 12)
        rec%dos_date        = get_u16(cd, p + 14)
        rec%crc             = get_u32(cd, p + 16)
        rec%csize           = get_u32(cd, p + 20)
        rec%usize           = get_u32(cd, p + 24)
        n_name              = get_u16(cd, p + 28)
        n_extra             = get_u16(cd, p + 30)
        n_comment           = get_u16(cd, p + 32)
        rec%disk_start      = get_u16(cd, p + 34)
        rec%internal_attr   = get_u16(cd, p + 36)
        rec%external_attr   = get_u32(cd, p + 38)
        rec%local_offset    = get_u32(cd, p + 42)

        q = p + central_header_size
        if (q - 1 + n_name + n_extra + n_comment > size(cd)) then
            call err%set(ZIP_ERR_FORMAT, 'central header fields extend past the central directory')
            return
        end if
        rec%raw_name = bytes_to_string(cd(q : q + n_name - 1))
        q = q + n_name
        rec%extra = cd(q : q + n_extra - 1)
        q = q + n_extra
        rec%raw_comment = bytes_to_string(cd(q : q + n_comment - 1))
        rec%comment = rec%raw_comment
        p = q + n_comment
        if (btest(rec%flags, flag_utf8)) then
            rec%name = rec%raw_name
        else
            rec%name = cp437_to_utf8(rec%raw_name)
            rec%comment = cp437_to_utf8(rec%comment)
        end if

        if (rec%usize == max_u32 .or. rec%csize == max_u32 .or. rec%local_offset == max_u32 &
            .or. rec%disk_start == max_u16) then
            call read_zip64_extra(rec%extra, rec%usize, rec%csize, rec%local_offset, rec%disk_start, err)
            if (.not. err%ok()) then
                err%message = err%message//' for "'//rec%name//'"'
                return
            end if
        end if
    end subroutine parse_central_header

    !> Replace each value that holds its maximum (0xFFFFFFFF, or 0xFFFF for
    !> the disk number) with the one in the ZIP64 extra field.
    subroutine read_zip64_extra(extra, usize, csize, offset, disk, err)
        integer(int8), intent(in) :: extra(:)  !! the header's extra field
        integer(int64), intent(inout) :: usize  !! uncompressed size
        integer(int64), intent(inout) :: csize  !! compressed size
        integer(int64), intent(inout) :: offset  !! local header offset
        integer, intent(inout) :: disk  !! starting disk number
        type(zip_error), intent(inout) :: err  !! set on failure
        integer :: p, n, q

        call find_extra(extra, zip64_extra_id, p, n)
        if (p == 0) then
            call err%set(ZIP_ERR_FORMAT, 'ZIP64 extra field missing')
            return
        end if
        q = p
        if (usize == max_u32) call take(usize)
        if (csize == max_u32) call take(csize)
        if (offset == max_u32) call take(offset)
        if (.not. err%ok()) return
        if (disk == max_u16) then
            if (q + 3 > p + n - 1) then
                call err%set(ZIP_ERR_FORMAT, 'ZIP64 extra field too short')
                return
            end if
            disk = int(min(get_u32(extra, q), int(max_u16, int64)))
        end if
    contains
        !> Read the next 8-byte value of the field into v.
        subroutine take(v)
            integer(int64), intent(inout) :: v  !! receives the value
            if (.not. err%ok()) return
            if (q + 7 > p + n - 1) then
                call err%set(ZIP_ERR_FORMAT, 'ZIP64 extra field too short')
                return
            end if
            v = get_u64(extra, q)
            if (v < 0) call err%set(ZIP_ERR_FORMAT, 'ZIP64 value out of range')
            q = q + 8
        end subroutine take
    end subroutine read_zip64_extra

    !> Find the block with header ID `id` in an extra field.
    pure subroutine find_extra(extra, id, p, n)
        integer(int8), intent(in) :: extra(:)  !! the extra field: blocks of (id, size, data)
        integer, intent(in) :: id  !! header ID to look for
        integer, intent(out) :: p  !! 1-based start of the block's data, or 0 if there is none
        integer, intent(out) :: n  !! size of the block's data
        integer :: q, k
        p = 0
        n = 0
        q = 1
        do while (q + 3 <= size(extra))
            k = get_u16(extra, q + 2)
            if (q + 3 + k > size(extra)) return       ! malformed: stop
            if (get_u16(extra, q) == id) then
                p = q + 4
                n = k
                return
            end if
            q = q + 4 + k
        end do
    end subroutine find_extra

    !> `extra` without its ZIP64 block (or any malformed tail).
    pure function strip_zip64(extra) result(out)
        integer(int8), intent(in) :: extra(:)  !! an extra field
        integer(int8), allocatable :: out(:)
        integer :: q, k
        allocate(out(0))
        q = 1
        do while (q + 3 <= size(extra))
            k = get_u16(extra, q + 2)
            if (q + 3 + k > size(extra)) exit
            if (get_u16(extra, q) /= zip64_extra_id) out = [out, extra(q : q + 3 + k)]
            q = q + 4 + k
        end do
    end function strip_zip64

    ! ------------------------------------------------------------------------
    ! Local header
    ! ------------------------------------------------------------------------

    !> Read the local header of `rec`, check it agrees with the central
    !> directory, and return the 0-based offset of the entry's data.
    !> The data must lie entirely before the central directory.
    subroutine read_local_header(unit, file_size, cd_start, rec, data_offset, err)
        integer, intent(in) :: unit  !! unit of the archive, open for unformatted stream reading
        integer(int64), intent(in) :: file_size  !! size of the archive file in bytes
        integer(int64), intent(in) :: cd_start  !! 0-based offset of the central directory
        type(central_record), intent(in) :: rec  !! central directory record of the entry
        integer(int64), intent(out) :: data_offset  !! 0-based offset of the entry's data (-1 on failure)
        type(zip_error), intent(inout) :: err  !! set on failure

        integer(int8) :: hdr(local_header_size)
        integer(int8), allocatable :: var(:)
        integer(int64) :: lcsize, lusize, no_offset
        integer :: n_name, n_extra, flags, no_disk

        data_offset = -1
        call read_at(unit, file_size, rec%local_offset, hdr, err)
        if (.not. err%ok()) return
        if (get_u32(hdr, 1) /= sig_local_header) then
            call err%set(ZIP_ERR_FORMAT, 'bad local header signature for "'//rec%name//'"')
            return
        end if
        flags   = get_u16(hdr, 7)
        n_name  = get_u16(hdr, 27)
        n_extra = get_u16(hdr, 29)

        data_offset = rec%local_offset + local_header_size + n_name + n_extra
        if (data_offset > cd_start .or. rec%csize > cd_start - data_offset) then
            call err%set(ZIP_ERR_FORMAT, 'data of "'//rec%name//'" overlaps the central directory')
            return
        end if

        allocate(var(n_name + n_extra))
        call read_at(unit, file_size, rec%local_offset + local_header_size, var, err)
        if (.not. err%ok()) return
        if (n_name /= len(rec%raw_name)) then
            call err%set(ZIP_ERR_FORMAT, 'local header name does not match central directory for "'//rec%name//'"')
            return
        end if
        if (bytes_to_string(var(1:n_name)) /= rec%raw_name) then
            call err%set(ZIP_ERR_FORMAT, 'local header name does not match central directory for "'//rec%name//'"')
            return
        end if
        if (get_u16(hdr, 9) /= rec%method) then
            call err%set(ZIP_ERR_FORMAT, 'local header method does not match central directory for "'//rec%name//'"')
            return
        end if
        ! Without a data descriptor the local CRC and sizes must also agree.
        if (.not. btest(flags, flag_data_descriptor)) then
            lcsize = get_u32(hdr, 19)
            lusize = get_u32(hdr, 23)
            if (lcsize == max_u32 .or. lusize == max_u32) then
                no_offset = 0
                no_disk = 0
                call read_zip64_extra(var(n_name + 1:), lusize, lcsize, no_offset, no_disk, err)
                if (.not. err%ok()) then
                    err%message = err%message//' in local header of "'//rec%name//'"'
                    return
                end if
            end if
            if (get_u32(hdr, 15) /= rec%crc .or. lcsize /= rec%csize .or. lusize /= rec%usize) then
                call err%set(ZIP_ERR_FORMAT, 'local header CRC/sizes do not match central directory for "'//rec%name//'"')
                return
            end if
        end if
    end subroutine read_local_header

    ! ------------------------------------------------------------------------
    ! Serialization (writing)
    ! ------------------------------------------------------------------------

    !> Size of the ZIP64 extra field written in local headers.
    pure integer function zip64_local_extra_size()
        zip64_local_extra_size = 4 + 16
    end function zip64_local_extra_size

    !> Local file header for `rec`. With `zip64`, both sizes are 0xFFFFFFFF
    !> and are given in a ZIP64 extra field; otherwise there is no extra field.
    pure function local_header_bytes(rec, zip64) result(b)
        type(central_record), intent(in) :: rec  !! the entry; raw_name is written
        logical, intent(in) :: zip64  !! write the sizes in a ZIP64 extra field
        integer(int8), allocatable :: b(:)
        integer :: n_extra, q
        n_extra = merge(zip64_local_extra_size(), 0, zip64)
        allocate(b(local_header_size + len(rec%raw_name) + n_extra))
        call put_u32(b, 1, sig_local_header)
        call put_u16(b, 5, int(rec%version_needed, int32))
        call put_u16(b, 7, int(rec%flags, int32))
        call put_u16(b, 9, int(rec%method, int32))
        call put_u16(b, 11, int(rec%dos_time, int32))
        call put_u16(b, 13, int(rec%dos_date, int32))
        call put_u32(b, 15, rec%crc)
        if (zip64) then
            call put_u32(b, 19, max_u32)
            call put_u32(b, 23, max_u32)
        else
            call put_u32(b, 19, rec%csize)
            call put_u32(b, 23, rec%usize)
        end if
        call put_u16(b, 27, int(len(rec%raw_name), int32))
        call put_u16(b, 29, int(n_extra, int32))
        q = local_header_size + len(rec%raw_name)
        b(local_header_size + 1 : q) = string_to_bytes(rec%raw_name)
        if (zip64) then
            call put_u16(b, q + 1, int(zip64_extra_id, int32))
            call put_u16(b, q + 3, 16_int32)
            call put_u64(b, q + 5, rec%usize)
            call put_u64(b, q + 13, rec%csize)
        end if
    end function local_header_bytes

    !> Central directory header for `rec`, with its raw comment.
    !>
    !> Sizes and the offset that do not fit in 32 bits, or all three with
    !> `force_zip64`, go in a ZIP64 extra field. Any other extra blocks of
    !> `rec` are kept after it; an old ZIP64 block is dropped.
    pure function central_header_bytes(rec, force_zip64) result(b)
        type(central_record), intent(in) :: rec  !! the entry; raw_name is written
        logical, intent(in) :: force_zip64  !! put all three values in a ZIP64 extra field
        integer(int8), allocatable :: b(:)
        integer(int8), allocatable :: other(:), z64(:)
        character(len=:), allocatable :: comment
        logical :: big_u, big_c, big_o
        integer :: q, k
        comment = ''
        if (allocated(rec%raw_comment)) comment = rec%raw_comment
        big_u = force_zip64 .or. rec%usize >= max_u32
        big_c = force_zip64 .or. rec%csize >= max_u32
        big_o = force_zip64 .or. rec%local_offset >= max_u32
        allocate(z64(0))
        if (big_u .or. big_c .or. big_o) then
            k = 8 * count([big_u, big_c, big_o])
            deallocate(z64)
            allocate(z64(4 + k))
            call put_u16(z64, 1, int(zip64_extra_id, int32))
            call put_u16(z64, 3, int(k, int32))
            q = 5
            if (big_u) call put_u64(z64, q, rec%usize)
            if (big_u) q = q + 8
            if (big_c) call put_u64(z64, q, rec%csize)
            if (big_c) q = q + 8
            if (big_o) call put_u64(z64, q, rec%local_offset)
        end if
        if (allocated(rec%extra)) then
            other = strip_zip64(rec%extra)
        else
            allocate(other(0))
        end if
        allocate(b(central_header_size + len(rec%raw_name) + size(z64) + size(other) + len(comment)))
        call put_u32(b, 1, sig_central_header)
        call put_u16(b, 5, int(rec%version_made_by, int32))
        call put_u16(b, 7, int(rec%version_needed, int32))
        call put_u16(b, 9, int(rec%flags, int32))
        call put_u16(b, 11, int(rec%method, int32))
        call put_u16(b, 13, int(rec%dos_time, int32))
        call put_u16(b, 15, int(rec%dos_date, int32))
        call put_u32(b, 17, rec%crc)
        call put_u32(b, 21, merge(max_u32, rec%csize, big_c))
        call put_u32(b, 25, merge(max_u32, rec%usize, big_u))
        call put_u16(b, 29, int(len(rec%raw_name), int32))
        call put_u16(b, 31, int(size(z64) + size(other), int32))
        call put_u16(b, 33, int(len(comment), int32))
        call put_u16(b, 35, 0_int32)
        call put_u16(b, 37, int(rec%internal_attr, int32))
        call put_u32(b, 39, rec%external_attr)
        call put_u32(b, 43, merge(max_u32, rec%local_offset, big_o))
        q = central_header_size + len(rec%raw_name)
        b(central_header_size + 1 : q) = string_to_bytes(rec%raw_name)
        b(q + 1 : q + size(z64)) = z64
        q = q + size(z64)
        b(q + 1 : q + size(other)) = other
        q = q + size(other)
        b(q + 1 :) = string_to_bytes(comment)
    end function central_header_bytes

    !> End-of-central-directory record. Values too large for their fields
    !> are written as their maximum (a ZIP64 end record must then precede it).
    pure function eocd_bytes(n_entries, cd_size, cd_offset, comment) result(b)
        integer(int64), intent(in) :: n_entries  !! number of entries
        integer(int64), intent(in) :: cd_size  !! size of the central directory in bytes
        integer(int64), intent(in) :: cd_offset  !! 0-based offset of the central directory
        character(len=*), intent(in) :: comment  !! archive comment (at most 65535 bytes)
        integer(int8), allocatable :: b(:)
        allocate(b(eocd_size + len(comment)))
        call put_u32(b, 1, sig_eocd)
        call put_u16(b, 5, 0_int32)
        call put_u16(b, 7, 0_int32)
        call put_u16(b, 9, int(min(n_entries, int(max_u16, int64)), int32))
        call put_u16(b, 11, int(min(n_entries, int(max_u16, int64)), int32))
        call put_u32(b, 13, min(cd_size, max_u32))
        call put_u32(b, 17, min(cd_offset, max_u32))
        call put_u16(b, 21, int(len(comment), int32))
        b(eocd_size + 1:) = string_to_bytes(comment)
    end function eocd_bytes

    !> ZIP64 end record followed by its locator; they go right after the
    !> central directory, before the end record.
    pure function zip64_end_bytes(n_entries, cd_size, cd_offset) result(b)
        integer(int64), intent(in) :: n_entries  !! number of entries
        integer(int64), intent(in) :: cd_size  !! size of the central directory in bytes
        integer(int64), intent(in) :: cd_offset  !! 0-based offset of the central directory
        integer(int8), allocatable :: b(:)
        integer :: q
        allocate(b(zip64_eocd_size + zip64_locator_size))
        call put_u32(b, 1, sig_zip64_eocd)
        call put_u64(b, 5, int(zip64_eocd_size - 12, int64))
        call put_u16(b, 13, int(3 * 256 + zip64_version, int32))
        call put_u16(b, 15, int(zip64_version, int32))
        call put_u32(b, 17, 0_int64)
        call put_u32(b, 21, 0_int64)
        call put_u64(b, 25, n_entries)
        call put_u64(b, 33, n_entries)
        call put_u64(b, 41, cd_size)
        call put_u64(b, 49, cd_offset)
        q = zip64_eocd_size
        call put_u32(b, q + 1, sig_zip64_locator)
        call put_u32(b, q + 5, 0_int64)
        call put_u64(b, q + 9, cd_offset + cd_size)
        call put_u32(b, q + 17, 1_int64)
    end function zip64_end_bytes

    !> Decimal representation of an integer, without padding.
    pure function itoa(i) result(s)
        integer, intent(in) :: i  !! value to format
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write(buf, '(i0)') i
        s = trim(buf)
    end function itoa

end module zip_format
