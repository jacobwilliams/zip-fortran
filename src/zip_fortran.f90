!> Public module of zip-fortran, for reading and writing ZIP archives in pure modern Fortran.
!>
!> This is the public module. Users should only need `use zip_fortran`.
module zip_fortran
    use zip_kinds, only: zip_method_stored, zip_method_deflated, zip_method_zstd
    use zip_errors, only: zip_error, zip_error_name, &
                          ZIP_OK, ZIP_ERR_IO, ZIP_ERR_NOT_ZIP, ZIP_ERR_FORMAT, ZIP_ERR_UNSUPPORTED, &
                          ZIP_ERR_CRC, ZIP_ERR_NOT_FOUND, ZIP_ERR_ARGUMENT, ZIP_ERR_LIMIT, ZIP_ERR_UNSAFE_PATH, &
                          ZIP_ERR_CANCELLED
    use zip_format, only: zip_datetime
    use zip_crc32, only: crc32_update, crc32_string
    use zip_archives, only: zip_archive, zip_entry
    use zip_monitor, only: zip_progress
    use zip_codecs, only: zstd_compress_bytes, zstd_decompress_bytes, deflate_bytes, inflate_bytes
    implicit none
    private

    character(len=*), parameter, public :: zip_fortran_version = '0.8.1'

    ! types
    public :: zip_archive, zip_entry, zip_datetime, zip_error
    ! progress reports and cancellation (extend it, then call zip_archive%set_progress)
    public :: zip_progress
    ! compression methods
    public :: zip_method_stored, zip_method_deflated, zip_method_zstd
    ! error codes
    public :: ZIP_OK, ZIP_ERR_IO, ZIP_ERR_NOT_ZIP, ZIP_ERR_FORMAT, ZIP_ERR_UNSUPPORTED, &
              ZIP_ERR_CRC, ZIP_ERR_NOT_FOUND, ZIP_ERR_ARGUMENT, ZIP_ERR_LIMIT, ZIP_ERR_UNSAFE_PATH, &
              ZIP_ERR_CANCELLED
    public :: zip_error_name
    ! checksums
    public :: crc32_update, crc32_string
    ! compressing and decompressing arrays in memory
    public :: zstd_compress_bytes, zstd_decompress_bytes, deflate_bytes, inflate_bytes

end module zip_fortran
