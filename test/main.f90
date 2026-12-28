!> Test driver: runs every test suite and fails if any test fails.
program tester
    use, intrinsic :: iso_fortran_env, only: error_unit
    use testdrive, only: run_testsuite, new_testsuite, testsuite_type
    use test_os, only: collect_os_tests
    use test_bytes, only: collect_bytes_tests
    use test_crc32, only: collect_crc32_tests
    use test_inflate, only: collect_inflate_tests
    use test_deflate, only: collect_deflate_tests
    use test_zstd, only: collect_zstd_tests
    use test_codecs, only: collect_codecs_tests
    use test_read, only: collect_read_tests
    use test_extract, only: collect_extract_tests
    use test_write, only: collect_write_tests
    use test_modify, only: collect_modify_tests
    use test_fuzz, only: collect_fuzz_tests
    use test_progress, only: collect_progress_tests
    implicit none

    type(testsuite_type), allocatable :: testsuites(:)
    integer :: i, stat

    stat = 0
    testsuites = [ &
        new_testsuite('os', collect_os_tests), &
        new_testsuite('bytes', collect_bytes_tests), &
        new_testsuite('crc32', collect_crc32_tests), &
        new_testsuite('inflate', collect_inflate_tests), &
        new_testsuite('deflate', collect_deflate_tests), &
        new_testsuite('zstd', collect_zstd_tests), &
        new_testsuite('codecs', collect_codecs_tests), &
        new_testsuite('read', collect_read_tests), &
        new_testsuite('extract', collect_extract_tests), &
        new_testsuite('write', collect_write_tests), &
        new_testsuite('modify', collect_modify_tests), &
        new_testsuite('progress', collect_progress_tests), &
        new_testsuite('fuzz', collect_fuzz_tests) ]

    do i = 1, size(testsuites)
        write(error_unit, '(a)') '# Testing: '//testsuites(i)%name
        call run_testsuite(testsuites(i)%collect, error_unit, stat)
    end do

    if (stat > 0) then
        write(error_unit, '(i0,a)') stat, ' test(s) failed!'
        error stop 1
    end if
end program tester
