!> Test driver: runs every test suite and fails if any test fails.
program tester
    use, intrinsic :: iso_fortran_env, only: error_unit
    use testdrive, only: run_testsuite, new_testsuite, testsuite_type
    use test_os, only: collect_os_tests
    implicit none

    type(testsuite_type), allocatable :: testsuites(:)
    integer :: i, stat

    stat = 0
    testsuites = [ new_testsuite('os', collect_os_tests) ]

    do i = 1, size(testsuites)
        write(error_unit, '(a)') '# Testing: '//testsuites(i)%name
        call run_testsuite(testsuites(i)%collect, error_unit, stat)
    end do

    if (stat > 0) then
        write(error_unit, '(i0,a)') stat, ' test(s) failed!'
        error stop 1
    end if
end program tester
