program test_compile_command
    implicit none

    logical :: all_tests_passed

    print *, "=== CLI --compile Command Tests ==="
    print *

    all_tests_passed = .true.

    ! Run all tests
    if (.not. test_compile_flag_exists()) all_tests_passed = .false.

    print *
    if (all_tests_passed) then
        print *, "All CLI --compile command tests passed!"
        stop 0
    else
        print *, "Some CLI --compile command tests failed!"
        stop 1
    end if

contains

    function test_compile_flag_exists() result(passed)
        logical :: passed
        character(len=2048) :: output
        integer :: exit_code

        ! Test that --compile flag exists in help
        call execute_command_line("fpm run fortran -- --help 2>&1 | grep -q 'compile'", exitstat=exit_code)

        if (exit_code == 0) then
            print *, "PASS: --compile flag exists in help"
            passed = .true.
        else
            print *, "FAIL: --compile flag not found in help"
            passed = .false.
        end if
    end function test_compile_flag_exists

end program test_compile_command
