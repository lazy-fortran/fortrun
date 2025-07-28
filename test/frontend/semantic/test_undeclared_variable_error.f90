program test_undeclared_variable_error
    use iso_fortran_env, only: error_unit
    use temp_utils, only: fortran_with_isolated_cache
    use system_utils, only: sys_remove_file
    implicit none

    logical :: passed
    character(len=:), allocatable :: command, test_file, exe_file
    integer :: exit_code

    print *, "=== Undeclared Variable Error Test ==="
    print *

    passed = .false.

    ! Create test program with undeclared variable
    test_file = "test_undeclared.f90"
    exe_file = "test_undeclared"

    open (newunit=unit, file=test_file, status='replace')
    write (unit, '(a)') 'program test'
    write (unit, '(a)') '    undeclared_var = 42'  ! This should cause error
    write (unit, '(a)') '    print *, undeclared_var'
    write (unit, '(a)') 'end program test'
    close (unit)

    ! Try to compile - this SHOULD fail
    command = fortran_with_isolated_cache('test_undeclared')// &
              ' --compile -o '//exe_file//' '//test_file
    call execute_command_line(command, exitstat=exit_code)

    if (exit_code /= 0) then
        print *, "PASS: Undeclared variable correctly rejected"
        passed = .true.
    else
        print *, "FAIL: Undeclared variable was accepted (should be rejected)"
        print *, "  Compilation should have failed with undeclared variable error"
    end if

    ! Cleanup
    call sys_remove_file(test_file)
    call sys_remove_file(exe_file)

    print *
    if (passed) then
        print *, "Test passed!"
        stop 0
    else
        print *, "Test failed!"
        stop 1
    end if

contains
    integer :: unit
end program test_undeclared_variable_error
