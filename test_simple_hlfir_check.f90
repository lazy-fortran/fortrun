program test_simple_hlfir_check
    use iso_fortran_env, only: output_unit
    use string_utils, only: contains_string
    implicit none
    
    character(len=10000) :: cmd_output
    character(len=1000) :: command
    integer :: exit_code, unit
    logical :: test_passed
    
    test_passed = .true.
    
    ! Create test file
    open(newunit=unit, file='test_write.f90', status='replace')
    write(unit, '(A)') 'program test_write'
    write(unit, '(A)') '    integer :: x'
    write(unit, '(A)') '    x = 42'
    write(unit, '(A)') '    write(*,*) "Value is:", x'
    write(unit, '(A)') 'end program'
    close(unit)
    
    ! Run compiler with --emit-hlfir
    command = './build/gfortran_C7198B2030710F70/app/fortran --emit-hlfir test_write.f90 > hlfir_out.txt 2>&1'
    call execute_command_line(command, exitstat=exit_code)
    
    ! Read output
    cmd_output = ""
    open(newunit=unit, file='hlfir_out.txt', status='old')
    read(unit, '(A)') cmd_output
    close(unit)
    
    ! Check for HLFIR features
    print *, '=== Simple HLFIR Write Test ==='
    
    if (contains_string(cmd_output, 'fir.string_lit')) then
        print *, 'PASS: Found fir.string_lit'
    else
        print *, 'FAIL: No fir.string_lit found'
        test_passed = .false.
    end if
    
    if (contains_string(cmd_output, 'fir.call @_FortranAio')) then
        print *, 'PASS: Found fir.call for I/O'
    else
        print *, 'FAIL: No fir.call for I/O found'
        test_passed = .false.
    end if
    
    if (contains_string(cmd_output, '!fir.ref<!fir.box<none>>')) then
        print *, 'PASS: Found FIR I/O types'
    else
        print *, 'FAIL: No FIR I/O types found'
        test_passed = .false.
    end if
    
    ! Clean up
    call execute_command_line('rm -f test_write.f90 hlfir_out.txt', exitstat=exit_code)
    
    if (test_passed) then
        print *, 'All tests PASSED!'
    else
        print *, 'Some tests FAILED!'
        stop 1
    end if
    
end program test_simple_hlfir_check