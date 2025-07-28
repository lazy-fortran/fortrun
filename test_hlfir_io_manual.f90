program test_hlfir_io_manual
    implicit none
    integer :: exit_code
    
    print *, '=== Manual HLFIR I/O Test ==='
    
    ! Create test file
    call execute_command_line('echo "program test' // new_line('a') // &
                             '    write(*,*) ''Hello HLFIR!''' // new_line('a') // &
                             'end program" > test_io.f90')
    
    ! Generate HLFIR
    print *, 'Generating HLFIR for write statement...'
    call execute_command_line('./build/gfortran_C7198B2030710F70/app/fortran --emit-hlfir test_io.f90 > out.mlir 2>&1', &
                             exitstat=exit_code)
    
    if (exit_code == 0) then
        print *, 'HLFIR generation successful!'
        
        ! Check output
        print *, 'Checking for HLFIR features...'
        call execute_command_line('grep -q "fir.string_lit" out.mlir', exitstat=exit_code)
        if (exit_code == 0) then
            print *, '  PASS: Found fir.string_lit'
        else
            print *, '  FAIL: No fir.string_lit found'
        end if
        
        call execute_command_line('grep -q "fir.call @_FortranAio" out.mlir', exitstat=exit_code)
        if (exit_code == 0) then
            print *, '  PASS: Found fir.call for I/O'
        else
            print *, '  FAIL: No fir.call for I/O found'
        end if
        
        call execute_command_line('grep -q "!fir.ref<!fir.box<none>>" out.mlir', exitstat=exit_code)
        if (exit_code == 0) then
            print *, '  PASS: Found FIR I/O types'
        else
            print *, '  FAIL: No FIR I/O types found'
        end if
        
        ! Show relevant parts
        print *, ''
        print *, 'Relevant HLFIR output:'
        call execute_command_line('grep -E "(fir.string_lit|fir.call.*Aio|!fir.ref<!fir.box)" out.mlir | head -10')
    else
        print *, 'HLFIR generation FAILED!'
    end if
    
    ! Cleanup
    call execute_command_line('rm -f test_io.f90 out.mlir')
    
end program test_hlfir_io_manual