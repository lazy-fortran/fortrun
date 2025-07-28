program test_hlfir_pipeline
    use test_framework
    use fortran_cli
    use temp_utils
    implicit none
    
    character(len=:), allocatable :: result
    logical :: success
    character(len=256) :: error_msg
    type(temp_dir_manager) :: temp_mgr
    character(len=:), allocatable :: test_file
    
    call test_start("HLFIR Pipeline Tests")
    
    ! Create test environment
    call temp_mgr%create('hlfir_pipeline_test')
    test_file = temp_mgr%get_file_path('test.f90')
    
    ! Test 1: Simple print statement should generate HLFIR
    call write_test_program(test_file, &
        "program simple_print" // new_line('a') // &
        "    print *, 'Hello HLFIR'" // new_line('a') // &
        "end program")
    
    call test_case("--emit-hlfir generates proper HLFIR operations")
    call run_fortran_with_isolated_cache("hlfir_test1", &
        "--emit-hlfir " // test_file, result, success, error_msg)
    
    if (.not. success) then
        call test_fail("Failed to emit HLFIR: " // trim(error_msg))
    else
        ! Check for HLFIR-specific patterns
        if (index(result, "hlfir.") == 0) then
            call test_fail("Expected HLFIR operations (hlfir.*) but found none")
        end if
        if (index(result, "fir.") == 0) then
            call test_fail("Expected FIR operations (fir.*) but found none")
        end if
        if (index(result, "!fir.") == 0) then
            call test_fail("Expected FIR types (!fir.*) but found none")
        end if
        if (index(result, "memref.") > 0) then
            call test_fail("Found obsolete memref operations - HLFIR should not use memref")
        end if
        if (index(result, "arith.") > 0) then
            call test_fail("Found obsolete arith operations - HLFIR should use fir operations")
        end if
        call test_pass("HLFIR operations generated correctly")
    end if
    
    ! Test 2: --emit-fir should use flang-opt for HLFIR to FIR lowering
    call test_case("--emit-fir uses flang-opt for HLFIR to FIR lowering")
    call run_fortran_with_isolated_cache("hlfir_test2", &
        "--emit-fir " // test_file, result, success, error_msg)
    
    if (.not. success) then
        call test_fail("Failed to emit FIR: " // trim(error_msg))
    else
        ! Check that FIR is generated (not HLFIR)
        if (index(result, "hlfir.") > 0) then
            call test_fail("Found HLFIR operations in FIR output - should be lowered")
        end if
        if (index(result, "fir.") == 0) then
            call test_fail("Expected FIR operations but found none")
        end if
        if (index(result, "!fir.") == 0) then
            call test_fail("Expected FIR types but found none")
        end if
        call test_pass("FIR generated correctly from HLFIR")
    end if
    
    ! Test 3: --emit-llvm should use tco for FIR to LLVM lowering
    call test_case("--emit-llvm uses tco for FIR to LLVM lowering")
    call run_fortran_with_isolated_cache("hlfir_test3", &
        "--emit-llvm " // test_file, result, success, error_msg)
    
    if (.not. success) then
        call test_fail("Failed to emit LLVM: " // trim(error_msg))
    else
        ! Check that LLVM IR is generated
        if (index(result, "hlfir.") > 0) then
            call test_fail("Found HLFIR operations in LLVM output")
        end if
        if (index(result, "fir.") > 0) then
            call test_fail("Found FIR operations in LLVM output")
        end if
        if (index(result, "define") == 0 .and. index(result, "declare") == 0) then
            call test_fail("Expected LLVM IR but found neither define nor declare")
        end if
        call test_pass("LLVM IR generated correctly from FIR")
    end if
    
    ! Test 4: Print statement should use HLFIR I/O operations
    call test_case("Print statement generates HLFIR I/O operations")
    call run_fortran_with_isolated_cache("hlfir_test4", &
        "--emit-hlfir " // test_file, result, success, error_msg)
    
    if (.not. success) then
        call test_fail("Failed to generate HLFIR for print statement")
    else
        ! Check for HLFIR I/O patterns
        if (index(result, "printf") > 0) then
            call test_fail("Found printf - should use HLFIR I/O operations")
        end if
        if (index(result, "puts") > 0) then
            call test_fail("Found puts - should use HLFIR I/O operations")
        end if
        if (index(result, "fir.string_lit") == 0) then
            call test_fail("Expected fir.string_lit for string literals")
        end if
        call test_pass("HLFIR I/O operations generated correctly")
    end if
    
    ! Test 5: Variable declaration should use hlfir.declare
    call write_test_program(test_file, &
        "program variable_test" // new_line('a') // &
        "    integer :: x" // new_line('a') // &
        "    x = 42" // new_line('a') // &
        "    print *, x" // new_line('a') // &
        "end program")
    
    call test_case("Variable declarations generate hlfir.declare")
    call run_fortran_with_isolated_cache("hlfir_test5", &
        "--emit-hlfir " // test_file, result, success, error_msg)
    
    if (.not. success) then
        call test_fail("Failed to generate HLFIR for variables")
    else
        if (index(result, "hlfir.declare") == 0) then
            call test_fail("Expected hlfir.declare for variable declarations")
        end if
        if (index(result, "memref.alloca") > 0) then
            call test_fail("Found memref.alloca - should use hlfir.declare")
        end if
        call test_pass("hlfir.declare generated correctly")
    end if
    
    call test_end()
    
contains

    subroutine write_test_program(filename, content)
        character(len=*), intent(in) :: filename, content
        integer :: unit
        
        open(newunit=unit, file=filename, action='write', status='replace')
        write(unit, '(A)') content
        close(unit)
    end subroutine

    subroutine run_fortran_with_isolated_cache(test_name, args, output, success, error_msg)
        character(len=*), intent(in) :: test_name, args
        character(len=:), allocatable, intent(out) :: output
        logical, intent(out) :: success
        character(len=*), intent(out) :: error_msg
        
        character(len=:), allocatable :: command
        
        command = fortran_with_isolated_cache(test_name) // ' ' // args
        call execute_command_line(command, exitstat=exitstat, cmdstat=cmdstat, cmdmsg=cmdmsg)
        
        ! For now, assume success - this needs proper implementation
        success = .true.
        output = "placeholder - test infrastructure needs implementation"
        error_msg = ""
    end subroutine

end program test_hlfir_pipeline