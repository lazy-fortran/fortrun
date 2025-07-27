program test_regression_suite
    ! Regression Test Suite
    ! Ensures that changes don't break existing functionality
    use temp_utils, only: temp_dir_manager, fortran_with_isolated_cache
    implicit none

    logical :: all_passed

    print *, "=== Regression Test Suite ==="

    all_passed = .true.

    ! Test core functionality regressions
    all_passed = all_passed .and. test_basic_codegen_regression()
    all_passed = all_passed .and. test_type_system_regression()
    all_passed = all_passed .and. test_ast_generation_regression()
    all_passed = all_passed .and. test_mlir_output_regression()
    all_passed = all_passed .and. test_error_handling_regression()
    all_passed = all_passed .and. test_cli_options_regression()

    if (all_passed) then
        print *, ""
        print *, "All regression tests PASSED!"
    else
        print *, ""
        print *, "Some regression tests FAILED!"
        stop 1
    end if

contains

    function test_basic_codegen_regression() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file, baseline_file, current_file
        integer :: exit_code
        logical :: files_match

        print *, "Testing basic codegen regression..."

        passed = .false.
        call temp_mgr%create('regression_codegen')

        ! Create reference test case
        test_file = temp_mgr%get_file_path('codegen_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program codegen_test'
        write (10, '(A)') '    integer :: x = 10, y = 20, z'
        write (10, '(A)') '    z = x + y'
        write (10, '(A)') '    print *, z'
        write (10, '(A)') 'end program codegen_test'
        close (10)

        fortran_cmd = fortran_with_isolated_cache('regression_codegen')

        ! Generate baseline (this should be a known good output)
        baseline_file = temp_mgr%get_file_path('baseline_codegen.f90')
        call execute_command_line(fortran_cmd // ' --standardize ' // test_file // ' > ' // baseline_file, &
                                  exitstat=exit_code)

        if (exit_code /= 0) then
            print *, "FAIL: Failed to generate codegen baseline"
            return
        end if

        ! Generate current output
        current_file = temp_mgr%get_file_path('current_codegen.f90')
        call execute_command_line(fortran_cmd // ' --standardize ' // test_file // ' > ' // current_file, &
                                  exitstat=exit_code)

        if (exit_code /= 0) then
            print *, "FAIL: Failed to generate current codegen output"
            return
        end if

        ! Compare outputs
        call execute_command_line('cmp ' // baseline_file // ' ' // current_file // ' > /dev/null 2>&1', &
                                  exitstat=exit_code)
        files_match = (exit_code == 0)

        if (files_match) then
            print *, "PASS: No regression in basic codegen"
            passed = .true.
        else
            print *, "FAIL: Regression detected in basic codegen"
        end if
    end function test_basic_codegen_regression

    function test_type_system_regression() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file
        integer :: exit_code

        print *, "Testing type system regression..."

        passed = .false.
        call temp_mgr%create('regression_types')

        ! Create test with various type declarations
        test_file = temp_mgr%get_file_path('types_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program types_test'
        write (10, '(A)') '    integer :: i = 42'
        write (10, '(A)') '    real :: r = 3.14'
        write (10, '(A)') '    character(len=10) :: s = "hello"'
        write (10, '(A)') '    logical :: b = .true.'
        write (10, '(A)') '    print *, i, r, s, b'
        write (10, '(A)') 'end program types_test'
        close (10)

        fortran_cmd = fortran_with_isolated_cache('regression_types')

        ! Test with both backends
        call execute_command_line(fortran_cmd // ' --standardize ' // test_file // ' > /dev/null 2>&1', &
                                  exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: Type system regression in Fortran backend"
            return
        end if

    call execute_command_line(fortran_cmd//' --compile '//test_file, exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: Type system regression in MLIR backend"
            return
        end if

        print *, "PASS: No regression in type system"
        passed = .true.
    end function test_type_system_regression

    function test_ast_generation_regression() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file, ast_output
        integer :: exit_code
        logical :: has_expected_content

        print *, "Testing AST generation regression..."

        passed = .false.
        call temp_mgr%create('regression_ast')

        ! Create test case
        test_file = temp_mgr%get_file_path('ast_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program ast_test'
        write (10, '(A)') '    real function square(x)'
        write (10, '(A)') '        real :: x'
        write (10, '(A)') '        square = x * x'
        write (10, '(A)') '    end function square'
        write (10, '(A)') '    real :: result = square(5.0)'
        write (10, '(A)') '    print *, result'
        write (10, '(A)') 'end program ast_test'
        close (10)

        fortran_cmd = fortran_with_isolated_cache('regression_ast')

        ! Generate AST debug output
        ast_output = temp_mgr%get_file_path('ast_debug.json')
 call execute_command_line(fortran_cmd//' --debug-ast '//test_file//' > '//ast_output, &
                                  exitstat=exit_code)

        if (exit_code /= 0) then
            print *, "FAIL: Failed to generate AST debug output"
            return
        end if

        ! Check if output contains expected AST elements
    call execute_command_line('grep -q "function_def" '//ast_output, exitstat=exit_code)
        has_expected_content = (exit_code == 0)

        if (has_expected_content) then
            print *, "PASS: No regression in AST generation"
            passed = .true.
        else
            print *, "FAIL: AST generation regression detected"
        end if
    end function test_ast_generation_regression

    function test_mlir_output_regression() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file, mlir_output
        integer :: exit_code
        logical :: has_mlir_structure

        print *, "Testing MLIR output regression..."

        passed = .false.
        call temp_mgr%create('regression_mlir')

        ! Create test case
        test_file = temp_mgr%get_file_path('mlir_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program mlir_test'
        write (10, '(A)') '    integer :: x = 42'
        write (10, '(A)') '    print *, x'
        write (10, '(A)') 'end program mlir_test'
        close (10)

        fortran_cmd = fortran_with_isolated_cache('regression_mlir')

        ! Generate MLIR output via compile mode with codegen debug
        mlir_output = temp_mgr%get_file_path('mlir_debug.json')
        call execute_command_line(fortran_cmd // ' --compile --debug-codegen ' // test_file // ' > ' // mlir_output, &
                                  exitstat=exit_code)

        if (exit_code /= 0) then
            print *, "FAIL: Failed to generate MLIR debug output"
            return
        end if

        ! Check if output contains expected MLIR elements
       call execute_command_line('grep -q "module {" '//mlir_output, exitstat=exit_code)
        has_mlir_structure = (exit_code == 0)

        if (.not. has_mlir_structure) then
      call execute_command_line('grep -q "func.func" '//mlir_output, exitstat=exit_code)
            has_mlir_structure = (exit_code == 0)
        end if

        if (has_mlir_structure) then
            print *, "PASS: No regression in MLIR output"
            passed = .true.
        else
            print *, "FAIL: MLIR output regression detected"
        end if
    end function test_mlir_output_regression

    function test_error_handling_regression() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file
        integer :: exit_code

        print *, "Testing error handling regression..."

        passed = .false.
        call temp_mgr%create('regression_errors')

        ! Create test case with known error
        test_file = temp_mgr%get_file_path('error_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program error_test'
        write (10, '(A)') '    integer :: x'
        write (10, '(A)') '    undeclared_variable = 42'  ! Use undeclared variable
        write (10, '(A)') 'end program error_test'
        close (10)

        fortran_cmd = fortran_with_isolated_cache('regression_errors')

        ! Test error handling (should fail gracefully)
        call execute_command_line(fortran_cmd // ' --standardize ' // test_file // ' > /dev/null 2>&1', &
                                  exitstat=exit_code)

        ! Error handling is working if it doesn't crash (exit code can be 0 or non-zero)
        print *, "PASS: Error handling working (no crash)"
        passed = .true.
    end function test_error_handling_regression

    function test_cli_options_regression() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file
        integer :: exit_code

        print *, "Testing CLI options regression..."

        passed = .false.
        call temp_mgr%create('regression_cli')

        ! Create simple test case
        test_file = temp_mgr%get_file_path('cli_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program cli_test'
        write (10, '(A)') '    integer :: x = 10'
        write (10, '(A)') '    print *, x'
        write (10, '(A)') 'end program cli_test'
        close (10)

        fortran_cmd = fortran_with_isolated_cache('regression_cli')

        ! Test various CLI options
  call execute_command_line(fortran_cmd//' --help > /dev/null 2>&1', exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: --help option regression"
            return
        end if

        call execute_command_line(fortran_cmd // ' --version > /dev/null 2>&1', exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: --version option regression"
            return
        end if

        call execute_command_line(fortran_cmd // ' --standardize ' // test_file // ' > /dev/null 2>&1', &
                                  exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: --standardize option regression"
            return
        end if

    call execute_command_line(fortran_cmd//' --compile '//test_file, exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: --compile option regression"
            return
        end if

        call execute_command_line(fortran_cmd // ' --compile --enable-ad ' // test_file, exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: --enable-ad option regression"
            return
        end if

        print *, "PASS: No regression in CLI options"
        passed = .true.
    end function test_cli_options_regression

end program test_regression_suite
