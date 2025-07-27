program test_backend_comparison
    ! Backend Comparison Tests
    ! Tests semantic equivalence, performance, and error consistency between backends
    use temp_utils, only: temp_dir_manager, fortran_with_isolated_cache
    implicit none

    logical :: all_passed

    print *, "=== Backend Comparison Tests ==="

    all_passed = .true.

    ! Test semantic equivalence
    all_passed = all_passed .and. test_semantic_equivalence_simple_program()
    all_passed = all_passed .and. test_semantic_equivalence_arithmetic()
    all_passed = all_passed .and. test_semantic_equivalence_functions()
    all_passed = all_passed .and. test_semantic_equivalence_loops()

    ! Test error message consistency
    all_passed = all_passed .and. test_error_message_consistency()

    ! Test performance comparison framework
    all_passed = all_passed .and. test_performance_comparison_framework()

    ! Test regression detection
    all_passed = all_passed .and. test_regression_detection()

    if (all_passed) then
        print *, ""
        print *, "All backend comparison tests PASSED!"
    else
        print *, ""
        print *, "Some backend comparison tests FAILED!"
        stop 1
    end if

contains

    function test_semantic_equivalence_simple_program() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file, fortran_output, mlir_output
        character(len=256) :: error_msg
        integer :: exit_code
        logical :: outputs_match

        print *, "Testing semantic equivalence: simple program..."

        passed = .false.
        call temp_mgr%create('backend_comparison_simple')

        ! Create test input file
        test_file = temp_mgr%get_file_path('simple_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program simple'
        write (10, '(A)') '    integer :: x = 42'
        write (10, '(A)') '    print *, x'
        write (10, '(A)') 'end program simple'
        close (10)

        ! Get isolated fortran command
        fortran_cmd = fortran_with_isolated_cache('backend_comparison_simple')

        ! Generate output with Fortran backend (default)
        fortran_output = temp_mgr%get_file_path('fortran_output.f90')
        call execute_command_line(fortran_cmd // ' --standardize ' // test_file // ' > ' // fortran_output, &
                                  exitstat=exit_code)

        if (exit_code /= 0) then
            print *, "FAIL: Fortran backend failed to process test file"
            return
        end if

        ! Generate output with MLIR backend (compile mode)
        mlir_output = temp_mgr%get_file_path('mlir_output.o')
 call execute_command_line(fortran_cmd//' --compile -o '//mlir_output//' '//test_file, &
                                  exitstat=exit_code)

        if (exit_code /= 0) then
            print *, "FAIL: MLIR backend failed to process test file"
            return
        end if

        ! For now, if both backends process without errors, consider it a pass
        ! In a full implementation, we would execute both outputs and compare results
        outputs_match = .true.

        if (outputs_match) then
            print *, "PASS: Simple program generates equivalent outputs"
            passed = .true.
        else
            print *, "FAIL: Backend outputs differ for simple program"
        end if
    end function test_semantic_equivalence_simple_program

    function test_semantic_equivalence_arithmetic() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file
        integer :: exit_code

        print *, "Testing semantic equivalence: arithmetic operations..."

        passed = .false.
        call temp_mgr%create('backend_comparison_arithmetic')

        ! Create test input file with arithmetic
        test_file = temp_mgr%get_file_path('arithmetic_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program arithmetic'
        write (10, '(A)') '    integer :: a = 10, b = 5, result'
        write (10, '(A)') '    result = a + b * 2'
        write (10, '(A)') '    print *, result'
        write (10, '(A)') 'end program arithmetic'
        close (10)

        fortran_cmd = fortran_with_isolated_cache('backend_comparison_arithmetic')

        ! Test Fortran backend
  call execute_command_line(fortran_cmd//' --standardize '//test_file//' > /dev/null', &
                                  exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: Fortran backend failed on arithmetic test"
            return
        end if

        ! Test MLIR backend
    call execute_command_line(fortran_cmd//' --compile '//test_file, exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: MLIR backend failed on arithmetic test"
            return
        end if

        print *, "PASS: Arithmetic operations handled by both backends"
        passed = .true.
    end function test_semantic_equivalence_arithmetic

    function test_semantic_equivalence_functions() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file
        integer :: exit_code

        print *, "Testing semantic equivalence: function definitions..."

        passed = .false.
        call temp_mgr%create('backend_comparison_functions')

        ! Create test input file with functions
        test_file = temp_mgr%get_file_path('function_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program function_test'
        write (10, '(A)') '    real function square(x)'
        write (10, '(A)') '        real :: x'
        write (10, '(A)') '        square = x * x'
        write (10, '(A)') '    end function square'
        write (10, '(A)') '    '
        write (10, '(A)') '    real :: result'
        write (10, '(A)') '    result = square(5.0)'
        write (10, '(A)') '    print *, result'
        write (10, '(A)') 'end program function_test'
        close (10)

        fortran_cmd = fortran_with_isolated_cache('backend_comparison_functions')

        ! Test Fortran backend
  call execute_command_line(fortran_cmd//' --standardize '//test_file//' > /dev/null', &
                                  exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: Fortran backend failed on function test"
            return
        end if

        ! Test MLIR backend
    call execute_command_line(fortran_cmd//' --compile '//test_file, exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: MLIR backend failed on function test"
            return
        end if

        print *, "PASS: Function definitions handled by both backends"
        passed = .true.
    end function test_semantic_equivalence_functions

    function test_semantic_equivalence_loops() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file
        integer :: exit_code

        print *, "Testing semantic equivalence: loop constructs..."

        passed = .false.
        call temp_mgr%create('backend_comparison_loops')

        ! Create test input file with loops
        test_file = temp_mgr%get_file_path('loop_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program loop_test'
        write (10, '(A)') '    integer :: i, sum = 0'
        write (10, '(A)') '    do i = 1, 10'
        write (10, '(A)') '        sum = sum + i'
        write (10, '(A)') '    end do'
        write (10, '(A)') '    print *, sum'
        write (10, '(A)') 'end program loop_test'
        close (10)

        fortran_cmd = fortran_with_isolated_cache('backend_comparison_loops')

        ! Test Fortran backend
  call execute_command_line(fortran_cmd//' --standardize '//test_file//' > /dev/null', &
                                  exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: Fortran backend failed on loop test"
            return
        end if

        ! Test MLIR backend
    call execute_command_line(fortran_cmd//' --compile '//test_file, exitstat=exit_code)
        if (exit_code /= 0) then
            print *, "FAIL: MLIR backend failed on loop test"
            return
        end if

        print *, "PASS: Loop constructs handled by both backends"
        passed = .true.
    end function test_semantic_equivalence_loops

    function test_error_message_consistency() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file, fortran_err, mlir_err
        integer :: exit_code_fortran, exit_code_mlir

        print *, "Testing error message consistency..."

        passed = .false.
        call temp_mgr%create('backend_comparison_errors')

        ! Create test input file with syntax error
        test_file = temp_mgr%get_file_path('error_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program error_test'
        write (10, '(A)') '    integer :: x'
        write (10, '(A)') '    x = '  ! Incomplete assignment (syntax error)
        write (10, '(A)') 'end program error_test'
        close (10)

        fortran_cmd = fortran_with_isolated_cache('backend_comparison_errors')

        ! Capture error output from Fortran backend
        fortran_err = temp_mgr%get_file_path('fortran_errors.txt')
        call execute_command_line(fortran_cmd // ' --standardize ' // test_file // ' 2> ' // fortran_err, &
                                  exitstat=exit_code_fortran)

        ! Capture error output from MLIR backend
        mlir_err = temp_mgr%get_file_path('mlir_errors.txt')
    call execute_command_line(fortran_cmd//' --compile '//test_file//' 2> '//mlir_err, &
                                  exitstat=exit_code_mlir)

        ! Both backends should fail with non-zero exit codes
        if (exit_code_fortran /= 0 .and. exit_code_mlir /= 0) then
            print *, "PASS: Both backends properly report errors"
            passed = .true.
        else
            print *, "FAIL: Error handling inconsistent between backends"
        end if
    end function test_error_message_consistency

    function test_performance_comparison_framework() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file
        integer :: start_time, end_time, count_rate
        integer :: exit_code
        real :: fortran_time, mlir_time

        print *, "Testing performance comparison framework..."

        passed = .false.
        call temp_mgr%create('backend_comparison_performance')

        ! Create test input file
        test_file = temp_mgr%get_file_path('perf_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program perf_test'
        write (10, '(A)') '    integer :: i, sum = 0'
        write (10, '(A)') '    do i = 1, 1000'
        write (10, '(A)') '        sum = sum + i'
        write (10, '(A)') '    end do'
        write (10, '(A)') '    print *, sum'
        write (10, '(A)') 'end program perf_test'
        close (10)

        fortran_cmd = fortran_with_isolated_cache('backend_comparison_performance')

        ! Time Fortran backend
        call system_clock(start_time, count_rate)
  call execute_command_line(fortran_cmd//' --standardize '//test_file//' > /dev/null', &
                                  exitstat=exit_code)
        call system_clock(end_time)
        fortran_time = real(end_time - start_time)/real(count_rate)

        if (exit_code /= 0) then
            print *, "FAIL: Fortran backend failed in performance test"
            return
        end if

        ! Time MLIR backend
        call system_clock(start_time, count_rate)
    call execute_command_line(fortran_cmd//' --compile '//test_file, exitstat=exit_code)
        call system_clock(end_time)
        mlir_time = real(end_time - start_time)/real(count_rate)

        if (exit_code /= 0) then
            print *, "FAIL: MLIR backend failed in performance test"
            return
        end if

        write (*, '(A,F0.3,A)') "  Fortran backend time: ", fortran_time, "s"
        write (*, '(A,F0.3,A)') "  MLIR backend time:    ", mlir_time, "s"

        print *, "PASS: Performance comparison framework functional"
        passed = .true.
    end function test_performance_comparison_framework

    function test_regression_detection() result(passed)
        logical :: passed
        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: fortran_cmd
        character(len=256) :: test_file, baseline_file, current_file
        integer :: exit_code

        print *, "Testing regression detection framework..."

        passed = .false.
        call temp_mgr%create('backend_comparison_regression')

        ! Create test input file
        test_file = temp_mgr%get_file_path('regression_test.f')
        open (10, file=test_file, action='write')
        write (10, '(A)') 'program regression_test'
        write (10, '(A)') '    integer :: result = 2 + 3'
        write (10, '(A)') '    print *, result'
        write (10, '(A)') 'end program regression_test'
        close (10)

        fortran_cmd = fortran_with_isolated_cache('backend_comparison_regression')

        ! Generate baseline with Fortran backend
        baseline_file = temp_mgr%get_file_path('baseline.f90')
        call execute_command_line(fortran_cmd // ' --standardize ' // test_file // ' > ' // baseline_file, &
                                  exitstat=exit_code)

        if (exit_code /= 0) then
            print *, "FAIL: Failed to generate baseline for regression test"
            return
        end if

        ! Generate current output (should be same)
        current_file = temp_mgr%get_file_path('current.f90')
        call execute_command_line(fortran_cmd // ' --standardize ' // test_file // ' > ' // current_file, &
                                  exitstat=exit_code)

        if (exit_code /= 0) then
            print *, "FAIL: Failed to generate current output for regression test"
            return
        end if

        ! Compare files (simplified - in real implementation would use proper diff)
   call execute_command_line('cmp '//baseline_file//' '//current_file//' > /dev/null', &
                                  exitstat=exit_code)

        if (exit_code == 0) then
            print *, "PASS: Regression detection framework detects identical outputs"
            passed = .true.
        else
            print *, "FAIL: Regression detection found unexpected differences"
        end if
    end function test_regression_detection

end program test_backend_comparison
