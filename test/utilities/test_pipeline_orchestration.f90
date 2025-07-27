program test_pipeline_orchestration
    use iso_fortran_env, only: error_unit
    use backend_constants
    use pipeline_orchestrator
    implicit none

    logical :: all_tests_passed

    print *, "=== Pipeline Orchestration Tests ==="
    print *

    all_tests_passed = .true.

    ! Run all tests
    if (.not. test_default_backend_selection()) all_tests_passed = .false.
    if (.not. test_compile_flag_selects_mlir()) all_tests_passed = .false.
    if (.not. test_existing_paths_use_codegen()) all_tests_passed = .false.
    if (.not. test_invalid_backend_handling()) all_tests_passed = .false.

    print *
    if (all_tests_passed) then
        print *, "All pipeline orchestration tests passed!"
        stop 0
    else
        print *, "Some pipeline orchestration tests failed!"
        stop 1
    end if

contains

    function test_default_backend_selection() result(passed)
        logical :: passed
        type(pipeline_options_t) :: opts
        integer :: selected_backend

        passed = .false.

        ! Default options should select Fortran backend
        opts = pipeline_options_t()
        selected_backend = select_backend_from_options(opts)

        if (selected_backend == BACKEND_FORTRAN) then
            print *, "PASS: Default backend selection"
            passed = .true.
        else
      print *, "FAIL: Default backend should be BACKEND_FORTRAN, got:", selected_backend
        end if
    end function test_default_backend_selection

    function test_compile_flag_selects_mlir() result(passed)
        logical :: passed
        type(pipeline_options_t) :: opts
        integer :: selected_backend

        passed = .false.

        ! When --compile flag is set, MLIR backend should be selected
        opts = pipeline_options_t()
        opts%compile_mode = .true.
        selected_backend = select_backend_from_options(opts)

        if (selected_backend == BACKEND_MLIR) then
            print *, "PASS: Compile flag selects MLIR"
            passed = .true.
        else
        print *, "FAIL: Compile flag should select BACKEND_MLIR, got:", selected_backend
        end if
    end function test_compile_flag_selects_mlir

    function test_existing_paths_use_codegen() result(passed)
        logical :: passed
        type(pipeline_options_t) :: opts
        integer :: selected_backend
        logical :: test_passed

        passed = .true.

        ! Test 1: JSON output mode
        opts = pipeline_options_t()
        opts%json_output = .true.
        selected_backend = select_backend_from_options(opts)

        if (selected_backend /= BACKEND_FORTRAN) then
         print *, "FAIL: JSON output should use BACKEND_FORTRAN, got:", selected_backend
            passed = .false.
        end if

        ! Test 2: Run mode
        opts = pipeline_options_t()
        opts%run_mode = .true.
        selected_backend = select_backend_from_options(opts)

        if (selected_backend /= BACKEND_FORTRAN) then
            print *, "FAIL: Run mode should use BACKEND_FORTRAN, got:", selected_backend
            passed = .false.
        end if

        if (passed) then
            print *, "PASS: Existing paths use Fortran backend"
        end if
    end function test_existing_paths_use_codegen

    function test_invalid_backend_handling() result(passed)
        logical :: passed
        integer :: invalid_backend
        logical :: is_valid

        passed = .false.

        ! Test invalid backend constant
        invalid_backend = 999
        is_valid = is_backend_supported(invalid_backend)

        if (.not. is_valid) then
            print *, "PASS: Invalid backend handling"
            passed = .true.
        else
            print *, "FAIL: Invalid backend should not be supported"
        end if
    end function test_invalid_backend_handling

end program test_pipeline_orchestration
