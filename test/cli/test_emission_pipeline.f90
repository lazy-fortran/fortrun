program test_emission_pipeline
    use iso_fortran_env, only: error_unit
    use test_utils, only: assert_true, test_result_t, test_summary, &
                          run_fortran_command, temp_file_cleanup
    use string_utils, only: starts_with, contains
    use temp_utils, only: temp_dir_manager, create_test_cache_dir, &
                          ensure_cache_structure, fortran_with_isolated_cache
    implicit none

    type(test_result_t), allocatable :: results(:)
    type(test_result_t) :: result
    type(temp_dir_manager) :: temp_mgr

    character(len=:), allocatable :: test_file, output, command
    character(len=1024) :: test_cache_dir
    logical :: success
    integer :: i, exit_code

    allocate (results(0))

    call temp_mgr%create('emission_pipeline')
    test_cache_dir = create_test_cache_dir('emission_pipeline')
    call ensure_cache_structure(test_cache_dir, success)
    if (.not. success) then
        write (error_unit, '(a)') 'Failed to create test cache directory'
        stop 1
    end if

    test_file = temp_mgr%get_file_path('simple.f90')
    open (unit=20, file=test_file, status='replace')
    write (20, '(a)') 'program simple'
    write (20, '(a)') '  implicit none'
    write (20, '(a)') '  integer :: x'
    write (20, '(a)') '  x = 42'
    write (20, '(a)') '  print *, x'
    write (20, '(a)') 'end program simple'
    close (20)

    ! Test 1: --emit-hlfir should produce standard MLIR (memref/func/arith)
    result%name = "test_emit_hlfir_produces_standard_mlir"
    command = fortran_with_isolated_cache('emission_hlfir')// &
              ' --emit-hlfir '//test_file
    call run_fortran_command(command, output, exit_code)
    result%passed = exit_code == 0 .and. &
                    contains(output, 'module {') .and. &
                    contains(output, 'func.func @_QQmain')
    result%message = merge("HLFIR emission produces standard MLIR", &
                           "HLFIR emission failed", result%passed)
    results = [results, result]

    ! Test 2: --emit-fir should produce partially lowered MLIR
    result%name = "test_emit_fir_produces_lowered_mlir"
    command = fortran_with_isolated_cache('emission_fir')// &
              ' --emit-fir '//test_file
    call run_fortran_command(command, output, exit_code)
    result%passed = exit_code == 0 .and. &
                    contains(output, 'module {')
    result%message = merge("FIR emission produces lowered MLIR", &
                           "FIR emission failed", result%passed)
    results = [results, result]

    ! Test 3: --emit-llvm should produce LLVM IR
    result%name = "test_emit_llvm_produces_llvm_ir"
    command = fortran_with_isolated_cache('emission_llvm')// &
              ' --emit-llvm '//test_file
    call run_fortran_command(command, output, exit_code)
    result%passed = exit_code == 0 .and. &
                    (contains(output, 'define') .or. contains(output, '@_QQmain'))
    result%message = merge("LLVM emission produces LLVM IR", &
                           "LLVM emission failed", result%passed)
    results = [results, result]

    ! Test 4: Different emission levels should produce different outputs
    result%name = "test_emission_levels_differ"
    character(len=:), allocatable :: hlfir_output, fir_output, llvm_output

    ! Get HLFIR output
    command = fortran_with_isolated_cache('emission_diff_hlfir')// &
              ' --emit-hlfir '//test_file
    call run_fortran_command(command, hlfir_output, exit_code)

    ! Get FIR output
    command = fortran_with_isolated_cache('emission_diff_fir')// &
              ' --emit-fir '//test_file
    call run_fortran_command(command, fir_output, exit_code)

    ! Get LLVM output
    command = fortran_with_isolated_cache('emission_diff_llvm')// &
              ' --emit-llvm '//test_file
    call run_fortran_command(command, llvm_output, exit_code)

    result%passed = hlfir_output /= fir_output .and. &
                    fir_output /= llvm_output .and. &
                    hlfir_output /= llvm_output
    result%message = merge("Emission levels produce different outputs", &
                           "Emission levels produce same output", result%passed)
    results = [results, result]

    call test_summary(results)

end program test_emission_pipeline
