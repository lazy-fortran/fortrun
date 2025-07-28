program main
    use cli, only: parse_arguments
    use runner, only: run_fortran_file
    use frontend_integration, only: compile_with_frontend, compile_with_frontend_debug, is_simple_fortran_file
    use frontend, only: compile_source, compile_from_tokens_json, compile_from_ast_json, compile_from_semantic_json, &
                        compilation_options_t
    use cache, only: clear_cache, get_cache_info
    use debug_state, only: set_debug_flags
    use logger, only: set_verbose_level
    use notebook_parser
    use notebook_executor
    use notebook_renderer
    use temp_utils, only: create_temp_dir, get_temp_file_path, create_temp_file
    use test_cli, only: handle_test_command
    implicit none

  character(len=256) :: filename, custom_cache_dir, custom_config_dir, notebook_output, custom_flags
    character(len=256) :: compile_output_file
  logical :: show_help, no_wait, notebook_mode, standardize_only, clear_cache_flag, cache_info_flag
    logical :: debug_tokens, debug_ast, debug_semantic, debug_standardize, debug_codegen
  logical :: from_tokens, from_ast, from_semantic, show_version, compile_mode, enable_ad
    logical :: emit_hlfir, emit_fir, emit_llvm, emit_f90
    integer :: exit_code, verbose_level, parallel_jobs
    type(notebook_t) :: notebook
    type(execution_result_t) :: results
    character(len=256) :: first_arg

    ! Check for test command first
    if (command_argument_count() > 0) then
        call get_command_argument(1, first_arg)
        if (trim(first_arg) == '--test') then
            call handle_test_subcommand()
            stop 0
        end if
    end if

  call parse_arguments(filename, show_help, verbose_level, custom_cache_dir, custom_config_dir, &
                      parallel_jobs, no_wait, notebook_mode, notebook_output, standardize_only, custom_flags, &
           clear_cache_flag, cache_info_flag, debug_tokens, debug_ast, debug_semantic, &
                         debug_standardize, debug_codegen, &
  from_tokens, from_ast, from_semantic, show_version, compile_mode, compile_output_file, enable_ad, &
                         emit_hlfir, emit_fir, emit_llvm, emit_f90)

    ! Initialize logging based on verbose level
    call set_verbose_level(verbose_level)

    if (show_help) then
        call print_help()
        stop 0
    end if

    if (show_version) then
        print '(a)', 'fortran version 2025.07.git'
        stop 0
    end if

    if (clear_cache_flag) then
        call handle_clear_cache(custom_cache_dir, filename, verbose_level)
        stop 0
    end if

    if (cache_info_flag) then
        call handle_cache_info(custom_cache_dir)
        stop 0
    end if

    if (standardize_only) then
        call handle_standardize_only(filename)
        stop 0
    end if

    ! Handle MLIR emission flags
    if (emit_hlfir .or. emit_fir .or. emit_llvm .or. emit_f90) then
        call handle_emission_mode(filename, emit_hlfir, emit_fir, emit_llvm, emit_f90, &
                                  compile_output_file, enable_ad)
        stop 0
    end if

    if (from_tokens .or. from_ast .or. from_semantic) then
        call handle_json_input(filename, from_tokens, from_ast, from_semantic, &
              debug_tokens, debug_ast, debug_semantic, debug_standardize, debug_codegen)
        stop 0
    end if

    if (compile_mode) then
      call handle_compile_mode(filename, compile_output_file, debug_tokens, debug_ast, &
                            debug_semantic, debug_standardize, debug_codegen, enable_ad)
        stop 0
    end if

    if (notebook_mode) then
        ! Run in notebook mode
        if (verbose_level > 0) then
            print '(a)', 'Running in notebook mode...'
        end if

        call parse_notebook_file(filename, notebook)
        call execute_notebook(notebook, results, custom_cache_dir, verbose_level)
        call save_notebook_markdown(notebook, results, notebook_output)

        if (verbose_level > 0) then
            print '(a,a)', 'Notebook output saved to: ', trim(notebook_output)
        end if

        call free_notebook(notebook)
        call free_execution_results(results)
    else
        ! Normal execution mode
        ! Set global debug flags for the runner to use
        call set_debug_flags(debug_tokens, debug_ast, debug_semantic, debug_standardize, debug_codegen)

        call run_fortran_file(filename, exit_code, verbose_level, custom_cache_dir, &
                              custom_config_dir, parallel_jobs, no_wait, custom_flags)

        if (exit_code /= 0) then
            stop 1
        end if
    end if

contains

    subroutine print_help()
        print '(a)', 'Usage: fortran [options] <file>'
        print '(a)', ''
        print '(a)', 'Run a Fortran program file with automatic dependency resolution.'
        print '(a)', ''
        print '(a)', 'Arguments:'
        print '(a)', '  <file>        Path to Fortran source file'
        print '(a)', '                .f90/.F90 = Standard Fortran (no preprocessing)'
print '(a)', '                .f/.F     = Lowercase Fortran (frontend with type inference)'
        print '(a)', ''
        print '(a)', 'Options:'
        print '(a)', '  -h, --help        Show this help message'
        print '(a)', '  -v, --verbose 1   Show FPM output'
        print '(a)', '  -vv, --verbose 2  Show detailed FPM output'
        print '(a)', '  -j, --jobs N      (Reserved for future use)'
        print '(a)', '  --cache-dir DIR   Use custom cache directory'
        print '(a)', '  --config-dir DIR  Use custom config directory'
        print '(a)', '  --flag FLAGS      Pass custom flags to FPM compiler'
print '(a)', '                    (.f90: user flags only, .f: opinionated + user flags)'
        print '(a)', '  --no-wait         Fail immediately if cache is locked'
    print '(a)', '  --standardize     Output standardized content to STDOUT (.f files → F90)'
        print '(a)', '  --emit-f90        Synonym for --standardize'
        print '(a)', '  --emit-hlfir      Emit HLFIR (High-Level Fortran IR) to STDOUT'
  print '(a)', '  --emit-fir        Emit FIR (Fortran IR, lowered from HLFIR) to STDOUT'
        print '(a)', '  --emit-llvm       Emit LLVM IR (lowered from FIR) to STDOUT'
        print '(a)', '  --compile         Compile to object code via full MLIR pipeline'
        print '(a)', '  --enable-ad       Enable automatic differentiation with Enzyme'
        print '(a)', '  -o, --output FILE Output file for --compile/--emit-* modes'
        print '(a)', ''
        print '(a)', 'Cache Management:'
        print '(a)', '  --clear-cache     Clear all cached files'
        print '(a)', '  --cache-info      Show cache statistics'
        print '(a)', ''
        print '(a)', 'Notebook Mode:'
        print '(a)', '  --notebook        Run as notebook with cells and output capture'
        print '(a)', '  -o, --output FILE Output markdown file (default: <input>.md)'
        print '(a)', ''
        print '(a)', 'JSON Pipeline Input:'
        print '(a)', '  --from-tokens     Read tokens from JSON file (skip lexing)'
      print '(a)', '  --from-ast        Read AST from JSON file (skip lexing + parsing)'
   print '(a)', '  --from-semantic   Read semantic AST from JSON file (skip to codegen)'
        print '(a)', ''
        print '(a)', 'Debug Output (JSON):'
        print '(a)', '  --debug-tokens    Output tokens as JSON'
        print '(a)', '  --debug-ast       Output AST as JSON'
        print '(a)', '  --debug-semantic  Output semantic analysis as JSON'
        print '(a)', '  --debug-codegen   Output generated code as JSON'
        print '(a)', ''
        print '(a)', 'Environment:'
   print '(a)', '  OMP_NUM_THREADS   Number of parallel build threads (FPM uses OpenMP)'
    end subroutine print_help

    subroutine handle_standardize_only(input_file)
        character(len=*), intent(in) :: input_file
        character(len=256) :: temp_output, error_msg
        character(len=1024) :: line
        integer :: unit, ios
        logical :: is_lowercase_fortran

        ! Check if input is a .f file (lowercase fortran)
        is_lowercase_fortran = is_simple_fortran_file(input_file)

        ! Create temporary output file
        temp_output = create_temp_file('fortran_main_output', '.f90')

        ! Process based on file type
        if (is_lowercase_fortran) then
            ! Compile with frontend to Fortran IR
            if (debug_tokens .or. debug_ast .or. debug_semantic .or. debug_standardize .or. debug_codegen) then
        call compile_with_frontend_debug(input_file, temp_output, error_msg, debug_tokens, debug_ast, &
                                       debug_semantic, debug_standardize, debug_codegen)
            else
                call compile_with_frontend(input_file, temp_output, error_msg)
            end if
        else
            ! For standard Fortran files, just copy them as-is
            block
                use system_utils, only: escape_shell_arg
         call execute_command_line('cp "'//trim(escape_shell_arg(input_file))//'" "'// &
                                 trim(escape_shell_arg(temp_output))//'"', exitstat=ios)
            end block
            if (ios /= 0) then
                error_msg = 'Failed to copy file'
            else
                error_msg = ''
            end if
        end if

        if (len_trim(error_msg) > 0) then
            write (*, '(a,a)') 'Error: ', trim(error_msg)
            stop 1
        end if

        ! Output the preprocessed content to STDOUT
        open (newunit=unit, file=temp_output, status='old', action='read', iostat=ios)
        if (ios == 0) then
            do
                read (unit, '(A)', iostat=ios) line
                if (ios /= 0) exit
                write (*, '(A)') trim(line)
            end do
            close (unit)

            ! Clean up temporary file
            open (newunit=unit, file=temp_output, status='old', iostat=ios)
            if (ios == 0) then
                close (unit, status='delete')
            end if
        else
            write (*, '(a)') 'Error: Failed to read preprocessed output'
            stop 1
        end if

    end subroutine handle_standardize_only

    subroutine handle_compile_mode(input_file, output_file, debug_tokens, debug_ast, &
                            debug_semantic, debug_standardize, debug_codegen, enable_ad)
        character(len=*), intent(in) :: input_file
        character(len=*), intent(in) :: output_file
        logical, intent(in) :: debug_tokens, debug_ast, debug_semantic, debug_standardize, debug_codegen, enable_ad

        type(compilation_options_t) :: options
        character(len=256) :: error_msg
        character(len=:), allocatable :: default_output

        ! Set up compilation options
        options%compile_mode = .true.
        options%enable_ad = enable_ad
        options%debug_tokens = debug_tokens
        options%debug_ast = debug_ast
        options%debug_semantic = debug_semantic
        options%debug_standardize = debug_standardize
        options%debug_codegen = debug_codegen

        ! Determine output file
        if (output_file /= '') then
            options%output_file = output_file
        else
            ! Default to input file with .o extension
            default_output = input_file
            if (index(default_output, '.f90') > 0) then
              default_output = default_output(1:index(default_output, '.f90') - 1)//'.o'
            else if (index(default_output, '.f') > 0) then
                default_output = default_output(1:index(default_output, '.f') - 1)//'.o'
            else
                default_output = default_output//'.o'
            end if
            options%output_file = default_output
        end if

        ! Compile the source file
        call compile_source(input_file, options, error_msg)

        if (len_trim(error_msg) > 0) then
            write (*, '(a,a)') 'Error: ', trim(error_msg)
            stop 1
        end if
    end subroutine handle_compile_mode

subroutine handle_emission_mode(input_file, emit_hlfir, emit_fir, emit_llvm, emit_f90, &
                                    output_file, enable_ad)
        character(len=*), intent(in) :: input_file
        logical, intent(in) :: emit_hlfir, emit_fir, emit_llvm, emit_f90
        character(len=*), intent(in) :: output_file
        logical, intent(in) :: enable_ad

        type(compilation_options_t) :: options
        character(len=256) :: error_msg

        if (emit_f90) then
            ! This is handled by standardize_only flag
            call handle_standardize_only(input_file)
            return
        end if

        ! Set up compilation options for emission
        options%compile_mode = .false.
        options%enable_ad = enable_ad
        options%emit_hlfir = emit_hlfir
        options%emit_fir = emit_fir
        options%emit_llvm = emit_llvm

        if (len_trim(output_file) > 0) then
            options%output_file = trim(output_file)
        else
            options%output_file = ""
        end if

        ! Use frontend's compile_source
        call compile_source(input_file, options, error_msg)

        if (len_trim(error_msg) > 0) then
            write (*, '(a,a)') 'Error: ', trim(error_msg)
            stop 1
        end if
    end subroutine handle_emission_mode

    subroutine handle_json_input(json_file, from_tokens, from_ast, from_semantic, &
              debug_tokens, debug_ast, debug_semantic, debug_standardize, debug_codegen)
        character(len=*), intent(in) :: json_file
        logical, intent(in) :: from_tokens, from_ast, from_semantic
        logical, intent(in) :: debug_tokens, debug_ast, debug_semantic, debug_standardize, debug_codegen

        type(compilation_options_t) :: options
        character(len=256) :: error_msg
        character(len=256) :: output_file

        ! Set up compilation options
        options%debug_tokens = debug_tokens
        options%debug_ast = debug_ast
        options%debug_semantic = debug_semantic
        options%debug_standardize = debug_standardize
        options%debug_codegen = debug_codegen

        ! Generate output filename based on input JSON
        output_file = json_file
        if (index(output_file, '.') > 0) then
            output_file = output_file(1:index(output_file, '.', back=.true.) - 1)
        end if
        output_file = trim(output_file)//'.f90'
        allocate (character(len=len_trim(output_file)) :: options%output_file)
        options%output_file = output_file

        ! Call appropriate compilation function
        if (from_tokens) then
            call compile_from_tokens_json(json_file, options, error_msg)
        else if (from_ast) then
            call compile_from_ast_json(json_file, options, error_msg)
        else if (from_semantic) then
            call compile_from_semantic_json(json_file, options, error_msg)
        else
            error_msg = "No JSON input type specified"
        end if

        if (len_trim(error_msg) > 0) then
            write (*, '(a,a)') 'Error: ', trim(error_msg)
            stop 1
        end if

        print '(a,a)', 'Generated Fortran code written to: ', trim(output_file)

    end subroutine handle_json_input

    subroutine handle_clear_cache(custom_cache_dir, filename, verbose_level)
        character(len=*), intent(in) :: custom_cache_dir
        character(len=*), intent(in) :: filename
        integer, intent(in) :: verbose_level
        logical :: success
        integer :: exit_code

        if (verbose_level > 0) then
            print '(a)', 'Clearing cache...'
        end if

        call clear_cache(custom_cache_dir, success)

        if (success) then
            if (verbose_level > 0) then
                print '(a)', 'Cache cleared successfully'
            end if

            ! If a filename was provided, run it after clearing cache
            if (len_trim(filename) > 0) then
                if (verbose_level > 0) then
                    print '(a)', 'Running file with cleared cache...'
                end if
           call run_fortran_file(filename, exit_code, verbose_level, custom_cache_dir, &
                                      '', 0, .false., '')
                if (exit_code /= 0) then
                    stop 1
                end if
            end if
        else
            print '(a)', 'Error: Failed to clear cache'
            stop 1
        end if
    end subroutine handle_clear_cache

    subroutine handle_cache_info(custom_cache_dir)
        character(len=*), intent(in) :: custom_cache_dir
        character(len=1024) :: info

        call get_cache_info(custom_cache_dir, info)
        print '(a)', trim(info)
    end subroutine handle_cache_info

    subroutine handle_test_subcommand()
        integer :: nargs, i, test_exit_code
        character(len=256), allocatable :: test_args(:)

        ! Get all arguments except the first one (--test)
        nargs = command_argument_count() - 1

        if (nargs > 0) then
            allocate (test_args(nargs))
            do i = 1, nargs
                call get_command_argument(i + 1, test_args(i))
            end do
            call handle_test_command(test_args, test_exit_code)
            deallocate (test_args)
        else
            ! No additional arguments, run all tests
            allocate (test_args(0))
            call handle_test_command(test_args, test_exit_code)
            deallocate (test_args)
        end if

        if (test_exit_code /= 0) then
            stop 1
        end if
    end subroutine handle_test_subcommand

end program main
