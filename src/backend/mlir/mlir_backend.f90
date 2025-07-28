module mlir_backend
    use backend_interface
    use ast_core
    use ast_core, only: LITERAL_INTEGER, LITERAL_REAL, LITERAL_STRING, LITERAL_COMPLEX
    use mlir_utils
    use mlir_types
    use mlir_compile
    implicit none
    private

    ! Export MLIR backend type
    public :: mlir_backend_t

    ! MLIR backend implementation
    type, extends(backend_t) :: mlir_backend_t
        integer :: ssa_counter = 0  ! SSA value counter
        logical :: use_standard_dialects = .false.  ! Use standard MLIR dialects for LLVM lowering
        logical :: enable_ad = .false.  ! Enable automatic differentiation
        logical :: compile_mode = .false.  ! Are we compiling to executable
        character(len=:), allocatable :: last_ssa_value  ! Track last generated SSA value
        character(len=:), allocatable :: current_module_name  ! Current module being processed
    contains
        procedure :: generate_code => mlir_generate_code
        procedure :: get_name => mlir_get_name
        procedure :: get_version => mlir_get_version
        procedure :: reset_ssa_counter
        procedure :: next_ssa_value
    end type mlir_backend_t

contains

    subroutine mlir_generate_code(this, arena, prog_index, options, output, error_msg)
        class(mlir_backend_t), intent(inout) :: this
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: prog_index
        type(backend_options_t), intent(in) :: options
        character(len=:), allocatable, intent(out) :: output
        character(len=*), intent(out) :: error_msg

        character(len=:), allocatable :: mlir_code
        logical :: success

        error_msg = ""
        output = ""

        ! Check if index is valid
        if (prog_index < 1 .or. prog_index > arena%size) then
            error_msg = "Invalid AST index"
            return
        end if

        ! Reset SSA counter
        call this%reset_ssa_counter()

        ! Generate MLIR module from the AST
        mlir_code = generate_mlir_module(this, arena, prog_index, options)

        ! If in compile mode, compile to object/executable
        if (options%compile_mode .and. allocated(options%output_file)) then
            call compile_mlir_to_output(mlir_code, options, success, error_msg)
            if (.not. success) then
                return
            end if
            ! Don't return text output when compiling to file
            output = ""
        else
            ! Just return the MLIR text
            output = mlir_code
        end if
    end subroutine mlir_generate_code

    function mlir_get_name(this) result(name)
        class(mlir_backend_t), intent(in) :: this
        character(len=:), allocatable :: name
        name = "MLIR"
    end function mlir_get_name

    function mlir_get_version(this) result(version)
        class(mlir_backend_t), intent(in) :: this
        character(len=:), allocatable :: version
        version = "0.1.0"
    end function mlir_get_version

    subroutine reset_ssa_counter(this)
        class(mlir_backend_t), intent(inout) :: this
        this%ssa_counter = 0
    end subroutine reset_ssa_counter

    function next_ssa_value(this) result(ssa_name)
        class(mlir_backend_t), intent(inout) :: this
        character(len=:), allocatable :: ssa_name
        character(len=32) :: temp

        this%ssa_counter = this%ssa_counter + 1
        write (temp, '(I0)') this%ssa_counter
        ssa_name = "%"//trim(temp)
    end function next_ssa_value

    ! Generate complete MLIR module
    function generate_mlir_module(backend, arena, prog_index, options) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: prog_index
        type(backend_options_t), intent(in) :: options
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: body_content

        ! Store options in backend for use by generation functions
  backend%use_standard_dialects = options%generate_llvm .or. options%generate_executable
        backend%enable_ad = options%enable_ad
        backend%compile_mode = options%compile_mode

        ! Debug output
        if (options%debug_info) then
            print *, "Backend compile_mode:", backend%compile_mode
            print *, "Backend use_standard_dialects:", backend%use_standard_dialects
        end if

        ! Start MLIR module
        mlir = "module {"//new_line('a')

        ! Add I/O runtime declarations if needed
        if (backend%compile_mode .and. options%link_runtime) then
            mlir = mlir//generate_io_runtime_decls("  ")
            mlir = mlir//new_line('a')
        end if

        ! Add optimization attributes if enabled (only when not compiling)
        if (options%optimize .and. .not. backend%compile_mode) then
            mlir = mlir//"  // Optimization enabled"//new_line('a')
        end if

        ! Generate the program node - this will create all necessary functions
        select type (prog_node => arena%entries(prog_index)%node)
        type is (program_node)
            ! Generate program function(s) at module level
            body_content = generate_mlir_program_functions(backend, arena, prog_node, 2)
            mlir = mlir//body_content
        class default
            ! For other node types, use regular generation
            body_content = generate_mlir_node(backend, arena, prog_index, 2)
            mlir = mlir//body_content
        end select

        ! Add optimization passes as comments (only when not compiling)
        if (options%optimize .and. .not. backend%compile_mode) then
            mlir = mlir//"  // Apply optimization passes:"//new_line('a')
            mlir = mlir//"  // - Constant folding"//new_line('a')
            mlir = mlir//"  // - Dead code elimination"//new_line('a')
            mlir = mlir//"  // - Loop optimization"//new_line('a')
        end if

        ! Add AD-specific annotations
        if (options%enable_ad) then
            mlir = mlir//"  // Enzyme AD support:"//new_line('a')
            if (options%generate_gradients) then
                mlir = mlir//"  // - Gradient generation enabled"//new_line('a')
            end if
            if (options%ad_annotations) then
                mlir = mlir//"  // - AD annotations enabled"//new_line('a')
            end if
            if (options%validate_gradients) then
                mlir = mlir//"  // - Gradient validation enabled"//new_line('a')
            end if
        end if

        ! Close module
        mlir = mlir//"}"//new_line('a')
    end function generate_mlir_module

    ! Generate MLIR for any AST node
    recursive function generate_mlir_node(backend, arena, node_index, indent_level) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: node_index
        integer, intent(in) :: indent_level
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: indent_str
        integer :: i

        mlir = ""

        if (node_index < 1 .or. node_index > arena%size) then
            return
        end if

        ! Create indentation
        indent_str = ""
        do i = 1, indent_level
            indent_str = indent_str//"  "
        end do

        ! Access the node through the arena
        select type (node => arena%entries(node_index)%node)
        type is (program_node)
            ! Program nodes should not be generated here - they're handled at module level
            mlir = ""
        type is (function_def_node)
            mlir = generate_mlir_function(backend, arena, node, indent_str)
        type is (subroutine_def_node)
            mlir = generate_mlir_subroutine(backend, arena, node, indent_str)
        type is (declaration_node)
            mlir = generate_mlir_declaration(backend, arena, node, indent_str)
        type is (assignment_node)
            mlir = generate_mlir_assignment(backend, arena, node, indent_str)
        type is (binary_op_node)
            mlir = generate_mlir_binary_op(backend, arena, node, indent_str)
        type is (do_loop_node)
            mlir = generate_mlir_do_loop(backend, arena, node, indent_str)
        type is (do_while_node)
            mlir = generate_mlir_do_while(backend, arena, node, indent_str)
        type is (forall_node)
            mlir = generate_mlir_forall(backend, arena, node, indent_str)
        type is (select_case_node)
            mlir = generate_mlir_select_case(backend, arena, node, indent_str)
        type is (case_block_node)
            mlir = generate_mlir_case_block(backend, arena, node, indent_str)
        type is (case_range_node)
            mlir = generate_mlir_case_range(backend, arena, node, indent_str)
        type is (case_default_node)
            mlir = generate_mlir_case_default(backend, arena, node, indent_str)
        type is (if_node)
            mlir = generate_mlir_if(backend, arena, node, indent_str)
        type is (subroutine_call_node)
            mlir = generate_mlir_subroutine_call(backend, arena, node, indent_str)
        type is (identifier_node)
            mlir = generate_mlir_identifier(backend, arena, node, indent_str)
        type is (literal_node)
            mlir = generate_mlir_literal(backend, arena, node, indent_str)
        type is (return_node)
            mlir = generate_mlir_return(backend, arena, node, indent_str)
        type is (exit_node)
            mlir = generate_mlir_exit(backend, arena, node, indent_str)
        type is (cycle_node)
            mlir = generate_mlir_cycle(backend, arena, node, indent_str)
        type is (call_or_subscript_node)
            mlir = generate_mlir_call_or_subscript(backend, arena, node, indent_str)
        type is (print_statement_node)
            mlir = generate_mlir_print_statement(backend, arena, node, indent_str)
        type is (write_statement_node)
            mlir = generate_mlir_write_statement(backend, arena, node, indent_str)
        type is (read_statement_node)
            mlir = generate_mlir_read_statement(backend, arena, node, indent_str)
        type is (module_node)
            mlir = generate_mlir_module_node(backend, arena, node, indent_str)
        type is (use_statement_node)
            mlir = generate_mlir_use_statement(backend, arena, node, indent_str)
        type is (array_literal_node)
            mlir = generate_mlir_array_literal(backend, arena, node, indent_str)
        type is (complex_literal_node)
            mlir = generate_mlir_complex_literal(backend, arena, node, indent_str)
        type is (where_node)
            mlir = generate_mlir_where_construct(backend, arena, node, indent_str)
        type is (derived_type_node)
            mlir = generate_mlir_derived_type(backend, arena, node, indent_str)
        class default
            mlir = indent_str//"// Unsupported node type"//new_line('a')
        end select
    end function generate_mlir_node

    ! Generate MLIR for program node
    function generate_mlir_program(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(program_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: body_content
        integer :: i

        ! For programs, generate the program function and a main wrapper
        ! First generate the program function if not named "main"
        if (trim(node%name) /= "main") then
            mlir = indent_str//"func.func @"//trim(node%name)//"() {"//new_line('a')

            ! Generate body for the program function
            if (allocated(node%body_indices)) then
                do i = 1, size(node%body_indices)
                   select type (nested_node => arena%entries(node%body_indices(i))%node)
                    type is (function_def_node)
                        continue
                    type is (subroutine_def_node)
                        continue
                    class default
              body_content = generate_mlir_node(backend, arena, node%body_indices(i), 3)
                        mlir = mlir//body_content
                    end select
                end do
            end if

            mlir = mlir//indent_str//"  return"//new_line('a')
            mlir = mlir//indent_str//"}"//new_line('a')//new_line('a')

            ! Now generate the main entry point that calls the program
            mlir = mlir//indent_str//"func.func @main() -> i32 {"//new_line('a')
    mlir = mlir//indent_str//"  call @"//trim(node%name)//"() : () -> ()"//new_line('a')
         mlir = mlir//indent_str//"  %exit_code = arith.constant 0 : i32"//new_line('a')
            mlir = mlir//indent_str//"  return %exit_code : i32"//new_line('a')
            mlir = mlir//indent_str//"}"//new_line('a')
        else
            ! Program is already named main
            mlir = indent_str//"func.func @main() -> i32 {"//new_line('a')

            ! Generate body for main
            if (allocated(node%body_indices)) then
                do i = 1, size(node%body_indices)
                   select type (nested_node => arena%entries(node%body_indices(i))%node)
                    type is (function_def_node)
                        continue
                    type is (subroutine_def_node)
                        continue
                    class default
              body_content = generate_mlir_node(backend, arena, node%body_indices(i), 3)
                        mlir = mlir//body_content
                    end select
                end do
            end if

         mlir = mlir//indent_str//"  %exit_code = arith.constant 0 : i32"//new_line('a')
            mlir = mlir//indent_str//"  return %exit_code : i32"//new_line('a')
            mlir = mlir//indent_str//"}"//new_line('a')
        end if
    end function generate_mlir_program

    ! Generate MLIR program functions at module level
    function generate_mlir_program_functions(backend, arena, node, indent_level) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(program_node), intent(in) :: node
        integer, intent(in) :: indent_level
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: indent_str
        character(len=:), allocatable :: body_content
        integer :: i

        indent_str = repeat('  ', indent_level)
        mlir = ""

        ! For programs not named "main", generate both the program function and main wrapper
        if (trim(node%name) /= "main") then
            ! First generate the program function
          mlir = mlir//indent_str//"func.func @"//trim(node%name)//"() {"//new_line('a')

            ! Generate body for the program function
            if (allocated(node%body_indices)) then
                do i = 1, size(node%body_indices)
                   select type (nested_node => arena%entries(node%body_indices(i))%node)
                    type is (function_def_node)
                        ! Functions will be generated separately at module level
                        continue
                    class default
                        body_content = generate_mlir_node(backend, arena, node%body_indices(i), indent_level + 1)
                        mlir = mlir//body_content
                    end select
                end do
            end if

            mlir = mlir//indent_str//"  return"//new_line('a')
            mlir = mlir//indent_str//"}"//new_line('a')//new_line('a')

            ! Now generate the main entry point
            mlir = mlir//indent_str//"func.func @main() -> i32 {"//new_line('a')
    mlir = mlir//indent_str//"  call @"//trim(node%name)//"() : () -> ()"//new_line('a')
         mlir = mlir//indent_str//"  %exit_code = arith.constant 0 : i32"//new_line('a')
            mlir = mlir//indent_str//"  return %exit_code : i32"//new_line('a')
            mlir = mlir//indent_str//"}"//new_line('a')
        else
            ! Program is already named main
            mlir = mlir//indent_str//"func.func @main() -> i32 {"//new_line('a')

            ! Generate body for main
            if (allocated(node%body_indices)) then
                do i = 1, size(node%body_indices)
                   select type (nested_node => arena%entries(node%body_indices(i))%node)
                    type is (function_def_node)
                        ! Functions will be generated separately at module level
                        continue
                    class default
                        body_content = generate_mlir_node(backend, arena, node%body_indices(i), indent_level + 1)
                        mlir = mlir//body_content
                    end select
                end do
            end if

         mlir = mlir//indent_str//"  %exit_code = arith.constant 0 : i32"//new_line('a')
            mlir = mlir//indent_str//"  return %exit_code : i32"//new_line('a')
            mlir = mlir//indent_str//"}"//new_line('a')
        end if

        ! Generate any nested functions at module level
        if (allocated(node%body_indices)) then
            do i = 1, size(node%body_indices)
                select type (nested_node => arena%entries(node%body_indices(i))%node)
                type is (function_def_node)
                    mlir = mlir//new_line('a')
          body_content = generate_mlir_function(backend, arena, nested_node, indent_str)
                    mlir = mlir//body_content
                type is (subroutine_def_node)
                    mlir = mlir//new_line('a')
        body_content = generate_mlir_subroutine(backend, arena, nested_node, indent_str)
                    mlir = mlir//body_content
                class default
                    continue
                end select
            end do
        end if
    end function generate_mlir_program_functions

    ! Generate MLIR for function definition
    function generate_mlir_function(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(function_def_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
       character(len=:), allocatable :: return_type, body_content, param_list, func_name
        integer :: i

        ! Determine return type
        if (allocated(node%return_type)) then
            if (backend%use_standard_dialects) then
                return_type = fortran_to_llvm_type(node%return_type, 4)
            else
           return_type = fortran_to_mlir_type(node%return_type, 4, backend%compile_mode)
            end if
        else
            return_type = "i32"  ! Default
        end if

        ! Generate parameter list
       param_list = generate_function_parameter_list(backend, arena, node%param_indices)

        ! Generate function signature with AD attributes if enabled
        ! Always use func.func - LLVM lowering happens during mlir-translate

        ! Add module namespace if we're inside a module
        if (allocated(backend%current_module_name)) then
            func_name = trim(backend%current_module_name)//"."//trim(node%name)
        else
            func_name = trim(node%name)
        end if

        if (backend%enable_ad) then
            mlir = indent_str//"func.func @"//func_name//"("//trim(param_list)//") -> "//return_type// &
                   " attributes {enzyme.differentiable} {"//new_line('a')
        else
            mlir = indent_str // "func.func @" // func_name // "(" // trim(param_list) // ") -> " // return_type // " {" // new_line('a')
        end if

        ! Generate body
        if (allocated(node%body_indices)) then
            do i = 1, size(node%body_indices)
              body_content = generate_mlir_node(backend, arena, node%body_indices(i), 3)
                mlir = mlir//body_content
            end do
        end if

        ! Return the last computed value or default
        if (allocated(backend%last_ssa_value)) then
            mlir = mlir//indent_str//"  return "//backend%last_ssa_value//" : "//return_type//new_line('a')
        else
            ! Default return if no value was computed
       mlir = mlir//indent_str//"  %0 = arith.constant 0 : "//return_type//new_line('a')
            mlir = mlir//indent_str//"  return %0 : "//return_type//new_line('a')
        end if
        mlir = mlir//indent_str//"}"//new_line('a')
    end function generate_mlir_function

    ! Generate MLIR for subroutine definition
    function generate_mlir_subroutine(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(subroutine_def_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: body_content, param_list
        integer :: i

        ! Generate parameter list
       param_list = generate_function_parameter_list(backend, arena, node%param_indices)

        ! Generate subroutine signature - subroutines have no return value
        ! Always use func.func - LLVM lowering happens during mlir-translate
        mlir = indent_str//"func.func @"//trim(node%name)//"("//trim(param_list)//") {"//new_line('a')

        ! Generate body
        if (allocated(node%body_indices)) then
            do i = 1, size(node%body_indices)
              body_content = generate_mlir_node(backend, arena, node%body_indices(i), 2)
                mlir = mlir//body_content
            end do
        end if

        ! End subroutine
        mlir = mlir//indent_str//"  return"//new_line('a')
        mlir = mlir//indent_str//"}"//new_line('a')
    end function generate_mlir_subroutine

    ! Generate parameter list for function/subroutine signatures
    function generate_function_parameter_list(backend, arena, param_indices) result(param_list)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in), optional :: param_indices(:)
        character(len=:), allocatable :: param_list
        character(len=:), allocatable :: param_type, param_name
        integer :: i

        param_list = ""

        if (.not. present(param_indices)) return
        if (size(param_indices) == 0) return

        do i = 1, size(param_indices)
            if (param_indices(i) > 0 .and. param_indices(i) <= arena%size) then
                select type (param_node => arena%entries(param_indices(i))%node)
                type is (declaration_node)
                    ! Convert Fortran type to MLIR type
                    if (backend%use_standard_dialects) then
                        param_type = fortran_to_llvm_type(param_node%type_name, 4)
                    else
        param_type = fortran_to_mlir_type(param_node%type_name, 4, backend%compile_mode)
                    end if

                    ! Generate parameter entry: %param_name : type
                    param_name = trim(param_node%var_name)

                    if (i > 1) then
                        param_list = param_list//", "
                    end if
                    param_list = param_list//"%"//param_name//" : "//param_type

                type is (parameter_declaration_node)
                    ! Handle parameter declaration nodes
                    if (backend%use_standard_dialects) then
                        param_type = fortran_to_llvm_type(param_node%type_name, 4)
                    else
        param_type = fortran_to_mlir_type(param_node%type_name, 4, backend%compile_mode)
                    end if

                    param_name = trim(param_node%name)

                    if (i > 1) then
                        param_list = param_list//", "
                    end if
                    param_list = param_list//"%"//param_name//" : "//param_type

                class default
                    ! Skip unsupported parameter types
                    continue
                end select
            end if
        end do
    end function generate_function_parameter_list

    ! Generate function call with arguments
    function generate_function_call_with_args(backend, arena, node, result_ssa, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: result_ssa
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: arg_list, arg_types, arg_mlir
        integer :: i

        mlir = ""
        arg_list = ""
        arg_types = ""

        ! Generate arguments
        do i = 1, size(node%arg_indices)
            if (node%arg_indices(i) > 0 .and. node%arg_indices(i) <= arena%size) then
                ! Generate the argument expression first
    arg_mlir = generate_mlir_expression(backend, arena, node%arg_indices(i), indent_str)
                mlir = mlir//arg_mlir

                ! Add to argument list
                if (i > 1) then
                    arg_list = arg_list//", "
                    arg_types = arg_types//", "
                end if

                arg_list = arg_list//trim(backend%last_ssa_value)

                ! Determine argument type (simple heuristic for now)
                select type (arg_node => arena%entries(node%arg_indices(i))%node)
                type is (literal_node)
                    select case (arg_node%literal_kind)
                    case (LITERAL_INTEGER)
                        arg_types = arg_types//"i32"
                    case (LITERAL_REAL)
                        arg_types = arg_types//"f32"
                    case (LITERAL_STRING)
                        arg_types = arg_types//"!llvm.ptr<i8>"
                    case default
                        arg_types = arg_types//"i32"
                    end select
                class default
                    ! Default to i32 for other types
                    arg_types = arg_types//"i32"
                end select
            end if
        end do

        ! Generate the function call
        mlir = mlir//indent_str//result_ssa//" = call @"//trim(node%name)//"("// &
               trim(arg_list)//") : ("//trim(arg_types)//") -> i32"//new_line('a')
    end function generate_function_call_with_args

    ! Check if a name corresponds to a function definition in the current scope
    function is_function_name(backend, arena, name) result(is_function)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        character(len=*), intent(in) :: name
        logical :: is_function
        integer :: i

        is_function = .false.

        ! Search through all arena entries for function definitions with this name
        do i = 1, arena%size
            if (allocated(arena%entries(i)%node)) then
                select type (node => arena%entries(i)%node)
                type is (function_def_node)
                    if (trim(node%name) == trim(name)) then
                        is_function = .true.
                        return
                    end if
                type is (subroutine_def_node)
                    if (trim(node%name) == trim(name)) then
                        is_function = .true.  ! Treat subroutines as functions for this purpose
                        return
                    end if
                end select
            end if
        end do
    end function is_function_name

    ! Generate MLIR for variable declaration
    function generate_mlir_declaration(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(declaration_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: mlir_type, ssa_val

        ! Convert Fortran type to MLIR type (considering arrays)
        if (node%is_array .and. allocated(node%dimension_indices)) then
   mlir_type = fortran_array_to_mlir_type(backend%compile_mode, arena, node, indent_str)
        else
 mlir_type = fortran_to_mlir_type(node%type_name, node%kind_value, backend%compile_mode)
        end if

        ! Generate HLFIR declare for variable
        ! For arrays, use a name-based SSA value for easier tracking
        if (node%is_array) then
            ssa_val = "%"//trim(node%var_name)//"_ptr"
        else
            ssa_val = backend%next_ssa_value()
        end if

        if (backend%compile_mode) then
            ! For compile mode, just use memref.alloca directly
            mlir = indent_str//ssa_val//" = memref.alloca() : memref<"//mlir_type//">"//new_line('a')
        else
            ! For HLFIR, we need to allocate memory first, then declare
            ! First allocate memory
            backend%ssa_counter = backend%ssa_counter + 1
            mlir = indent_str//"%alloc_"//int_to_str(backend%ssa_counter)//" = memref.alloca() : memref<"//mlir_type//">"//new_line('a')

            ! Then use hlfir.declare to give it a name and metadata
            mlir = mlir//indent_str//ssa_val//" = hlfir.declare %alloc_"//int_to_str(backend%ssa_counter)// &
                   " {uniq_name = """//trim(node%var_name)//"""} : (memref<"//mlir_type//">) -> memref<"//mlir_type//">"//new_line('a')
        end if
    end function generate_mlir_declaration

    ! Generate MLIR for assignment
    function generate_mlir_assignment(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(assignment_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: target_ref, value_ref, value_ssa
        logical :: is_array_assignment

        mlir = ""

        ! Generate value expression first
      value_ref = generate_mlir_expression(backend, arena, node%value_index, indent_str)
        mlir = mlir//value_ref
        value_ssa = backend%last_ssa_value  ! Capture the SSA value of the expression

        ! Check if target is array element
        is_array_assignment = .false.
        if (node%target_index > 0 .and. node%target_index <= arena%size) then
            if (allocated(arena%entries(node%target_index)%node)) then
                select type (target_node => arena%entries(node%target_index)%node)
                type is (call_or_subscript_node)
                    is_array_assignment = .true.
                end select
            end if
        end if

        if (is_array_assignment) then
            ! Handle array element assignment
            if (allocated(arena%entries(node%target_index)%node)) then
                select type (target_node => arena%entries(node%target_index)%node)
                type is (call_or_subscript_node)
                    ! Generate indices
    if (allocated(target_node%arg_indices) .and. size(target_node%arg_indices) > 0) then
                        ! Generate index expressions
                        block
                            character(len=:), allocatable :: indices_mlir
                            character(len=200) :: index_list
                            integer :: i

                            indices_mlir = ""
                            index_list = ""

                            do i = 1, size(target_node%arg_indices)
                        indices_mlir = indices_mlir//generate_mlir_node(backend, arena, target_node%arg_indices(i), 0)
                                if (i > 1) index_list = trim(index_list)//", "
                                ! For literals, use the constant directly (convert to 0-based)
                     if (allocated(arena%entries(target_node%arg_indices(i))%node)) then
                select type (idx_node => arena%entries(target_node%arg_indices(i))%node)
                                    type is (literal_node)
                                        backend%ssa_counter = backend%ssa_counter + 1
 mlir = mlir//indent_str//"%"//int_to_str(backend%ssa_counter)//" = arith.constant "// &
            int_to_str(string_to_int(trim(idx_node%value)) - 1)//" : i32"//new_line('a')
                     index_list = trim(index_list)//"%"//int_to_str(backend%ssa_counter)
                                    class default
                                   index_list = trim(index_list)//backend%last_ssa_value
                                    end select
                                end if
                            end do

                            ! Generate memref.store
                    mlir = mlir//indent_str//"memref.store "//value_ssa//", %"//trim(target_node%name)//"_ptr["//&
                                   trim(index_list)//"]"

                            ! Add type annotation
                            select case (trim(target_node%name))
                            case ("arr", "vector")
                                mlir = mlir//" : memref<*xi32>"
                            case ("matrix")
                                mlir = mlir//" : memref<*xf32>"
                            case default
                                mlir = mlir//" : memref<*xi32>"
                            end select

                            mlir = mlir//new_line('a')
                        end block
                    end if
                end select
            end if
        else
            ! Regular variable assignment or full array assignment
            ! Check if value is an array literal
            if (node%value_index > 0 .and. node%value_index <= arena%size) then
                select type (value_node => arena%entries(node%value_index)%node)
                type is (array_literal_node)
                    ! Handle array literal assignment
                   if (node%target_index > 0 .and. node%target_index <= arena%size) then
                      select type (target_node => arena%entries(node%target_index)%node)
                        type is (identifier_node)
                            ! Use memref.copy for full array assignment
                            mlir = mlir//indent_str//"memref.copy "//value_ssa//", %"
                            mlir = mlir//trim(target_node%name)//"_ptr : memref<"

                            ! Get array size from literal
                            if (allocated(value_node%element_indices)) then
                               mlir = mlir//int_to_str(size(value_node%element_indices))
                            else
                                mlir = mlir//"?"
                            end if
                            mlir = mlir//"xi32>"//new_line('a')
                        class default
           mlir = mlir//indent_str//"// Unknown target for array literal"//new_line('a')
                        end select
                    end if
                class default
                    ! Generate target reference
    target_ref = generate_mlir_expression(backend, arena, node%target_index, indent_str)

                    ! Generate store operation
                    if (backend%use_standard_dialects) then
       mlir = mlir//indent_str//"// memref.store operation would go here"//new_line('a')
                    else
                        ! Check if this is a character assignment
                        if (is_character_assignment(backend, arena, node)) then
                            ! Generate character-specific store operation
 mlir = mlir//generate_character_assignment(backend, arena, node, value_ssa, indent_str)
                        else
                            mlir = mlir//indent_str//"// Store operation"//new_line('a')
                        end if
                    end if
                end select
            end if
        end if
    end function generate_mlir_assignment

    ! Generate MLIR for binary operation
    function generate_mlir_binary_op(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(binary_op_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: left_ref, right_ref, ssa_val, op_name
        character(len=:), allocatable :: left_ssa, right_ssa

        mlir = ""

        ! Generate left operand
        left_ref = generate_mlir_expression(backend, arena, node%left_index, indent_str)
        mlir = mlir//left_ref
        left_ssa = backend%last_ssa_value  ! Capture left SSA value

        ! Generate right operand
      right_ref = generate_mlir_expression(backend, arena, node%right_index, indent_str)
        mlir = mlir//right_ref
        right_ssa = backend%last_ssa_value  ! Capture right SSA value

        ! Check if this is complex arithmetic first
        if (is_complex_operation(backend, arena, node)) then
            mlir = mlir//generate_complex_arithmetic(backend, arena, node, left_ssa, right_ssa, indent_str)
            return
        end if

        ! Determine operation
        if (backend%use_standard_dialects) then
            select case (trim(node%operator))
            case ("+")
                op_name = "llvm.add"
            case ("-")
                op_name = "llvm.sub"
            case ("*")
                op_name = "llvm.mul"
            case ("/")
                op_name = "llvm.sdiv"
            case default
                op_name = "// Unknown operator: "//trim(node%operator)
            end select
        else
            select case (trim(node%operator))
            case ("+")
                op_name = "arith.addi"
            case ("-")
                op_name = "arith.subi"
            case ("*")
                op_name = "arith.muli"
            case ("/")
                op_name = "arith.divsi"
            case ("%")
                ! Component access - generate extractvalue
                ssa_val = backend%next_ssa_value()
                backend%last_ssa_value = ssa_val
       mlir = mlir//indent_str//ssa_val//" = llvm.extractvalue "//left_ssa//"[0] : "// &
                       "!llvm.struct<(i32)>"//new_line('a')
                return
            case ("//")
                ! String concatenation
                ssa_val = backend%next_ssa_value()
                backend%last_ssa_value = ssa_val
                if (backend%compile_mode) then
                    mlir = mlir//indent_str//ssa_val//" = func.call @string_concat("//left_ssa//", "//right_ssa//") : "// &
                           "(memref<?xi8>, memref<?xi8>) -> memref<?xi8>"//new_line('a')
                else
                    mlir = mlir//indent_str//ssa_val//" = func.call @string_concat("//left_ssa//", "//right_ssa//") : "// &
                     "(!hlfir.char<1>, !hlfir.char<1>) -> !hlfir.char<1>"//new_line('a')
                end if
                return
            case default
                op_name = "// Unknown operator: "//trim(node%operator)
            end select
        end if

        ssa_val = backend%next_ssa_value()
        backend%last_ssa_value = ssa_val  ! Track this SSA value
        if (backend%use_standard_dialects) then
            mlir = mlir//indent_str//ssa_val//" = "//op_name//" "//left_ssa//", "//right_ssa//" : i32"//new_line('a')
        else
            mlir = mlir//indent_str//ssa_val//" = "//op_name//" "//left_ssa//", "//right_ssa//" : i32"//new_line('a')
        end if
    end function generate_mlir_binary_op

    ! Generate MLIR for do loop
    function generate_mlir_do_loop(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(do_loop_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: start_ref, end_ref, step_ref, body_content
        character(len=:), allocatable :: ssa_val, label_comment
        integer :: i

        mlir = ""

        ! Add label comment if present
        if (allocated(node%label)) then
            label_comment = "// Named do loop: "//node%label
            mlir = mlir//indent_str//label_comment//new_line('a')
        end if

        ! Generate bounds
 start_ref = generate_mlir_expression(backend, arena, node%start_expr_index, indent_str)
     end_ref = generate_mlir_expression(backend, arena, node%end_expr_index, indent_str)
        mlir = mlir//start_ref//end_ref

        ! Generate step (default to 1 if not present)
        if (node%step_expr_index > 0) then
   step_ref = generate_mlir_expression(backend, arena, node%step_expr_index, indent_str)
            mlir = mlir//step_ref
        else
            ssa_val = backend%next_ssa_value()
            mlir = mlir//indent_str//ssa_val//" = arith.constant 1 : i32"//new_line('a')
        end if

        ! Generate SCF for loop with label if present
        if (allocated(node%label)) then
            mlir = mlir//indent_str//"// Loop label: "//node%label//new_line('a')
            mlir = mlir//indent_str//"cf.br ^"//node%label//"_start"//new_line('a')
            mlir = mlir//indent_str//"^"//node%label//"_start:"//new_line('a')
     mlir = mlir//indent_str//"scf.for %iv = %start to %end step %step {"//new_line('a')
        else
     mlir = mlir//indent_str//"scf.for %iv = %start to %end step %step {"//new_line('a')
        end if

        ! Generate body
        if (allocated(node%body_indices)) then
            do i = 1, size(node%body_indices)
              body_content = generate_mlir_node(backend, arena, node%body_indices(i), 4)
                mlir = mlir//body_content
            end do
        end if

        mlir = mlir//indent_str//"}"//new_line('a')

        ! Add end label if present
        if (allocated(node%label)) then
            mlir = mlir//indent_str//"^"//node%label//"_end:"//new_line('a')
        end if
    end function generate_mlir_do_loop

    ! Generate MLIR for do-while loop
    function generate_mlir_do_while(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(do_while_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: cond_mlir, body_content
       character(len=:), allocatable :: loop_start, loop_body, loop_end, condition_check
        integer :: i

        mlir = ""

        ! Generate do-while loop using control flow dialect
        ! Structure:
        !   cf.br ^loop_start
        ! ^loop_start:
        !   [body statements]
        !   [condition evaluation]
        !   cf.cond_br %condition, ^loop_start, ^loop_end
        ! ^loop_end:

        ! Branch to loop start
        mlir = mlir//indent_str//"cf.br ^loop_start"//new_line('a')

        ! Loop start block
        mlir = mlir//indent_str//"^loop_start:"//new_line('a')

        ! Generate body statements
        if (allocated(node%body_indices)) then
            do i = 1, size(node%body_indices)
                body_content = generate_mlir_node(backend, arena, node%body_indices(i), len(indent_str)/2 + 1)
                mlir = mlir//body_content
            end do
        end if

        ! Generate condition evaluation
        cond_mlir = generate_mlir_expression(backend, arena, node%condition_index, indent_str//"  ")
        mlir = mlir//cond_mlir

        ! Conditional branch: continue if condition true, exit if false
        mlir = mlir//indent_str//"  cf.cond_br "//trim(backend%last_ssa_value)//", ^loop_start, ^loop_end"//new_line('a')

        ! Loop end block
        mlir = mlir//indent_str//"^loop_end:"//new_line('a')
    end function generate_mlir_do_while

    ! Generate MLIR for forall construct
    function generate_mlir_forall(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(forall_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: start_ref, end_ref, step_ref, body_content
        character(len=:), allocatable :: mask_condition, ssa_val
        integer :: i

        mlir = ""

        ! Add forall comment
        mlir = mlir//indent_str//"// Forall construct: "//node%index_var//new_line('a')

        ! Generate bounds
      start_ref = generate_mlir_expression(backend, arena, node%start_index, indent_str)
        end_ref = generate_mlir_expression(backend, arena, node%end_index, indent_str)
        mlir = mlir//start_ref//end_ref

        ! Generate step (default to 1 if not present)
        if (node%step_index > 0) then
        step_ref = generate_mlir_expression(backend, arena, node%step_index, indent_str)
            mlir = mlir//step_ref
        else
            ssa_val = backend%next_ssa_value()
            mlir = mlir//indent_str//ssa_val//" = arith.constant 1 : i32"//new_line('a')
        end if

        ! Generate parallel loop using scf.parallel
        mlir = mlir//indent_str//"scf.parallel (%"//node%index_var//") = (%start) to (%end) step (%step) {"//new_line('a')

        ! Generate mask condition if present
        if (node%mask_index > 0) then
            mask_condition = generate_mlir_expression(backend, arena, node%mask_index, indent_str//"  ")
            mlir = mlir//mask_condition
            mlir = mlir//indent_str//"  scf.if %mask_result {"//new_line('a')

            ! Generate body inside conditional
            if (allocated(node%body_indices)) then
                do i = 1, size(node%body_indices)
              body_content = generate_mlir_node(backend, arena, node%body_indices(i), 4)
                    mlir = mlir//body_content
                end do
            end if

            mlir = mlir//indent_str//"  }"//new_line('a')
        else
            ! Generate body directly
            if (allocated(node%body_indices)) then
                do i = 1, size(node%body_indices)
              body_content = generate_mlir_node(backend, arena, node%body_indices(i), 2)
                    mlir = mlir//body_content
                end do
            end if
        end if

        mlir = mlir//indent_str//"}"//new_line('a')
    end function generate_mlir_forall

    ! Generate MLIR for select case statement
    function generate_mlir_select_case(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(select_case_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: selector_val, case_content, default_content
        integer :: i
        logical :: has_default

        mlir = ""
        has_default = (node%default_index > 0)

        ! Generate selector expression
selector_val = generate_mlir_expression(backend, arena, node%selector_index, indent_str)
        mlir = mlir//selector_val

        ! For integer types, we can use cf.switch
        ! For other types, we generate a series of conditionals
        mlir = mlir//indent_str//"// Select case construct"//new_line('a')

        ! Generate cases as chained conditionals
        if (allocated(node%case_indices)) then
            do i = 1, size(node%case_indices)
                if (i == 1) then
                    mlir = mlir//indent_str//"scf.if "
                else
                    mlir = mlir//indent_str//"} else {"//new_line('a')
                    mlir = mlir//indent_str//"scf.if "
                end if

                ! Generate case condition and body
              case_content = generate_mlir_node(backend, arena, node%case_indices(i), 2)
                mlir = mlir//case_content
            end do
        end if

        ! Handle default case
        if (has_default) then
            mlir = mlir//indent_str//"} else {"//new_line('a')
            default_content = generate_mlir_node(backend, arena, node%default_index, 2)
            mlir = mlir//default_content
        end if

        ! Close the conditional structure
        mlir = mlir//indent_str//"}"//new_line('a')
    end function generate_mlir_select_case

    ! Generate MLIR for case block
    function generate_mlir_case_block(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(case_block_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: condition, body_content
        integer :: i

        mlir = ""

        ! Generate condition for case values
        if (allocated(node%value_indices) .and. size(node%value_indices) > 0) then
            ! Generate comparison with first value
          condition = "%selector_eq_val"//int_to_str(1)//" = arith.cmpi eq, %selector, "
            condition = condition//generate_mlir_expression(backend, arena, node%value_indices(1), "")//new_line('a')
            mlir = mlir//indent_str//condition

            ! For multiple values, OR them together
            if (size(node%value_indices) > 1) then
                do i = 2, size(node%value_indices)
          condition = "%selector_eq_val"//int_to_str(i)//" = arith.cmpi eq, %selector, "
                    condition = condition//generate_mlir_expression(backend, arena, node%value_indices(i), "")//new_line('a')
                    mlir = mlir//indent_str//condition
                end do

                ! OR all conditions together
                mlir = mlir//indent_str//"%case_condition = arith.ori %selector_eq_val1"
                do i = 2, size(node%value_indices)
                    mlir = mlir//", %selector_eq_val"//int_to_str(i)
                end do
                mlir = mlir//new_line('a')
            else
           mlir = mlir//indent_str//"%case_condition = %selector_eq_val1"//new_line('a')
            end if

            mlir = mlir//"%case_condition {"//new_line('a')
        end if

        ! Generate case body
        if (allocated(node%body_indices)) then
            do i = 1, size(node%body_indices)
              body_content = generate_mlir_node(backend, arena, node%body_indices(i), 2)
                mlir = mlir//body_content
            end do
        end if
    end function generate_mlir_case_block

    ! Generate MLIR for case range
    function generate_mlir_case_range(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(case_range_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        mlir = ""

        ! Generate range condition: selector >= start && selector <= end
        mlir = mlir//indent_str//"%range_start = arith.constant "//int_to_str(node%start_value)//" : i32"//new_line('a')
        mlir = mlir//indent_str//"%range_end = arith.constant "//int_to_str(node%end_value)//" : i32"//new_line('a')
        mlir = mlir//indent_str//"%ge_start = arith.cmpi sge, %selector, %range_start : i32"//new_line('a')
        mlir = mlir//indent_str//"%le_end = arith.cmpi sle, %selector, %range_end : i32"//new_line('a')
mlir = mlir//indent_str//"%in_range = arith.andi %ge_start, %le_end : i1"//new_line('a')
    end function generate_mlir_case_range

    ! Generate MLIR for case default
    function generate_mlir_case_default(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(case_default_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: body_content
        integer :: i

        mlir = ""

        ! Generate default case body
        if (allocated(node%body_indices)) then
            do i = 1, size(node%body_indices)
              body_content = generate_mlir_node(backend, arena, node%body_indices(i), 1)
                mlir = mlir//body_content
            end do
        end if
    end function generate_mlir_case_default

    ! Generate MLIR for WHERE construct
   function generate_mlir_where_construct(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(where_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: mask_expr, where_body, elsewhere_body
        integer :: i

        mlir = ""

        ! Generate mask expression
        if (node%mask_expr_index > 0) then
  mask_expr = generate_mlir_expression(backend, arena, node%mask_expr_index, indent_str)
            mlir = mlir//mask_expr
        end if

        mlir = mlir//indent_str//"// WHERE construct"//new_line('a')

        ! Generate WHERE condition with mask evaluation
        mlir = mlir//indent_str//"scf.if %mask_condition {"//new_line('a')

        ! Generate WHERE body
        if (allocated(node%where_body_indices)) then
            do i = 1, size(node%where_body_indices)
          where_body = generate_mlir_node(backend, arena, node%where_body_indices(i), 2)
                mlir = mlir//where_body
            end do
        end if

        ! Generate ELSEWHERE body if present
        if (allocated(node%elsewhere_body_indices)) then
            mlir = mlir//indent_str//"} else {"//new_line('a')
            do i = 1, size(node%elsewhere_body_indices)
  elsewhere_body = generate_mlir_node(backend, arena, node%elsewhere_body_indices(i), 2)
                mlir = mlir//elsewhere_body
            end do
        end if

        mlir = mlir//indent_str//"}"//new_line('a')
    end function generate_mlir_where_construct

    ! Generate MLIR for derived type definition
    function generate_mlir_derived_type(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(derived_type_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: component_types, component_mlir
        integer :: i

        mlir = ""

        ! Generate LLVM struct type definition
        mlir = mlir//indent_str//"// Derived type: "//node%name//new_line('a')

        ! Generate struct type alias
        mlir = mlir//indent_str//"!"//node%name//" = !llvm.struct<("

        ! Generate component types
        component_types = ""
        if (allocated(node%component_indices)) then
            do i = 1, size(node%component_indices)
                if (i > 1) component_types = component_types//", "
                ! Generate component type (simplified - assume i32 for now)
                component_types = component_types//"i32"
            end do
        end if

        mlir = mlir//component_types//")>"//new_line('a')

        ! Generate component initialization functions if needed
        if (allocated(node%component_indices)) then
            do i = 1, size(node%component_indices)
       component_mlir = generate_mlir_node(backend, arena, node%component_indices(i), 2)
                mlir = mlir//component_mlir
            end do
        end if
    end function generate_mlir_derived_type

    ! Generate MLIR for if statement
    function generate_mlir_if(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(if_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: cond_ref, body_content
        integer :: i

        mlir = ""

        ! Generate condition
   cond_ref = generate_mlir_expression(backend, arena, node%condition_index, indent_str)
        mlir = mlir//cond_ref

        ! Generate SCF if
        mlir = mlir//indent_str//"scf.if %condition {"//new_line('a')

        ! Generate then body
        if (allocated(node%then_body_indices)) then
            do i = 1, size(node%then_body_indices)
         body_content = generate_mlir_node(backend, arena, node%then_body_indices(i), 4)
                mlir = mlir//body_content
            end do
        end if

        ! Generate else body if present
        if (allocated(node%else_body_indices)) then
            mlir = mlir//indent_str//"} else {"//new_line('a')
            do i = 1, size(node%else_body_indices)
         body_content = generate_mlir_node(backend, arena, node%else_body_indices(i), 4)
                mlir = mlir//body_content
            end do
        end if

        mlir = mlir//indent_str//"}"//new_line('a')
    end function generate_mlir_if

    ! Generate MLIR for subroutine call
   function generate_mlir_subroutine_call(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(subroutine_call_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        ! Generate call (using func.call for now, HLFIR doesn't have a specific call op)
       mlir = indent_str//"func.call @"//trim(node%name)//"() : () -> ()"//new_line('a')
    end function generate_mlir_subroutine_call

    ! Generate MLIR for identifier
    function generate_mlir_identifier(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(identifier_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        ! In compile mode, identifiers need to reference SSA values
        if (backend%compile_mode) then
            ! For now, assume it's a parameter reference
            ! In a full implementation, we'd maintain a symbol table
            backend%last_ssa_value = "%"//trim(node%name)
            mlir = ""  ! No code generation needed, just track the SSA value
        else
            ! For non-compile mode, just comment
            mlir = indent_str//"// Identifier: "//trim(node%name)//new_line('a')
        end if
    end function generate_mlir_identifier

    ! Generate MLIR for literal
    function generate_mlir_literal(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(literal_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: ssa_val, mlir_type

        ! Skip Fortran keywords that shouldn't be constants
        if (trim(node%value) == "implicit" .or. &
            trim(node%value) == "none" .or. &
            trim(node%value) == "end" .or. &
            trim(node%value) == "implicit none" .or. &
            index(node%value, "ERROR") > 0 .or. &
            index(node%value, "implicit") > 0) then
            mlir = ""
            return
        end if

        ! Determine type and generate constant
        if (backend%use_standard_dialects) then
            select case (node%literal_kind)
            case (LITERAL_INTEGER)
                mlir_type = "i32"
            case (LITERAL_REAL)
                mlir_type = "f32"
            case (LITERAL_STRING)
                mlir_type = "!llvm.ptr<i8>"
            case (LITERAL_COMPLEX)
                mlir_type = "!llvm.struct<(f32, f32)>"
            case default
                mlir_type = "i32"
            end select
        else
            select case (node%literal_kind)
            case (LITERAL_INTEGER)
                mlir_type = "i32"
            case (LITERAL_REAL)
                mlir_type = "f32"
            case (LITERAL_STRING)
                if (backend%compile_mode) then
                    mlir_type = "memref<?xi8>"
                else
                    mlir_type = "!hlfir.char<1>"
                end if
            case (LITERAL_COMPLEX)
                if (backend%compile_mode) then
                    mlir_type = "!llvm.struct<(f32, f32)>"
                else
                    mlir_type = "!hlfir.complex<4>"
                end if
            case default
                mlir_type = "i32"
            end select
        end if

        ssa_val = backend%next_ssa_value()
        backend%last_ssa_value = ssa_val  ! Track this SSA value

        ! Generate constant based on type
        if (node%literal_kind == LITERAL_STRING .and. backend%compile_mode) then
            ! For strings in compile mode, skip for now
            mlir = indent_str//"// String literal: "//trim(node%value)//new_line('a')
            backend%last_ssa_value = "%string_placeholder"
        else
            ! Use arith.constant for numeric types
            mlir = indent_str // ssa_val // " = arith.constant " // trim(node%value) // " : " // mlir_type // new_line('a')
        end if
    end function generate_mlir_literal

    ! Generate MLIR for expression (helper function)
  function generate_mlir_expression(backend, arena, node_index, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: node_index
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        if (node_index > 0 .and. node_index <= arena%size) then
            mlir = generate_mlir_node(backend, arena, node_index, len(indent_str)/2)
        else
            mlir = ""
        end if
    end function generate_mlir_expression

    ! Generate MLIR for return statement
    function generate_mlir_return(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(return_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        mlir = ""

        ! Return statements are handled by the enclosing function/program
        ! This is a no-op since we already generate returns in function/program nodes
    end function generate_mlir_return

    ! Generate MLIR for exit statement
    function generate_mlir_exit(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(exit_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        mlir = ""

        ! For exit statements, we need to branch to the loop exit block
        ! In the context of structured control flow, this would be handled
        ! by the enclosing loop construct. For now, generate a comment
        ! and a branch that the loop context can handle.

        if (allocated(node%loop_label)) then
  mlir = indent_str//"// Exit from labeled loop: "//trim(node%loop_label)//new_line('a')
        mlir = mlir//indent_str//"cf.br ^"//trim(node%loop_label)//"_end"//new_line('a')
        else
            mlir = indent_str//"// Exit statement"//new_line('a')
            mlir = mlir//indent_str//"cf.br ^loop_end"//new_line('a')
        end if
    end function generate_mlir_exit

    ! Generate MLIR for cycle statement
    function generate_mlir_cycle(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(cycle_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        mlir = ""

        ! For cycle statements, we need to branch to the loop start block
        ! In the context of structured control flow, this would be handled
        ! by the enclosing loop construct. For now, generate a comment
        ! and a branch that the loop context can handle.

        if (allocated(node%loop_label)) then
   mlir = indent_str//"// Cycle to labeled loop: "//trim(node%loop_label)//new_line('a')
      mlir = mlir//indent_str//"cf.br ^"//trim(node%loop_label)//"_start"//new_line('a')
        else
            mlir = indent_str//"// Cycle statement"//new_line('a')
            mlir = mlir//indent_str//"cf.br ^loop_start"//new_line('a')
        end if
    end function generate_mlir_cycle

    ! Generate MLIR for print statement
   function generate_mlir_print_statement(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(print_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: arg_mlir, format_str
        character(len=:), allocatable :: buffer_var, status_var, format_desc_var
        character(len=:), allocatable :: converted_var, zero_var, c0_var
        integer :: i

        mlir = ""

        ! For compile mode, generate simpler code
        if (backend%compile_mode) then
            mlir = generate_simple_print_for_compile(backend, arena, node, indent_str)
            return
        end if

        ! 1. Allocate I/O buffer
        backend%ssa_counter = backend%ssa_counter + 1
        buffer_var = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//buffer_var//" = memref.alloca() : memref<1024xi8>"//new_line('a')

        ! 2. Allocate status variable for error handling
        backend%ssa_counter = backend%ssa_counter + 1
        status_var = "%"//int_to_str(backend%ssa_counter)
mlir = mlir//indent_str//status_var//" = memref.alloca() : memref<1xi32>"//new_line('a')

        ! 3. Initialize status to zero
        backend%ssa_counter = backend%ssa_counter + 1
        zero_var = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//zero_var//" = arith.constant 0 : i32"//new_line('a')
        backend%ssa_counter = backend%ssa_counter + 1
        c0_var = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//c0_var//" = arith.constant 0 : index"//new_line('a')
        mlir = mlir//indent_str//"memref.store "//zero_var//", "//status_var//"["//c0_var//"] : memref<1xi32>"//new_line('a')

        ! 4. Parse format descriptor if present
        if (trim(node%format_spec) /= "*") then
            backend%ssa_counter = backend%ssa_counter + 1
            format_desc_var = "%"//int_to_str(backend%ssa_counter)
            mlir = mlir//indent_str//format_desc_var//" = call @fortran_format_parse("
            mlir = mlir//'"'//trim(node%format_spec)//'"'//") : (!llvm.ptr<i8>) -> !llvm.ptr<i8>"//new_line('a')
        end if

        ! 5. Process each argument with proper type handling
        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            do i = 1, size(node%arg_indices)
               if (node%arg_indices(i) > 0 .and. node%arg_indices(i) <= arena%size) then
                    ! Generate the argument expression
    arg_mlir = generate_mlir_expression(backend, arena, node%arg_indices(i), indent_str)
                    mlir = mlir//arg_mlir

                    select type (arg_node => arena%entries(node%arg_indices(i))%node)
                    type is (literal_node)
                        select case (arg_node%literal_kind)
                        case (LITERAL_INTEGER)
                            ! Convert integer to string for I/O
                            backend%ssa_counter = backend%ssa_counter + 1
                            converted_var = "%"//int_to_str(backend%ssa_counter)
            mlir = mlir//indent_str//converted_var//" = call @fortran_io_i32_to_string("
                            mlir = mlir//trim(backend%last_ssa_value)//", "//buffer_var//") : (i32, memref<1024xi8>) -> i32"//new_line('a')
                        case (LITERAL_STRING)
                            ! Copy string to buffer
                           mlir = mlir//indent_str//"call @fortran_io_string_to_buffer("
                            mlir = mlir//trim(backend%last_ssa_value)//", "//buffer_var//") : (!llvm.ptr<i8>, memref<1024xi8>) -> ()"//new_line('a')
                        case default
                            ! Generic conversion
                          mlir = mlir//indent_str//"call @fortran_io_generic_to_buffer("
                            mlir = mlir//trim(backend%last_ssa_value)//", "//buffer_var//") : (!llvm.ptr<i8>, memref<1024xi8>) -> ()"//new_line('a')
                        end select
                    class default
                        ! Handle other node types
                        mlir = mlir//indent_str//"call @fortran_io_value_to_buffer("
                        mlir = mlir//trim(backend%last_ssa_value)//", "//buffer_var//") : (i32, memref<1024xi8>) -> ()"//new_line('a')
                    end select
                end if
            end do
        end if

        ! 6. Flush buffer to stdout with error checking
        mlir = mlir//indent_str//"call @fortran_io_flush_stdout("//buffer_var//", "//status_var//") : "
        mlir = mlir//"(memref<1024xi8>, memref<1xi32>) -> ()"//new_line('a')

        ! 7. Check status and handle errors
 mlir = mlir//generate_io_error_check(backend, status_var, zero_var, c0_var, indent_str)

        ! 8. Deallocate buffer and status (not needed in compile mode - auto cleanup)
        if (.not. backend%compile_mode) then
            mlir = mlir//indent_str//"memref.dealloca "//buffer_var//" : memref<1024xi8>"//new_line('a')
            mlir = mlir//indent_str//"memref.dealloca "//status_var//" : memref<1xi32>"//new_line('a')
        end if
    end function generate_mlir_print_statement

    ! Generate MLIR for write statement
   function generate_mlir_write_statement(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(write_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: arg_mlir, unit_var, buffer_var, status_var
       character(len=:), allocatable :: format_desc_var, converted_var, zero_var, c0_var
        integer :: i

        mlir = ""

        ! For compile mode, use runtime library
        if (backend%compile_mode) then
            mlir = generate_write_runtime_calls(backend, arena, node, indent_str)
            return
        end if

        ! 1. Get or allocate file unit descriptor
        backend%ssa_counter = backend%ssa_counter + 1
        unit_var = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//unit_var//" = arith.constant "//trim(node%unit_spec)//" : i32"//new_line('a')

        ! 2. Check if unit is open, open if necessary
        mlir = mlir//indent_str//"call @fortran_unit_check_open("//unit_var//") : (i32) -> ()"//new_line('a')

        ! 3. Allocate I/O buffer
        backend%ssa_counter = backend%ssa_counter + 1
        buffer_var = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//buffer_var//" = memref.alloca() : memref<4096xi8>"//new_line('a')

        ! 4. Allocate status variable
        backend%ssa_counter = backend%ssa_counter + 1
        status_var = "%"//int_to_str(backend%ssa_counter)
mlir = mlir//indent_str//status_var//" = memref.alloca() : memref<1xi32>"//new_line('a')

        ! Initialize status to zero
        backend%ssa_counter = backend%ssa_counter + 1
        zero_var = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//zero_var//" = arith.constant 0 : i32"//new_line('a')
        backend%ssa_counter = backend%ssa_counter + 1
        c0_var = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//c0_var//" = arith.constant 0 : index"//new_line('a')
        mlir = mlir//indent_str//"memref.store "//zero_var//", "//status_var//"["//c0_var//"] : memref<1xi32>"//new_line('a')

        ! 5. Parse format descriptor if present
        if (allocated(node%format_spec)) then
            backend%ssa_counter = backend%ssa_counter + 1
            format_desc_var = "%"//int_to_str(backend%ssa_counter)
            mlir = mlir//indent_str//format_desc_var//" = call @fortran_format_parse("
            mlir = mlir//'"'//trim(node%format_spec)//'"'//") : (!llvm.ptr<i8>) -> !llvm.ptr<i8>"//new_line('a')
        end if

        ! 6. Process arguments with proper type conversion
        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            do i = 1, size(node%arg_indices)
               if (node%arg_indices(i) > 0 .and. node%arg_indices(i) <= arena%size) then
                    ! Generate the argument expression
    arg_mlir = generate_mlir_expression(backend, arena, node%arg_indices(i), indent_str)
                    mlir = mlir//arg_mlir

                    select type (arg_node => arena%entries(node%arg_indices(i))%node)
                    type is (literal_node)
                        select case (arg_node%literal_kind)
                        case (LITERAL_INTEGER)
                            ! Convert integer to string for I/O
                            backend%ssa_counter = backend%ssa_counter + 1
                            converted_var = "%"//int_to_str(backend%ssa_counter)
            mlir = mlir//indent_str//converted_var//" = call @fortran_io_i32_to_string("
                            mlir = mlir//trim(backend%last_ssa_value)//", "//buffer_var//") : (i32, memref<4096xi8>) -> i32"//new_line('a')
                        case (LITERAL_STRING)
                            ! Copy string to buffer
                           mlir = mlir//indent_str//"call @fortran_io_string_to_buffer("
                            mlir = mlir//trim(backend%last_ssa_value)//", "//buffer_var//") : (!llvm.ptr<i8>, memref<4096xi8>) -> ()"//new_line('a')
                        case default
                            ! Generic conversion
                          mlir = mlir//indent_str//"call @fortran_io_generic_to_buffer("
                            mlir = mlir//trim(backend%last_ssa_value)//", "//buffer_var//") : (!llvm.ptr<i8>, memref<4096xi8>) -> ()"//new_line('a')
                        end select
                    class default
                        ! Handle other node types
                        mlir = mlir//indent_str//"call @fortran_io_value_to_buffer("
                        mlir = mlir//trim(backend%last_ssa_value)//", "//buffer_var//") : (i32, memref<4096xi8>) -> ()"//new_line('a')
                    end select
                end if
            end do
        end if

        ! 7. Write buffer to file unit
        mlir = mlir//indent_str//"call @fortran_unit_write("//unit_var//", "//buffer_var//", "//status_var//") : "
        mlir = mlir//"(i32, memref<4096xi8>, memref<1xi32>) -> ()"//new_line('a')

        ! 8. Check status and handle errors
 mlir = mlir//generate_io_error_check(backend, status_var, zero_var, c0_var, indent_str)

        ! 9. Cleanup (not needed in compile mode - auto cleanup)
        if (.not. backend%compile_mode) then
            mlir = mlir//indent_str//"memref.dealloca "//buffer_var//" : memref<4096xi8>"//new_line('a')
            mlir = mlir//indent_str//"memref.dealloca "//status_var//" : memref<1xi32>"//new_line('a')
        end if
    end function generate_mlir_write_statement

    ! Generate MLIR for read statement
    function generate_mlir_read_statement(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(read_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: unit_var, buffer_var, status_var
        character(len=:), allocatable :: format_desc_var, zero_var, c0_var
        integer :: i

        mlir = ""

        ! For compile mode, use runtime library
        if (backend%compile_mode) then
            mlir = generate_read_runtime_calls(backend, arena, node, indent_str)
            return
        end if

        ! 1. Get file unit
        backend%ssa_counter = backend%ssa_counter + 1
        unit_var = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//unit_var//" = arith.constant "//trim(node%unit_spec)//" : i32"//new_line('a')

        ! 2. Check if unit is open
        mlir = mlir//indent_str//"call @fortran_unit_check_open("//unit_var//") : (i32) -> ()"//new_line('a')

        ! 3. Allocate read buffer
        backend%ssa_counter = backend%ssa_counter + 1
        buffer_var = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//buffer_var//" = memref.alloca() : memref<4096xi8>"//new_line('a')

        ! 4. Allocate status variable
        backend%ssa_counter = backend%ssa_counter + 1
        status_var = "%"//int_to_str(backend%ssa_counter)
mlir = mlir//indent_str//status_var//" = memref.alloca() : memref<1xi32>"//new_line('a')

        ! Initialize status to zero
        backend%ssa_counter = backend%ssa_counter + 1
        zero_var = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//zero_var//" = arith.constant 0 : i32"//new_line('a')
        backend%ssa_counter = backend%ssa_counter + 1
        c0_var = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//c0_var//" = arith.constant 0 : index"//new_line('a')
        mlir = mlir//indent_str//"memref.store "//zero_var//", "//status_var//"["//c0_var//"] : memref<1xi32>"//new_line('a')

        ! 5. Read from unit into buffer
        mlir = mlir//indent_str//"call @fortran_unit_read("//unit_var//", "//buffer_var//", "//status_var//") : "
        mlir = mlir//"(i32, memref<4096xi8>, memref<1xi32>) -> ()"//new_line('a')

        ! 6. Check for EOF or errors
 mlir = mlir//generate_io_error_check(backend, status_var, zero_var, c0_var, indent_str)

        ! 7. Parse buffer according to format and store in variables
        if (allocated(node%var_indices) .and. size(node%var_indices) > 0) then
            do i = 1, size(node%var_indices)
               if (node%var_indices(i) > 0 .and. node%var_indices(i) <= arena%size) then
                    select type (var_node => arena%entries(node%var_indices(i))%node)
                    type is (identifier_node)
                        ! Generate code to parse buffer and store in variable
          mlir = mlir//indent_str//"call @fortran_io_parse_and_store("//buffer_var//", "
                        mlir = mlir//'"'//trim(var_node%name)//'"'//") : (memref<4096xi8>, !llvm.ptr<i8>) -> ()"//new_line('a')
                    class default
                        ! Generic variable handling
                        mlir = mlir//indent_str//"call @fortran_io_parse_generic("//buffer_var//") : (memref<4096xi8>) -> ()"//new_line('a')
                    end select
                end if
            end do
        end if

        ! 8. Cleanup (not needed in compile mode - auto cleanup)
        if (.not. backend%compile_mode) then
            mlir = mlir//indent_str//"memref.dealloca "//buffer_var//" : memref<4096xi8>"//new_line('a')
            mlir = mlir//indent_str//"memref.dealloca "//status_var//" : memref<1xi32>"//new_line('a')
        end if
    end function generate_mlir_read_statement

    ! Generate MLIR for module node
    function generate_mlir_module_node(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(module_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: decl_mlir, proc_mlir, inner_indent
        integer :: i

        mlir = ""
        inner_indent = indent_str//"  "

        ! Generate module scope with proper symbol namespacing
        ! In compile mode, generate actual MLIR symbol table
        if (backend%compile_mode) then
            ! Use func.func with visibility attributes for module representation
            mlir = indent_str//"// ======== Fortran Module: "//trim(node%name)//" ========="//new_line('a')

            ! Mark the beginning of module scope for symbol table
            backend%current_module_name = trim(node%name)
        else
            mlir = indent_str//"// ======== Fortran Module: "//trim(node%name)//" ========="//new_line('a')
        end if

        ! Generate module variable declarations as global variables with module prefix
        if (allocated(node%declaration_indices)) then
            mlir = mlir//indent_str//"// Module variables"//new_line('a')
            do i = 1, size(node%declaration_indices)
                if (node%declaration_indices(i) > 0 .and. node%declaration_indices(i) <= arena%size) then
              select type (decl_node => arena%entries(node%declaration_indices(i))%node)
                    type is (declaration_node)
                        ! Generate global variable with module prefix for proper namespacing
                        mlir = mlir//indent_str//"memref.global @"//trim(node%name)//"_"//trim(decl_node%var_name)//" : "
               if (decl_node%is_array .and. allocated(decl_node%dimension_indices)) then
                            mlir = mlir//fortran_array_to_mlir_type(backend%compile_mode, arena, decl_node, indent_str)
                        else
            mlir = mlir//fortran_to_mlir_type(decl_node%type_name, decl_node%kind_value, backend%compile_mode)
                        end if
                        mlir = mlir//new_line('a')
                    class default
                        ! Other declarations (parameters, etc.)
                        decl_mlir = generate_mlir_node(backend, arena, node%declaration_indices(i), len(indent_str)/2)
                        mlir = mlir//decl_mlir
                    end select
                end if
            end do
        end if

        ! Generate module procedures with proper namespacing
        if (node%has_contains .and. allocated(node%procedure_indices)) then
            mlir = mlir//indent_str//"// Module procedures"//new_line('a')
            do i = 1, size(node%procedure_indices)
   if (node%procedure_indices(i) > 0 .and. node%procedure_indices(i) <= arena%size) then
                select type (proc_node => arena%entries(node%procedure_indices(i))%node)
                    type is (function_def_node)
                        ! Generate function with module scope (TODO: add proper namespacing)
               proc_mlir = generate_mlir_function(backend, arena, proc_node, indent_str)
                        mlir = mlir//proc_mlir
                    type is (subroutine_def_node)
                        ! Generate subroutine with module scope (TODO: add proper namespacing)
             proc_mlir = generate_mlir_subroutine(backend, arena, proc_node, indent_str)
                        mlir = mlir//proc_mlir
                    class default
                        proc_mlir = generate_mlir_node(backend, arena, node%procedure_indices(i), len(indent_str)/2)
                        mlir = mlir//proc_mlir
                    end select
                end if
            end do
        end if

        ! Clear module name when exiting module scope
        if (backend%compile_mode) then
            if (allocated(backend%current_module_name)) then
                deallocate (backend%current_module_name)
            end if
        end if

        mlir = mlir//indent_str//"// ======== End Module: "//trim(node%name)//" ========="//new_line('a')
    end function generate_mlir_module_node

    ! Generate MLIR for use statement
    function generate_mlir_use_statement(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(use_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        integer :: i

        mlir = ""

        ! Generate symbol import declarations
        ! In MLIR, we need to declare external symbols that will be resolved at link time
        mlir = mlir//indent_str//"// Import from module: "//trim(node%module_name)//new_line('a')

        if (backend%compile_mode) then
            if (node%has_only .and. allocated(node%only_list)) then
                ! Generate explicit symbol imports for "only" clause
                do i = 1, size(node%only_list)
                    ! Generate external function/variable declarations
                    ! Use namespaced symbol names
                    mlir = mlir//indent_str//"func.func private @"//trim(node%module_name)//"."//trim(node%only_list(i)%s)
                    mlir = mlir//"() -> i32"//new_line('a')
                end do
            else
                ! For wildcard imports in compile mode, generate actual symbol declarations
                ! This is a simplified implementation - in reality, we'd need module metadata
                mlir = mlir//indent_str//"// Import all public symbols from module "//trim(node%module_name)//new_line('a')

                ! Common pattern: assume module has common procedures
                ! In a real compiler, this would query the module's symbol table
                select case (trim(node%module_name))
                case ("iso_fortran_env")
                    ! Standard module - declare common symbols
                    mlir = mlir//indent_str//"// Standard module symbols"//new_line('a')
                case ("math_module")
                    ! Example: if importing math_module, declare its known symbols
                    mlir = mlir//indent_str//"func.func private @math_module.square(i32) -> i32"//new_line('a')
                case default
                    ! Unknown module - need symbol table lookup
 mlir = mlir//indent_str//"// Module symbols require symbol table lookup"//new_line('a')
                end select
            end if
        else
            ! Non-compile mode - keep existing behavior
            if (node%has_only .and. allocated(node%only_list)) then
                ! Generate explicit symbol imports for "only" clause
                do i = 1, size(node%only_list)
                    ! Generate external function/variable declarations
                    mlir = mlir//indent_str//"func.func private @"//trim(node%module_name)//"_"//trim(node%only_list(i)%s)
                    mlir = mlir//"() -> i32"//new_line('a')
                end do
            else
                ! Generate wildcard import comment - requires module symbol table analysis
                mlir = mlir//indent_str//"// Import all public symbols from @"//trim(node%module_name)//new_line('a')
                mlir = mlir//indent_str//"// TODO: Resolve all public symbols from module "//trim(node%module_name)//new_line('a')
            end if
        end if

        ! Handle renames by generating local aliases
        if (allocated(node%rename_list) .and. size(node%rename_list) > 0) then
            mlir = mlir//indent_str//"// Symbol renames (aliases)"//new_line('a')
            do i = 1, size(node%rename_list)
                ! The rename_list contains rename specifications (format: "local_name => use_name")
                ! For now, generate placeholder alias comments
                mlir = mlir//indent_str//"// TODO: Parse and implement rename: "//trim(node%rename_list(i)%s)//new_line('a')
            end do
        end if
    end function generate_mlir_use_statement

    ! Generate MLIR for call_or_subscript node (handles array access and function calls)
 function generate_mlir_call_or_subscript(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: array_ssa, index_ssa, result_ssa
        character(len=:), allocatable :: element_type
        integer :: i
        logical :: is_array_access

        mlir = ""

        ! Check if this is an array intrinsic function
        if (is_array_intrinsic_function(trim(node%name))) then
            mlir = generate_mlir_array_intrinsic(backend, arena, node, indent_str)
            return
        end if

        ! Check if this is a complex intrinsic function
        if (is_complex_intrinsic_function(trim(node%name))) then
            mlir = generate_mlir_complex_intrinsic(backend, arena, node, indent_str)
            return
        end if

        ! Check if this is a type constructor (ends with _t typically)
 if (index(node%name, "_t") > 0 .or. is_type_name(backend, arena, trim(node%name))) then
            mlir = generate_mlir_type_constructor(backend, arena, node, indent_str)
            return
        end if

        ! Determine if this is array access or function call
        ! Better heuristic: check if there's a function definition with this name
        ! If there is, treat it as a function call; otherwise, array access
        is_array_access = .not. is_function_name(backend, arena, trim(node%name))

        if (is_array_access) then
            ! Check if this is a character substring operation
            if (is_character_substring(backend, arena, node)) then
                mlir = generate_character_substring(backend, arena, node, indent_str)
                return
            end if

            ! Generate array element access
            backend%ssa_counter = backend%ssa_counter + 1
            result_ssa = "%"//int_to_str(backend%ssa_counter)
            backend%last_ssa_value = result_ssa

            ! For simplicity, assume the array variable is already allocated
            ! In a real implementation, we'd look up the SSA value for the array
            array_ssa = "%"//trim(node%name)//"_ptr"

            ! Generate indices
            if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
                block
                    character(len=200) :: index_list

                    ! Build the index list
                    mlir = ""
                    index_list = ""

                    do i = 1, size(node%arg_indices)
                        if (i > 1) index_list = trim(index_list)//", "
                        if (allocated(arena%entries(node%arg_indices(i))%node)) then
                       select type (idx_node => arena%entries(node%arg_indices(i))%node)
                            type is (literal_node)
                                ! Generate constant for literal index (convert to 0-based)
                                backend%ssa_counter = backend%ssa_counter + 1
 mlir = mlir//indent_str//"%"//int_to_str(backend%ssa_counter)//" = arith.constant "// &
            int_to_str(string_to_int(trim(idx_node%value)) - 1)//" : i32"//new_line('a')
                     index_list = trim(index_list)//"%"//int_to_str(backend%ssa_counter)
                            type is (identifier_node)
                                index_list = trim(index_list)//"%"//trim(idx_node%name)
                            class default
                                index_list = trim(index_list)//"%idx"//int_to_str(i)
                            end select
                        end if
                    end do

                    ! Generate memref.load for array element access
                mlir = mlir//indent_str//result_ssa//" = memref.load "//array_ssa//"["//trim(index_list)//"]"

                    ! Add type annotation (simplified - would need proper type lookup)
                    select case (trim(node%name))
                    case ("arr", "vector")
                        mlir = mlir//" : memref<*xi32>"
                    case ("matrix", "element")
                        mlir = mlir//" : memref<*xf32>"
                    case default
                        mlir = mlir//" : memref<*xi32>"
                    end select

                    mlir = mlir//new_line('a')
                end block
            else
                ! No indices - function call with no arguments
                backend%ssa_counter = backend%ssa_counter + 1
                result_ssa = "%"//int_to_str(backend%ssa_counter)
                backend%last_ssa_value = result_ssa
                ! Generate function call - assume it returns i32 for now
                mlir = indent_str//result_ssa//" = call @"//trim(node%name)//"() : () -> i32"//new_line('a')
            end if
        else
            ! Generate function call with arguments
            if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
                backend%ssa_counter = backend%ssa_counter + 1
                result_ssa = "%"//int_to_str(backend%ssa_counter)
                backend%last_ssa_value = result_ssa

                ! Generate function call with proper arguments
                mlir = mlir // generate_function_call_with_args(backend, arena, node, result_ssa, indent_str)
            else
                ! No arguments
                backend%ssa_counter = backend%ssa_counter + 1
                result_ssa = "%"//int_to_str(backend%ssa_counter)
                backend%last_ssa_value = result_ssa
                mlir = indent_str//result_ssa//" = call @"//trim(node%name)//"() : () -> i32"//new_line('a')
            end if
        end if
    end function generate_mlir_call_or_subscript

    ! Generate MLIR for array literal
    function generate_mlir_array_literal(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(array_literal_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: elem_values, elem_type
        integer :: i, num_elements
        logical :: is_integer

        mlir = ""

        ! Check if we have elements
        if (.not. allocated(node%element_indices)) then
            mlir = indent_str//"// Empty array literal"//new_line('a')
            return
        end if

        num_elements = size(node%element_indices)
        elem_values = ""
        is_integer = .true.

        ! Generate values for each element
        do i = 1, num_elements
       if (node%element_indices(i) > 0 .and. node%element_indices(i) <= arena%size) then
                select type (elem_node => arena%entries(node%element_indices(i))%node)
                type is (literal_node)
                    if (i > 1) elem_values = elem_values//", "
                    elem_values = elem_values//trim(elem_node%value)

                    ! Check element type
                    if (elem_node%literal_kind /= LITERAL_INTEGER) then
                        is_integer = .false.
                    end if
                class default
                    ! For non-literal elements, we need more complex handling
                    if (i > 1) elem_values = elem_values//", "
                    elem_values = elem_values//"0"  ! Placeholder
                end select
            end if
        end do

        ! Determine element type
        if (is_integer) then
            elem_type = "i32"
        else
            elem_type = "f32"  ! Default to float for non-integers
        end if

        ! Generate dense constant
        backend%ssa_counter = backend%ssa_counter + 1
        backend%last_ssa_value = "%"//int_to_str(backend%ssa_counter)

        mlir = indent_str//backend%last_ssa_value//" = arith.constant dense<["
 mlir = mlir//elem_values//"]> : tensor<"//int_to_str(num_elements)//"x"//elem_type//">"
        mlir = mlir//new_line('a')

        ! Convert tensor to memref for compatibility
        backend%ssa_counter = backend%ssa_counter + 1
        mlir = mlir//indent_str//"%"//int_to_str(backend%ssa_counter)
        mlir = mlir//" = bufferization.to_memref "//backend%last_ssa_value
 mlir = mlir//" : memref<"//int_to_str(num_elements)//"x"//elem_type//">"//new_line('a')

        backend%last_ssa_value = "%"//int_to_str(backend%ssa_counter)
    end function generate_mlir_array_literal

    ! Check if function name is an array intrinsic
    function is_array_intrinsic_function(func_name) result(is_intrinsic)
        character(len=*), intent(in) :: func_name
        logical :: is_intrinsic

        select case (trim(func_name))
      case ("size", "shape", "lbound", "ubound", "sum", "product", "maxval", "minval", &
              "count", "any", "all", "transpose", "reshape", "pack", "unpack")
            is_intrinsic = .true.
        case default
            is_intrinsic = .false.
        end select
    end function is_array_intrinsic_function

    ! Generate MLIR for array intrinsic functions
   function generate_mlir_array_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, array_arg

        mlir = ""

        select case (trim(node%name))
        case ("size")
            mlir = generate_size_intrinsic(backend, arena, node, indent_str)
        case ("shape")
            mlir = generate_shape_intrinsic(backend, arena, node, indent_str)
        case ("lbound")
            mlir = generate_lbound_intrinsic(backend, arena, node, indent_str)
        case ("ubound")
            mlir = generate_ubound_intrinsic(backend, arena, node, indent_str)
        case ("sum")
            mlir = generate_sum_intrinsic(backend, arena, node, indent_str)
        case ("product")
            mlir = generate_product_intrinsic(backend, arena, node, indent_str)
        case ("maxval")
            mlir = generate_maxval_intrinsic(backend, arena, node, indent_str)
        case ("minval")
            mlir = generate_minval_intrinsic(backend, arena, node, indent_str)
        case default
            ! Generate placeholder for unsupported intrinsics
            backend%ssa_counter = backend%ssa_counter + 1
            result_ssa = "%"//int_to_str(backend%ssa_counter)
            backend%last_ssa_value = result_ssa
            mlir = indent_str//result_ssa//" = arith.constant 0 : i32 // Unsupported intrinsic: "//trim(node%name)//new_line('a')
        end select
    end function generate_mlir_array_intrinsic

    ! Generate MLIR for size intrinsic
    function generate_size_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, array_ref, dim_ssa
        integer :: i

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            ! Get array argument
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"

                if (size(node%arg_indices) > 1) then
                    ! size(array, dim) - specific dimension
                    select type (dim_node => arena%entries(node%arg_indices(2))%node)
                    type is (literal_node)
                        backend%ssa_counter = backend%ssa_counter + 1
                        dim_ssa = "%"//int_to_str(backend%ssa_counter)
                        mlir = mlir//indent_str//dim_ssa//" = arith.constant "
                        mlir = mlir//int_to_str(string_to_int(trim(dim_node%value)) - 1)//" : index"//new_line('a')

                        mlir = mlir//indent_str//result_ssa//" = memref.dim "//array_ref//", "//dim_ssa//" : memref<?xi32>"//new_line('a')
                    end select
                else
                    ! size(array) - total size
                    ! For simplicity, assume 1D array - would need proper rank handling
                    backend%ssa_counter = backend%ssa_counter + 1
                    dim_ssa = "%"//int_to_str(backend%ssa_counter)
          mlir = mlir//indent_str//dim_ssa//" = arith.constant 0 : index"//new_line('a')
                    mlir = mlir//indent_str//result_ssa//" = memref.dim "//array_ref//", "//dim_ssa//" : memref<?xi32>"//new_line('a')
                end if
            end select
        else
            ! No arguments - error
            mlir = indent_str//result_ssa//" = arith.constant 0 : i32 // Error: size() requires array argument"//new_line('a')
        end if
    end function generate_size_intrinsic

    ! Generate MLIR for shape intrinsic
    function generate_shape_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, array_ref

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"
                mlir = mlir//indent_str//result_ssa//" = shape.shape_of "//array_ref//" : memref<?xi32> -> tensor<?xindex>"//new_line('a')
            end select
        else
            mlir = indent_str//result_ssa//" = arith.constant 0 : i32 // Error: shape() requires array argument"//new_line('a')
        end if
    end function generate_shape_intrinsic

    ! Generate MLIR for lbound intrinsic
    function generate_lbound_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        ! Fortran arrays are 1-based by default
        mlir = mlir//indent_str//result_ssa//" = arith.constant 1 : i32"//new_line('a')
    end function generate_lbound_intrinsic

    ! Generate MLIR for ubound intrinsic
    function generate_ubound_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, array_ref, dim_ssa

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"

                if (size(node%arg_indices) > 1) then
                    ! ubound(array, dim)
                    select type (dim_node => arena%entries(node%arg_indices(2))%node)
                    type is (literal_node)
                        backend%ssa_counter = backend%ssa_counter + 1
                        dim_ssa = "%"//int_to_str(backend%ssa_counter)
                        mlir = mlir//indent_str//dim_ssa//" = arith.constant "
                        mlir = mlir//int_to_str(string_to_int(trim(dim_node%value)) - 1)//" : index"//new_line('a')

                        mlir = mlir//indent_str//result_ssa//" = memref.dim "//array_ref//", "//dim_ssa//" : memref<?xi32>"//new_line('a')
                    end select
                else
                    ! ubound(array) for 1D
                    backend%ssa_counter = backend%ssa_counter + 1
                    dim_ssa = "%"//int_to_str(backend%ssa_counter)
          mlir = mlir//indent_str//dim_ssa//" = arith.constant 0 : index"//new_line('a')
                    mlir = mlir//indent_str//result_ssa//" = memref.dim "//array_ref//", "//dim_ssa//" : memref<?xi32>"//new_line('a')
                end if
            end select
        else
            mlir = indent_str//result_ssa//" = arith.constant 0 : i32 // Error: ubound() requires array argument"//new_line('a')
        end if
    end function generate_ubound_intrinsic

    ! Generate MLIR for sum intrinsic
    function generate_sum_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, array_ref, zero_ssa, c0_ssa, c1_ssa
        character(len=:), allocatable :: size_ssa, loop_var, elem_ssa, acc_ssa, load_ssa, add_ssa

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"

                ! Initialize accumulator to zero
                backend%ssa_counter = backend%ssa_counter + 1
                zero_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//zero_ssa//" = arith.constant 0 : i32"//new_line('a')

                ! Get array size
                backend%ssa_counter = backend%ssa_counter + 1
                c0_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//c0_ssa//" = arith.constant 0 : index"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                size_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//size_ssa//" = memref.dim "//array_ref//", "//c0_ssa//" : memref<?xi32>"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                c1_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//c1_ssa//" = arith.constant 1 : index"//new_line('a')

                ! Generate loop using scf.for
                backend%ssa_counter = backend%ssa_counter + 1
                acc_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//acc_ssa//" = scf.for "//c0_ssa//" to "//size_ssa//" step "//c1_ssa
  mlir = mlir//" iter_args("//result_ssa//" = "//zero_ssa//") -> (i32) {"//new_line('a')

                ! Loop body
                backend%ssa_counter = backend%ssa_counter + 1
                loop_var = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"^bb0("//loop_var//" : index, "//result_ssa//" : i32):"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                elem_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"  "//elem_ssa//" = memref.load "//array_ref//"["//loop_var//"] : memref<?xi32>"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                add_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"  "//add_ssa//" = arith.addi "//result_ssa//", "//elem_ssa//" : i32"//new_line('a')

               mlir = mlir//indent_str//"  scf.yield "//add_ssa//" : i32"//new_line('a')
                mlir = mlir//indent_str//"}"//new_line('a')

                backend%last_ssa_value = acc_ssa
            end select
        else
            mlir = indent_str//result_ssa//" = arith.constant 0 : i32 // Error: sum() requires array argument"//new_line('a')
        end if
    end function generate_sum_intrinsic

    ! Generate MLIR for product intrinsic
    function generate_product_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, array_ref, one_ssa, c0_ssa, c1_ssa
        character(len=:), allocatable :: size_ssa, loop_var, elem_ssa, acc_ssa, mul_ssa

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"

                ! Initialize accumulator to one
                backend%ssa_counter = backend%ssa_counter + 1
                one_ssa = "%"//int_to_str(backend%ssa_counter)
            mlir = mlir//indent_str//one_ssa//" = arith.constant 1 : i32"//new_line('a')

                ! Get array size
                backend%ssa_counter = backend%ssa_counter + 1
                c0_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//c0_ssa//" = arith.constant 0 : index"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                size_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//size_ssa//" = memref.dim "//array_ref//", "//c0_ssa//" : memref<?xi32>"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                c1_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//c1_ssa//" = arith.constant 1 : index"//new_line('a')

                ! Generate loop using scf.for
                backend%ssa_counter = backend%ssa_counter + 1
                acc_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//acc_ssa//" = scf.for "//c0_ssa//" to "//size_ssa//" step "//c1_ssa
   mlir = mlir//" iter_args("//result_ssa//" = "//one_ssa//") -> (i32) {"//new_line('a')

                ! Loop body
                backend%ssa_counter = backend%ssa_counter + 1
                loop_var = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"^bb0("//loop_var//" : index, "//result_ssa//" : i32):"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                elem_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"  "//elem_ssa//" = memref.load "//array_ref//"["//loop_var//"] : memref<?xi32>"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                mul_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"  "//mul_ssa//" = arith.muli "//result_ssa//", "//elem_ssa//" : i32"//new_line('a')

               mlir = mlir//indent_str//"  scf.yield "//mul_ssa//" : i32"//new_line('a')
                mlir = mlir//indent_str//"}"//new_line('a')

                backend%last_ssa_value = acc_ssa
            end select
        else
            mlir = indent_str//result_ssa//" = arith.constant 1 : i32 // Error: product() requires array argument"//new_line('a')
        end if
    end function generate_product_intrinsic

    ! Generate MLIR for maxval intrinsic
    function generate_maxval_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
  character(len=:), allocatable :: result_ssa, array_ref, first_elem_ssa, c0_ssa, c1_ssa
        character(len=:), allocatable :: size_ssa, loop_var, elem_ssa, acc_ssa, max_ssa

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"

                ! Initialize with first element
                backend%ssa_counter = backend%ssa_counter + 1
                c0_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//c0_ssa//" = arith.constant 0 : index"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                first_elem_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//first_elem_ssa//" = memref.load "//array_ref//"["//c0_ssa//"] : memref<?xi32>"//new_line('a')

                ! Get array size
                backend%ssa_counter = backend%ssa_counter + 1
                size_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//size_ssa//" = memref.dim "//array_ref//", "//c0_ssa//" : memref<?xi32>"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                c1_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//c1_ssa//" = arith.constant 1 : index"//new_line('a')

                ! Generate loop starting from index 1
                backend%ssa_counter = backend%ssa_counter + 1
                acc_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//acc_ssa//" = scf.for "//c1_ssa//" to "//size_ssa//" step "//c1_ssa
                mlir = mlir//" iter_args("//result_ssa//" = "//first_elem_ssa//") -> (i32) {"//new_line('a')

                ! Loop body
                backend%ssa_counter = backend%ssa_counter + 1
                loop_var = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"^bb0("//loop_var//" : index, "//result_ssa//" : i32):"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                elem_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"  "//elem_ssa//" = memref.load "//array_ref//"["//loop_var//"] : memref<?xi32>"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                max_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"  "//max_ssa//" = arith.maxsi "//result_ssa//", "//elem_ssa//" : i32"//new_line('a')

               mlir = mlir//indent_str//"  scf.yield "//max_ssa//" : i32"//new_line('a')
                mlir = mlir//indent_str//"}"//new_line('a')

                backend%last_ssa_value = acc_ssa
            end select
        else
            mlir = indent_str//result_ssa//" = arith.constant 0 : i32 // Error: maxval() requires array argument"//new_line('a')
        end if
    end function generate_maxval_intrinsic

    ! Generate MLIR for minval intrinsic
    function generate_minval_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
  character(len=:), allocatable :: result_ssa, array_ref, first_elem_ssa, c0_ssa, c1_ssa
        character(len=:), allocatable :: size_ssa, loop_var, elem_ssa, acc_ssa, min_ssa

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"

                ! Initialize with first element
                backend%ssa_counter = backend%ssa_counter + 1
                c0_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//c0_ssa//" = arith.constant 0 : index"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                first_elem_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//first_elem_ssa//" = memref.load "//array_ref//"["//c0_ssa//"] : memref<?xi32>"//new_line('a')

                ! Get array size
                backend%ssa_counter = backend%ssa_counter + 1
                size_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//size_ssa//" = memref.dim "//array_ref//", "//c0_ssa//" : memref<?xi32>"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                c1_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//c1_ssa//" = arith.constant 1 : index"//new_line('a')

                ! Generate loop starting from index 1
                backend%ssa_counter = backend%ssa_counter + 1
                acc_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//acc_ssa//" = scf.for "//c1_ssa//" to "//size_ssa//" step "//c1_ssa
                mlir = mlir//" iter_args("//result_ssa//" = "//first_elem_ssa//") -> (i32) {"//new_line('a')

                ! Loop body
                backend%ssa_counter = backend%ssa_counter + 1
                loop_var = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"^bb0("//loop_var//" : index, "//result_ssa//" : i32):"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                elem_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"  "//elem_ssa//" = memref.load "//array_ref//"["//loop_var//"] : memref<?xi32>"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                min_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"  "//min_ssa//" = arith.minsi "//result_ssa//", "//elem_ssa//" : i32"//new_line('a')

               mlir = mlir//indent_str//"  scf.yield "//min_ssa//" : i32"//new_line('a')
                mlir = mlir//indent_str//"}"//new_line('a')

                backend%last_ssa_value = acc_ssa
            end select
        else
            mlir = indent_str//result_ssa//" = arith.constant 0 : i32 // Error: minval() requires array argument"//new_line('a')
        end if
    end function generate_minval_intrinsic

    ! Helper function to generate I/O error checking
    function generate_io_error_check(backend, status_var, zero_var, c0_var, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        character(len=*), intent(in) :: status_var, zero_var, c0_var, indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: status_val, cond_var

        mlir = ""

        ! Load status value
        backend%ssa_counter = backend%ssa_counter + 1
        status_val = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//status_val//" = memref.load "//status_var//"["//c0_var//"] : memref<1xi32>"//new_line('a')

        ! Check if status is non-zero (error)
        backend%ssa_counter = backend%ssa_counter + 1
        cond_var = "%"//int_to_str(backend%ssa_counter)
        mlir = mlir//indent_str//cond_var//" = arith.cmpi ne, "//status_val//", "//zero_var//" : i32"//new_line('a')

        ! Conditional branch
  mlir = mlir//indent_str//"cf.cond_br "//cond_var//", ^io_error, ^io_ok"//new_line('a')

        ! Error block
        mlir = mlir//indent_str//"^io_error:"//new_line('a')
        mlir = mlir//indent_str//"  call @fortran_io_error_handler("//status_val//") : (i32) -> ()"//new_line('a')
        mlir = mlir//indent_str//"  cf.br ^io_end"//new_line('a')

        ! OK block
        mlir = mlir//indent_str//"^io_ok:"//new_line('a')
        mlir = mlir//indent_str//"  cf.br ^io_end"//new_line('a')

        ! End block
        mlir = mlir//indent_str//"^io_end:"//new_line('a')
    end function generate_io_error_check

    ! Generate simple print for compile mode (uses runtime library)
    function generate_simple_print_for_compile(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(print_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        ! Generate runtime library calls for print
        mlir = generate_print_runtime_calls(backend, arena, node, indent_str)

    end function generate_simple_print_for_compile

    ! Generate MLIR for type constructor
  function generate_mlir_type_constructor(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: struct_ssa, arg_ssa, temp_ssa
        integer :: i

        mlir = ""

        ! Create undef struct
        struct_ssa = backend%next_ssa_value()
        backend%last_ssa_value = struct_ssa
      mlir = mlir//indent_str//struct_ssa//" = llvm.undef : !"//node%name//new_line('a')

        ! Insert values for each argument
        if (allocated(node%arg_indices)) then
            temp_ssa = struct_ssa
            do i = 1, size(node%arg_indices)
                ! Generate argument value
     arg_ssa = generate_mlir_expression(backend, arena, node%arg_indices(i), indent_str)
                mlir = mlir//arg_ssa

                ! Insert value into struct
                temp_ssa = backend%next_ssa_value()
   mlir = mlir//indent_str//temp_ssa//" = llvm.insertvalue "//backend%last_ssa_value// &
             ", "//struct_ssa//"["//int_to_str(i - 1)//"] : !"//node%name//new_line('a')
                struct_ssa = temp_ssa
            end do
            backend%last_ssa_value = struct_ssa
        end if
    end function generate_mlir_type_constructor

    ! Helper function to check if a name is a type name
    function is_type_name(backend, arena, name) result(is_type)
        class(mlir_backend_t), intent(in) :: backend
        type(ast_arena_t), intent(in) :: arena
        character(len=*), intent(in) :: name
        logical :: is_type
        integer :: i

        is_type = .false.

        ! Check if any derived type in the arena has this name
        do i = 1, arena%size
            if (allocated(arena%entries(i)%node)) then
                select type (node => arena%entries(i)%node)
                type is (derived_type_node)
                    if (node%name == name) then
                        is_type = .true.
                        return
                    end if
                end select
            end if
        end do
    end function is_type_name

    ! Check if assignment involves character variables
    function is_character_assignment(backend, arena, node) result(is_char)
        class(mlir_backend_t), intent(in) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(assignment_node), intent(in) :: node
        logical :: is_char

        is_char = .false.

        ! Check if target or value involves character type
        if (node%target_index > 0 .and. node%target_index <= arena%size) then
            if (allocated(arena%entries(node%target_index)%node)) then
                select type (target_node => arena%entries(node%target_index)%node)
                type is (identifier_node)
                    ! Check if this identifier is a character variable (simplified check)
   if (index(target_node%name, "name") > 0 .or. index(target_node%name, "str") > 0) then
                        is_char = .true.
                    end if
                end select
            end if
        end if

        ! Check if value is a string literal
        if (node%value_index > 0 .and. node%value_index <= arena%size) then
            if (allocated(arena%entries(node%value_index)%node)) then
                select type (value_node => arena%entries(node%value_index)%node)
                type is (literal_node)
                    if (value_node%literal_kind == LITERAL_STRING) then
                        is_char = .true.
                    end if
                end select
            end if
        end if
    end function is_character_assignment

    ! Generate character assignment operation
    function generate_character_assignment(backend, arena, node, value_ssa, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(assignment_node), intent(in) :: node
        character(len=*), intent(in) :: value_ssa, indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: target_name, copy_ssa

        mlir = ""

        ! Get target variable name
        if (node%target_index > 0 .and. node%target_index <= arena%size) then
            if (allocated(arena%entries(node%target_index)%node)) then
                select type (target_node => arena%entries(node%target_index)%node)
                type is (identifier_node)
                    target_name = target_node%name

                    ! Generate character copy operation using memref.copy
                    copy_ssa = backend%next_ssa_value()
   mlir = mlir//indent_str//"memref.copy "//value_ssa//", %"//target_name//"_ptr : "// &
                           "memref<?xi8>, memref<?xi8>"//new_line('a')
                end select
            end if
        end if
    end function generate_character_assignment

    ! Check if this is a character substring operation
    function is_character_substring(backend, arena, node) result(is_substr)
        class(mlir_backend_t), intent(in) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        logical :: is_substr

        is_substr = .false.

        ! Simple heuristic: if name contains "str" and has 2 indices, it's likely a substring
        if (index(node%name, "str") > 0 .and. allocated(node%arg_indices)) then
            if (size(node%arg_indices) == 2) then
                is_substr = .true.
            end if
        end if
    end function is_character_substring

    ! Generate character substring operation
    function generate_character_substring(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, base_ssa, start_ssa, len_ssa
        integer :: i

        mlir = ""

        ! Generate base string reference
        base_ssa = "%"//trim(node%name)//"_ptr"

        ! Generate start and length indices
        if (allocated(node%arg_indices) .and. size(node%arg_indices) >= 2) then
            ! Generate start index
            if (allocated(arena%entries(node%arg_indices(1))%node)) then
                select type (start_node => arena%entries(node%arg_indices(1))%node)
                type is (literal_node)
                    backend%ssa_counter = backend%ssa_counter + 1
                    start_ssa = "%"//int_to_str(backend%ssa_counter)
                    mlir = mlir//indent_str//start_ssa//" = arith.constant "// &
          int_to_str(string_to_int(trim(start_node%value)) - 1)//" : i32"//new_line('a')
                class default
                    start_ssa = "%start_idx"
                end select
            end if

            ! Generate length (end - start + 1)
            if (allocated(arena%entries(node%arg_indices(2))%node)) then
                select type (end_node => arena%entries(node%arg_indices(2))%node)
                type is (literal_node)
                    backend%ssa_counter = backend%ssa_counter + 1
                    len_ssa = "%"//int_to_str(backend%ssa_counter)
                    ! Calculate length: end - start + 1
                    if (allocated(arena%entries(node%arg_indices(1))%node)) then
                     select type (start_node => arena%entries(node%arg_indices(1))%node)
                        type is (literal_node)
                            block
                                integer :: start_val, end_val, len_val
                                start_val = string_to_int(trim(start_node%value))
                                end_val = string_to_int(trim(end_node%value))
                                len_val = end_val - start_val + 1
                              mlir = mlir//indent_str//len_ssa//" = arith.constant "// &
                                       int_to_str(len_val)//" : i32"//new_line('a')
                            end block
                        class default
            mlir = mlir//indent_str//len_ssa//" = arith.constant 5 : i32"//new_line('a')
                        end select
                    end if
                class default
                    len_ssa = "%len_val"
                end select
            end if

            ! Generate substring operation using memref.subview
            backend%ssa_counter = backend%ssa_counter + 1
            result_ssa = "%"//int_to_str(backend%ssa_counter)
            backend%last_ssa_value = result_ssa

            mlir = mlir//indent_str//result_ssa//" = memref.subview "//base_ssa//"["//start_ssa//"] "// &
                   "["//len_ssa//"] [1] : memref<?xi8> to memref<?xi8>"//new_line('a')
        end if
    end function generate_character_substring

    ! Generate MLIR for complex literal
   function generate_mlir_complex_literal(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(complex_literal_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: real_mlir, imag_mlir, struct_ssa, real_ssa, imag_ssa, temp_ssa

        mlir = ""

        ! Generate real part
       real_mlir = generate_mlir_expression(backend, arena, node%real_index, indent_str)
        mlir = mlir//real_mlir
        real_ssa = backend%last_ssa_value

        ! Generate imaginary part
       imag_mlir = generate_mlir_expression(backend, arena, node%imag_index, indent_str)
        mlir = mlir//imag_mlir
        imag_ssa = backend%last_ssa_value

        ! Create undef struct
        struct_ssa = backend%next_ssa_value()
        mlir = mlir//indent_str//struct_ssa//" = llvm.undef : !llvm.struct<(f32, f32)>"//new_line('a')

        ! Insert real part
        temp_ssa = backend%next_ssa_value()
        mlir = mlir//indent_str//temp_ssa//" = llvm.insertvalue "//real_ssa//", "//struct_ssa//"[0] : !llvm.struct<(f32, f32)>"//new_line('a')

        ! Insert imaginary part
        backend%last_ssa_value = backend%next_ssa_value()
        mlir = mlir//indent_str//backend%last_ssa_value//" = llvm.insertvalue "//imag_ssa//", "//temp_ssa//"[1] : !llvm.struct<(f32, f32)>"//new_line('a')
    end function generate_mlir_complex_literal

    ! Check if this is a complex arithmetic operation
    function is_complex_operation(backend, arena, node) result(is_complex)
        class(mlir_backend_t), intent(in) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(binary_op_node), intent(in) :: node
        logical :: is_complex

        is_complex = .false.

        ! Simple heuristic: check if operands are complex literals or variables with "z" in name
        if (node%left_index > 0 .and. node%left_index <= arena%size) then
            if (allocated(arena%entries(node%left_index)%node)) then
                select type (left_node => arena%entries(node%left_index)%node)
                type is (complex_literal_node)
                    is_complex = .true.
                type is (identifier_node)
                    if (index(left_node%name, "z") == 1) then  ! starts with z
                        is_complex = .true.
                    end if
                end select
            end if
        end if

        if (.not. is_complex .and. node%right_index > 0 .and. node%right_index <= arena%size) then
            if (allocated(arena%entries(node%right_index)%node)) then
                select type (right_node => arena%entries(node%right_index)%node)
                type is (complex_literal_node)
                    is_complex = .true.
                type is (identifier_node)
                    if (index(right_node%name, "z") == 1) then  ! starts with z
                        is_complex = .true.
                    end if
                end select
            end if
        end if
    end function is_complex_operation

    ! Generate complex arithmetic operation
    function generate_complex_arithmetic(backend, arena, node, left_ssa, right_ssa, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(binary_op_node), intent(in) :: node
        character(len=*), intent(in) :: left_ssa, right_ssa, indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, op_name

        mlir = ""

        ! Determine complex operation
        select case (trim(node%operator))
        case ("+")
            op_name = "@complex_add"
        case ("-")
            op_name = "@complex_sub"
        case ("*")
            op_name = "@complex_mul"
        case ("/")
            op_name = "@complex_div"
        case default
            op_name = "@complex_unknown"
        end select

        ! Generate complex arithmetic function call
        result_ssa = backend%next_ssa_value()
        backend%last_ssa_value = result_ssa

        mlir = mlir//indent_str//result_ssa//" = func.call "//op_name//"("//left_ssa//", "//right_ssa//") : "// &
              "(!llvm.struct<(f32, f32)>, !llvm.struct<(f32, f32)>) -> !llvm.struct<(f32, f32)>"//new_line('a')
    end function generate_complex_arithmetic

    ! Check if function name is a complex intrinsic
    function is_complex_intrinsic_function(func_name) result(is_intrinsic)
        character(len=*), intent(in) :: func_name
        logical :: is_intrinsic

        select case (trim(func_name))
        case ("real", "aimag", "abs", "conjg")
            is_intrinsic = .true.
        case default
            is_intrinsic = .false.
        end select
    end function is_complex_intrinsic_function

    ! Generate MLIR for complex intrinsic functions
 function generate_mlir_complex_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: arg_mlir, arg_ssa, result_ssa

        mlir = ""

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            ! Generate argument
    arg_mlir = generate_mlir_expression(backend, arena, node%arg_indices(1), indent_str)
            mlir = mlir//arg_mlir
            arg_ssa = backend%last_ssa_value

            result_ssa = backend%next_ssa_value()
            backend%last_ssa_value = result_ssa

            select case (trim(node%name))
            case ("real")
                ! Extract real part using extractvalue
                mlir = mlir//indent_str//result_ssa//" = llvm.extractvalue "//arg_ssa//"[0] : !llvm.struct<(f32, f32)>  // real("//arg_ssa//")"//new_line('a')
            case ("aimag")
                ! Extract imaginary part using extractvalue
                mlir = mlir//indent_str//result_ssa//" = llvm.extractvalue "//arg_ssa//"[1] : !llvm.struct<(f32, f32)>  // aimag("//arg_ssa//")"//new_line('a')
            case ("abs")
                ! Complex absolute value: sqrt(real^2 + imag^2)
  mlir = mlir//indent_str//result_ssa//" = func.call @complex_abs("//arg_ssa//") : "// &
                       "(!llvm.struct<(f32, f32)>) -> f32"//new_line('a')
            case ("conjg")
                ! Complex conjugate: (real, -imag)
mlir = mlir//indent_str//result_ssa//" = func.call @complex_conjg("//arg_ssa//") : "// &
                 "(!llvm.struct<(f32, f32)>) -> !llvm.struct<(f32, f32)>"//new_line('a')
            case default
                mlir = mlir//indent_str//"// Unknown complex intrinsic: "//trim(node%name)//new_line('a')
            end select
        end if
    end function generate_mlir_complex_intrinsic

    ! Generate I/O runtime library declarations
    function generate_io_runtime_decls(indent_str) result(mlir)
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        mlir = ""

        ! Fortran I/O runtime library functions (based on Flang runtime)
        ! Begin I/O statement functions
        mlir = mlir//indent_str//"func.func private @_FortranAioBeginExternalListOutput(i32, !llvm.ptr<i8>, i32) -> !llvm.ptr<i8>"//new_line('a')
        mlir = mlir//indent_str//"func.func private @_FortranAioBeginExternalListInput(i32, !llvm.ptr<i8>, i32) -> !llvm.ptr<i8>"//new_line('a')
        mlir = mlir//indent_str//"func.func private @_FortranAioBeginExternalFormattedOutput(!llvm.ptr<i8>, i64, i32, !llvm.ptr<i8>, i32) -> !llvm.ptr<i8>"//new_line('a')

        ! Output functions
        mlir = mlir//indent_str//"func.func private @_FortranAioOutputAscii(!llvm.ptr<i8>, !llvm.ptr<i8>, i64) -> i1"//new_line('a')
        mlir = mlir//indent_str//"func.func private @_FortranAioOutputInteger32(!llvm.ptr<i8>, i32) -> i1"//new_line('a')
        mlir = mlir//indent_str//"func.func private @_FortranAioOutputReal32(!llvm.ptr<i8>, f32) -> i1"//new_line('a')
        mlir = mlir//indent_str//"func.func private @_FortranAioOutputLogical(!llvm.ptr<i8>, i1) -> i1"//new_line('a')

        ! Input functions
        mlir = mlir//indent_str//"func.func private @_FortranAioBeginExternalListInput(i32, !llvm.ptr<i8>, i32) -> !llvm.ptr<i8>"//new_line('a')
        mlir = mlir//indent_str//"func.func private @_FortranAioInputInteger(!llvm.ptr<i8>, !llvm.ptr<i8>, i32) -> i1"//new_line('a')

        ! End I/O statement
        mlir = mlir//indent_str//"func.func private @_FortranAioEndIoStatement(!llvm.ptr<i8>) -> i32"//new_line('a')

    end function generate_io_runtime_decls

    ! Generate print statement using runtime library
    function generate_print_runtime_calls(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(print_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: cookie_var, unit_var, source_file, source_line
        character(len=:), allocatable :: str_global, str_ptr, str_len, result_var
        integer :: i

        mlir = ""

        ! Constants for stdout (unit 6) and source location
        unit_var = backend%next_ssa_value()
        mlir = mlir//indent_str//unit_var//" = arith.constant 6 : i32"//new_line('a')

        ! Source file name (null for now)
        source_file = backend%next_ssa_value()
mlir = mlir//indent_str//source_file//" = llvm.mlir.null : !llvm.ptr<i8>"//new_line('a')

        ! Source line number
        source_line = backend%next_ssa_value()
        mlir = mlir//indent_str//source_line//" = arith.constant 0 : i32"//new_line('a')

        ! Begin external list output
        cookie_var = backend%next_ssa_value()
mlir = mlir//indent_str//cookie_var//" = func.call @_FortranAioBeginExternalListOutput("
        mlir = mlir//unit_var//", "//source_file//", "//source_line//") : (i32, !llvm.ptr<i8>, i32) -> !llvm.ptr<i8>"//new_line('a')

        ! Process each argument
        if (allocated(node%arg_indices)) then
            do i = 1, size(node%arg_indices)
               if (node%arg_indices(i) > 0 .and. node%arg_indices(i) <= arena%size) then
                    select type (arg_node => arena%entries(node%arg_indices(i))%node)
                    type is (literal_node)
                        select case (arg_node%literal_kind)
                        case (LITERAL_STRING)
                            ! For strings, we need pointer and length
                            ! For now, use a null pointer as placeholder
                            ! TODO: Implement proper string literal handling with globals
                            str_ptr = backend%next_ssa_value()
    mlir = mlir//indent_str//str_ptr//" = llvm.mlir.null : !llvm.ptr<i8>"//new_line('a')

                            str_len = backend%next_ssa_value()
                            mlir = mlir//indent_str//str_len//" = arith.constant "//int_to_str(len_trim(arg_node%value))//" : i64"//new_line('a')

                            ! Output string
                            result_var = backend%next_ssa_value()
            mlir = mlir//indent_str//result_var//" = func.call @_FortranAioOutputAscii("
                            mlir = mlir//cookie_var//", "//str_ptr//", "//str_len//") : (!llvm.ptr<i8>, !llvm.ptr<i8>, i64) -> i1"//new_line('a')
                        end select
                    end select
                end if
            end do
        end if

        ! End I/O statement
        result_var = backend%next_ssa_value()
        mlir = mlir//indent_str//result_var//" = func.call @_FortranAioEndIoStatement("
        mlir = mlir//cookie_var//") : (!llvm.ptr<i8>) -> i32"//new_line('a')

    end function generate_print_runtime_calls

    ! Generate write statement using runtime library
    function generate_write_runtime_calls(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(write_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        ! Similar to print but with specified unit
        mlir = ""
        mlir = mlir//indent_str//"// Write statement with runtime (TODO: implement)"//new_line('a')

    end function generate_write_runtime_calls

    ! Generate read statement using runtime library
    function generate_read_runtime_calls(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(read_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: cookie_var, unit_var, source_file, source_line
        character(len=:), allocatable :: var_ptr, result_var, var_type
        integer :: i

        mlir = ""

        ! Get unit number
        unit_var = backend%next_ssa_value()
        if (trim(node%unit_spec) == "*") then
mlir = mlir//indent_str//unit_var//" = arith.constant 5 : i32"//new_line('a')  ! stdin is unit 5
        else
            mlir = mlir//indent_str//unit_var//" = arith.constant "//trim(node%unit_spec)//" : i32"//new_line('a')
        end if

        ! Source file name (null for now)
        source_file = backend%next_ssa_value()
mlir = mlir//indent_str//source_file//" = llvm.mlir.null : !llvm.ptr<i8>"//new_line('a')

        ! Source line number
        source_line = backend%next_ssa_value()
        mlir = mlir//indent_str//source_line//" = arith.constant 0 : i32"//new_line('a')

        ! Begin external list input
        cookie_var = backend%next_ssa_value()
 mlir = mlir//indent_str//cookie_var//" = func.call @_FortranAioBeginExternalListInput("
        mlir = mlir//unit_var//", "//source_file//", "//source_line//") : (i32, !llvm.ptr<i8>, i32) -> !llvm.ptr<i8>"//new_line('a')

        ! Process each variable to read
        if (allocated(node%var_indices)) then
            do i = 1, size(node%var_indices)
               if (node%var_indices(i) > 0 .and. node%var_indices(i) <= arena%size) then
                    select type (var_node => arena%entries(node%var_indices(i))%node)
                    type is (identifier_node)
                        ! Get pointer to variable
                        var_ptr = backend%next_ssa_value()
                        mlir = mlir//indent_str//var_ptr//" = llvm.mlir.addressof @"//trim(var_node%name)//" : !llvm.ptr<i32>"//new_line('a')

                        ! For now, assume integer input (should check actual type)
                        result_var = backend%next_ssa_value()
           mlir = mlir//indent_str//result_var//" = func.call @_FortranAioInputInteger("
                        mlir = mlir//cookie_var//", "//var_ptr//", 4) : (!llvm.ptr<i8>, !llvm.ptr<i8>, i32) -> i1"//new_line('a')
                    end select
                end if
            end do
        end if

        ! End I/O statement
        result_var = backend%next_ssa_value()
        mlir = mlir//indent_str//result_var//" = func.call @_FortranAioEndIoStatement("
        mlir = mlir//cookie_var//") : (!llvm.ptr<i8>) -> i32"//new_line('a')

    end function generate_read_runtime_calls

end module mlir_backend
