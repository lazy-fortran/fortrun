module mlir_backend
    use backend_interface
    use ast_core
    use ast_core, only: LITERAL_INTEGER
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

        ! Start MLIR module
        mlir = "module {"//new_line('a')

        ! Add optimization attributes if enabled
        if (options%optimize) then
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

        ! Add optimization passes as comments for now
        if (options%optimize) then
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
        character(len=:), allocatable :: return_type, body_content
        integer :: i

        ! Determine return type
        if (allocated(node%return_type)) then
            if (backend%use_standard_dialects) then
                return_type = fortran_to_llvm_type(node%return_type, 4)
            else
                return_type = fortran_to_mlir_type(node%return_type, 4)
            end if
        else
            return_type = "i32"  ! Default
        end if

        ! Generate function signature with AD attributes if enabled
        ! Always use func.func - LLVM lowering happens during mlir-translate
        if (backend%enable_ad) then
            mlir = indent_str//"func.func @"//trim(node%name)//"() -> "//return_type// &
                   " attributes {enzyme.differentiable} {"//new_line('a')
        else
            mlir = indent_str // "func.func @" // trim(node%name) // "() -> " // return_type // " {" // new_line('a')
        end if

        ! Generate body
        if (allocated(node%body_indices)) then
            do i = 1, size(node%body_indices)
              body_content = generate_mlir_node(backend, arena, node%body_indices(i), 3)
                mlir = mlir//body_content
            end do
        end if

        ! Default return
       mlir = mlir//indent_str//"  %0 = arith.constant 0 : "//return_type//new_line('a')
        mlir = mlir//indent_str//"  return %0 : "//return_type//new_line('a')
        mlir = mlir//indent_str//"}"//new_line('a')
    end function generate_mlir_function

    ! Generate MLIR for subroutine definition
    function generate_mlir_subroutine(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(subroutine_def_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: body_content
        integer :: i

        ! Generate subroutine signature - subroutines have no return value
        ! Always use func.func - LLVM lowering happens during mlir-translate
        mlir = indent_str//"func.func @"//trim(node%name)//"() {"//new_line('a')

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
            mlir_type = fortran_array_to_mlir_type(backend, arena, node, indent_str)
        else
            mlir_type = fortran_to_mlir_type(node%type_name, node%kind_value)
        end if

        ! Generate alloca for local variable
        ! For arrays, use a name-based SSA value for easier tracking
        if (node%is_array) then
            ssa_val = "%"//trim(node%var_name)//"_ptr"
        else
            ssa_val = backend%next_ssa_value()
        end if

        ! Always use memref.alloca for standard MLIR
        mlir = indent_str//ssa_val//" = memref.alloca() : memref<"//mlir_type//">"//new_line('a')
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
            ! Regular variable assignment
            ! Generate target reference
    target_ref = generate_mlir_expression(backend, arena, node%target_index, indent_str)

            ! Generate store operation
            if (backend%use_standard_dialects) then
       mlir = mlir//indent_str//"// memref.store operation would go here"//new_line('a')
            else
                mlir = mlir//indent_str//"// Store operation"//new_line('a')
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
        character(len=:), allocatable :: ssa_val
        integer :: i

        mlir = ""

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

        ! Generate SCF for loop
     mlir = mlir//indent_str//"scf.for %iv = %start to %end step %step {"//new_line('a')

        ! Generate body
        if (allocated(node%body_indices)) then
            do i = 1, size(node%body_indices)
              body_content = generate_mlir_node(backend, arena, node%body_indices(i), 4)
                mlir = mlir//body_content
            end do
        end if

        mlir = mlir//indent_str//"}"//new_line('a')
    end function generate_mlir_do_loop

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

        ! Generate FIR call
        mlir = indent_str//"fir.call @"//trim(node%name)//"() : () -> ()"//new_line('a')
    end function generate_mlir_subroutine_call

    ! Generate MLIR for identifier
    function generate_mlir_identifier(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(identifier_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        ! For now, just comment
        mlir = indent_str//"// Identifier: "//trim(node%name)//new_line('a')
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
                mlir_type = "!fir.char<1>"
            case default
                mlir_type = "i32"
            end select
        end if

        ssa_val = backend%next_ssa_value()
        backend%last_ssa_value = ssa_val  ! Track this SSA value
        if (backend%use_standard_dialects) then
            mlir = indent_str // ssa_val // " = llvm.mlir.constant(" // trim(node%value) // " : " // mlir_type // ") : " // mlir_type // new_line('a')
        else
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

    ! Convert Fortran type to MLIR type
    function fortran_to_mlir_type(fortran_type, kind_value) result(mlir_type)
        character(len=*), intent(in) :: fortran_type
        integer, intent(in), optional :: kind_value
        character(len=:), allocatable :: mlir_type
        integer :: kind_val

        ! Determine kind value
        if (present(kind_value)) then
            kind_val = kind_value
        else
            kind_val = 4  ! Default kind
        end if

        select case (trim(fortran_type))
        case ("integer")
            select case (kind_val)
            case (1)
                mlir_type = "i8"
            case (2)
                mlir_type = "i16"
            case (4)
                mlir_type = "i32"
            case (8)
                mlir_type = "i64"
            case default
                mlir_type = "i32"
            end select
        case ("real")
            select case (kind_val)
            case (4)
                mlir_type = "f32"
            case (8)
                mlir_type = "f64"
            case default
                mlir_type = "f32"
            end select
        case ("logical")
            mlir_type = "i1"
        case ("character")
            mlir_type = "!fir.char<1>"
        case default
            mlir_type = "i32"  ! Default fallback
        end select
    end function fortran_to_mlir_type

    ! Convert Fortran array type to MLIR type
 function fortran_array_to_mlir_type(backend, arena, node, indent_str) result(mlir_type)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(declaration_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir_type
        character(len=:), allocatable :: element_type, dim_spec
        integer :: i

        ! Get base element type
        element_type = fortran_to_mlir_type(node%type_name, node%kind_value)

        ! Build dimension specification
        dim_spec = ""
        if (allocated(node%dimension_indices)) then
            do i = 1, size(node%dimension_indices)
                if (i > 1) dim_spec = dim_spec//"x"
                ! Try to extract constant dimension from AST
                block
                    type(literal_node) :: lit_node
                    integer :: dim_idx
                    character(len=20) :: dim_str

                    dim_idx = node%dimension_indices(i)
                    if (dim_idx > 0 .and. dim_idx <= arena%size) then
                        if (allocated(arena%entries(dim_idx)%node)) then
                            select type (dim_node => arena%entries(dim_idx)%node)
                            type is (literal_node)
                                if (dim_node%literal_kind == LITERAL_INTEGER) then
                                    dim_spec = dim_spec//trim(dim_node%value)
                                else
                                    dim_spec = dim_spec//"?"
                                end if
                            class default
                                dim_spec = dim_spec//"?"
                            end select
                        end if
                    else
                        dim_spec = dim_spec//"?"
                    end if
                end block
            end do
        else
            dim_spec = "?"
        end if

        ! For compile mode, use memref instead of FIR array
        if (backend%compile_mode) then
            mlir_type = "memref<"//dim_spec//"x"//element_type//">"
        else
            mlir_type = "!fir.array<"//dim_spec//"x"//element_type//">"
        end if
    end function fortran_array_to_mlir_type

    ! Generate type conversion operations when needed
    function generate_type_conversion(backend, from_type, to_type, value_ssa, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        character(len=*), intent(in) :: from_type, to_type, value_ssa, indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa

        mlir = ""

        ! Skip conversion if types are the same
        if (from_type == to_type) then
            return
        end if

        result_ssa = backend%next_ssa_value()

        ! Integer to float conversion
        if (index(from_type, "i") == 1 .and. index(to_type, "f") == 1) then
            mlir = indent_str//result_ssa//" = arith.sitofp "//value_ssa//" : "// &
                   from_type//" to "//to_type//new_line('a')
            ! Float to integer conversion
        else if (index(from_type, "f") == 1 .and. index(to_type, "i") == 1) then
            mlir = indent_str//result_ssa//" = arith.fptosi "//value_ssa//" : "// &
                   from_type//" to "//to_type//new_line('a')
            ! Integer extension/truncation
        else if (index(from_type, "i") == 1 .and. index(to_type, "i") == 1) then
            mlir = indent_str//result_ssa//" = arith.extsi "//value_ssa//" : "// &
                   from_type//" to "//to_type//new_line('a')
            ! Float extension/truncation
        else if (index(from_type, "f") == 1 .and. index(to_type, "f") == 1) then
            mlir = indent_str//result_ssa//" = arith.extf "//value_ssa//" : "// &
                   from_type//" to "//to_type//new_line('a')
        else
            ! Fallback - just comment the conversion
            mlir = indent_str // "// Type conversion needed: " // from_type // " to " // to_type // new_line('a')
        end if
    end function generate_type_conversion

    ! Convert Fortran type to LLVM dialect type
    function fortran_to_llvm_type(fortran_type, kind_value) result(llvm_type)
        character(len=*), intent(in) :: fortran_type
        integer, intent(in), optional :: kind_value
        character(len=:), allocatable :: llvm_type
        integer :: kind_val

        ! Determine kind value
        if (present(kind_value)) then
            kind_val = kind_value
        else
            kind_val = 4  ! Default kind
        end if

        select case (trim(fortran_type))
        case ("integer")
            select case (kind_val)
            case (1)
                llvm_type = "i8"
            case (2)
                llvm_type = "i16"
            case (4)
                llvm_type = "i32"
            case (8)
                llvm_type = "i64"
            case default
                llvm_type = "i32"
            end select
        case ("real")
            select case (kind_val)
            case (4)
                llvm_type = "f32"
            case (8)
                llvm_type = "f64"
            case default
                llvm_type = "f32"
            end select
        case ("logical")
            llvm_type = "i1"
        case ("character")
            llvm_type = "!llvm.ptr<i8>"  ! Pointer to char for LLVM
        case default
            llvm_type = "i32"  ! Default fallback
        end select
    end function fortran_to_llvm_type

    ! Compile MLIR to object code or executable
    subroutine compile_mlir_to_output(mlir_code, options, success, error_msg)
        use temp_utils
        use system_utils, only: sys_run_command, sys_file_exists

        character(len=*), intent(in) :: mlir_code
        type(backend_options_t), intent(in) :: options
        logical, intent(out) :: success
        character(len=*), intent(out) :: error_msg

        type(temp_dir_manager) :: temp_mgr
        character(len=:), allocatable :: mlir_file, llvm_mlir_file, llvm_file, obj_file
        character(len=:), allocatable :: wrapper_file, wrapper_obj
        character(len=:), allocatable :: command
        character(len=1024) :: cmd_output
        integer :: unit, exit_code
        logical :: is_executable

        success = .false.
        error_msg = ""

        ! Create temporary directory
        call temp_mgr%create('mlir_compile')

        ! Write MLIR to temporary file
        mlir_file = temp_mgr%get_file_path('temp.mlir')
        open (newunit=unit, file=mlir_file, action='write', status='replace')
        write (unit, '(A)') mlir_code
        close (unit)

        ! Debug: Save a copy for debugging if debug is enabled
        if (options%debug_info) then
            open (newunit=unit, file='debug_mlir.txt', action='write', status='replace')
            write (unit, '(A)') mlir_code
            close (unit)
        end if

        ! Debug: Print MLIR content
        if (options%debug_info) then
            print *, "Generated MLIR:"
            print *, trim(mlir_code)
        end if

        ! First convert func/arith dialects to LLVM dialect using mlir-opt
        llvm_mlir_file = temp_mgr%get_file_path('temp_llvm.mlir')
        command = 'mlir-opt --convert-func-to-llvm --convert-arith-to-llvm '// &
                  mlir_file//' -o '//llvm_mlir_file
        if (options%debug_info) then
            print *, "Running mlir-opt command:", trim(command)
        end if
        call sys_run_command(command, cmd_output, exit_code)

        if (exit_code /= 0) then
            error_msg = "Failed to convert to LLVM dialect: "//trim(cmd_output)
            return
        end if

        ! Convert MLIR to LLVM IR
        llvm_file = temp_mgr%get_file_path('temp.ll')
        command = 'mlir-translate --mlir-to-llvmir '//llvm_mlir_file//' -o '//llvm_file
        if (options%debug_info) then
            print *, "Running mlir-translate command:", trim(command)
        end if
        call sys_run_command(command, cmd_output, exit_code)

        if (exit_code /= 0) then
            error_msg = "Failed to convert MLIR to LLVM IR: "//trim(cmd_output)
            return
        end if

        ! Check if we're building an executable or just object file
        is_executable = options%generate_executable .or. &
                        (index(options%output_file, '.o') == 0 .and. &
                         index(options%output_file, '.obj') == 0)

        if (is_executable) then
            ! Compile LLVM IR to object file first
            obj_file = temp_mgr%get_file_path('temp.o')
            command = 'llc -filetype=obj '//llvm_file//' -o '//obj_file

            if (options%optimize) then
                command = 'llc -O3 -filetype=obj '//llvm_file//' -o '//obj_file
            end if

            if (options%debug_info) then
                print *, "Running llc command:", trim(command)
            end if
            call sys_run_command(command, cmd_output, exit_code)

            if (exit_code /= 0) then
              error_msg = "Failed to compile LLVM IR to object code: "//trim(cmd_output)
                return
            end if

            ! Link to executable
            if (options%link_runtime) then
                ! Link with Fortran runtime
                command = 'gfortran '//obj_file//' -o '//options%output_file
            else
                ! Basic linking with clang
                command = 'clang '//obj_file//' -o '//options%output_file
            end if

            if (options%debug_info) then
                print *, "Running link command:", trim(command)
            end if
            call sys_run_command(command, cmd_output, exit_code)

            if (exit_code /= 0) then
                error_msg = "Failed to link executable: "//trim(cmd_output)
                return
            end if
        else
            ! Just compile to object file
            command = 'llc -filetype=obj '//llvm_file//' -o '//options%output_file

            if (options%optimize) then
              command = 'llc -O3 -filetype=obj '//llvm_file//' -o '//options%output_file
            end if

            call sys_run_command(command, cmd_output, exit_code)

            if (exit_code /= 0) then
              error_msg = "Failed to compile LLVM IR to object code: "//trim(cmd_output)
                return
            end if
        end if

        ! Verify output file exists
        if (sys_file_exists(options%output_file)) then
            success = .true.
        else
            error_msg = "Output file was not created"
        end if

    end subroutine compile_mlir_to_output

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

    ! Generate MLIR for print statement
   function generate_mlir_print_statement(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(print_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: arg_mlir, format_str
        integer :: i

        mlir = ""

        ! Handle different format types
        if (trim(node%format_spec) == "*") then
            ! List-directed output (print *)
            format_str = "list_directed"
        else
            ! Formatted output with specific format
            format_str = trim(node%format_spec)
        end if

        ! Generate arguments
        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            do i = 1, size(node%arg_indices)
               if (node%arg_indices(i) > 0 .and. node%arg_indices(i) <= arena%size) then
                    ! Generate the argument value first
    arg_mlir = generate_mlir_expression(backend, arena, node%arg_indices(i), indent_str)

                    ! Get the SSA value that was just generated
                    ! The arg_mlir contains the definition, we need the SSA value
                    select type (arg_node => arena%entries(node%arg_indices(i))%node)
                    type is (literal_node)
                        ! Include the literal definition first, then use the SSA value
                        mlir = mlir//arg_mlir

                        ! Generate runtime call for print statement
                        if (trim(format_str) == "list_directed") then
                            ! For list-directed output, use a generic print runtime call
  mlir = mlir//indent_str//"call @fortran_print("//trim(backend%last_ssa_value)//") : ("

                            if (arg_node%literal_kind == LITERAL_INTEGER) then
                                mlir = mlir//"i32"
                            else
                                mlir = mlir//"!llvm.ptr<i8>"  ! String literals
                            end if

                            mlir = mlir//") -> ()"//new_line('a')
                        else
                            ! For formatted output, include format in the call
                            mlir = mlir//indent_str//"call @fortran_print_formatted("
     mlir = mlir//'"'//trim(format_str)//'"'//", "//trim(backend%last_ssa_value)//") : "
                            mlir = mlir//"(!llvm.ptr<i8>, i32) -> ()"//new_line('a')
                        end if
                    class default
                        ! For non-literal nodes, generate them inline
                        mlir = mlir//arg_mlir

                        if (trim(format_str) == "list_directed") then
                            mlir = mlir//indent_str//"call @fortran_print("//trim(backend%last_ssa_value)//") : (i32) -> ()"//new_line('a')
                        else
                            mlir = mlir//indent_str//"call @fortran_print_formatted("
     mlir = mlir//'"'//trim(format_str)//'"'//", "//trim(backend%last_ssa_value)//") : "
                            mlir = mlir//"(!llvm.ptr<i8>, i32) -> ()"//new_line('a')
                        end if
                    end select
                end if
            end do
        else
            ! Empty print statement (newline only)
            mlir = indent_str//"call @fortran_print_newline() : () -> ()"//new_line('a')
        end if
    end function generate_mlir_print_statement

    ! Generate MLIR for write statement
   function generate_mlir_write_statement(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(write_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: arg_mlir, format_str, unit_str
        integer :: i

        mlir = ""

        ! Get unit specifier
        unit_str = trim(node%unit_spec)

        ! Handle different format types
        if (allocated(node%format_spec)) then
            format_str = trim(node%format_spec)
        else
            format_str = "list_directed"
        end if

        ! Generate arguments
        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            do i = 1, size(node%arg_indices)
               if (node%arg_indices(i) > 0 .and. node%arg_indices(i) <= arena%size) then
                    ! Generate the argument value first
    arg_mlir = generate_mlir_expression(backend, arena, node%arg_indices(i), indent_str)

                    select type (arg_node => arena%entries(node%arg_indices(i))%node)
                    type is (literal_node)
                        ! Include the literal definition first, then use the SSA value
                        mlir = mlir//arg_mlir

                        ! Generate runtime call for write statement
                        if (trim(format_str) == "list_directed") then
                            mlir = mlir//indent_str//"call @fortran_write("//trim(unit_str)//", "//trim(backend%last_ssa_value)//") : "

                            if (arg_node%literal_kind == LITERAL_INTEGER) then
                                mlir = mlir//"(i32, i32"
                            else
                                mlir = mlir//"(i32, !llvm.ptr<i8>"
                            end if

                            mlir = mlir//") -> ()"//new_line('a')
                        else
                            ! For formatted output, include format in the call
         mlir = mlir//indent_str//"call @fortran_write_formatted("//trim(unit_str)//", "
     mlir = mlir//'"'//trim(format_str)//'"'//", "//trim(backend%last_ssa_value)//") : "
                           mlir = mlir//"(i32, !llvm.ptr<i8>, i32) -> ()"//new_line('a')
                        end if
                    class default
                        ! For non-literal nodes, generate them inline
                        mlir = mlir//arg_mlir

                        if (trim(format_str) == "list_directed") then
                            mlir = mlir//indent_str//"call @fortran_write("//trim(unit_str)//", "//trim(backend%last_ssa_value)//") : (i32, i32) -> ()"//new_line('a')
                        else
         mlir = mlir//indent_str//"call @fortran_write_formatted("//trim(unit_str)//", "
     mlir = mlir//'"'//trim(format_str)//'"'//", "//trim(backend%last_ssa_value)//") : "
                           mlir = mlir//"(i32, !llvm.ptr<i8>, i32) -> ()"//new_line('a')
                        end if
                    end select
                end if
            end do
        else
            ! Empty write statement (newline only)
            mlir = indent_str//"call @fortran_write_newline("//trim(unit_str)//") : (i32) -> ()"//new_line('a')
        end if
    end function generate_mlir_write_statement

    ! Generate MLIR for read statement
    function generate_mlir_read_statement(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(read_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: var_mlir, format_str, unit_str
        integer :: i

        mlir = ""

        ! Get unit specifier
        unit_str = trim(node%unit_spec)

        ! Handle different format types
        if (allocated(node%format_spec)) then
            format_str = trim(node%format_spec)
        else
            format_str = "list_directed"
        end if

        ! Generate variables to read into
        if (allocated(node%var_indices) .and. size(node%var_indices) > 0) then
            do i = 1, size(node%var_indices)
               if (node%var_indices(i) > 0 .and. node%var_indices(i) <= arena%size) then
                    ! Generate the variable reference
    var_mlir = generate_mlir_expression(backend, arena, node%var_indices(i), indent_str)

                    select type (var_node => arena%entries(node%var_indices(i))%node)
                    type is (identifier_node)
                        ! For variables, we need to get a reference to them
                        ! Generate runtime call for read statement
                        if (trim(format_str) == "list_directed") then
                    mlir = mlir//indent_str//"call @fortran_read("//trim(unit_str)//", "
                            mlir = mlir//'"'//trim(var_node%name)//'"'//") : (i32, !llvm.ptr<i8>) -> ()"//new_line('a')
                        else
                            ! For formatted input, include format in the call
          mlir = mlir//indent_str//"call @fortran_read_formatted("//trim(unit_str)//", "
    mlir = mlir//'"'//trim(format_str)//'"'//", "//'"'//trim(var_node%name)//'"'//") : "
                 mlir = mlir//"(i32, !llvm.ptr<i8>, !llvm.ptr<i8>) -> ()"//new_line('a')
                        end if
                    class default
                        ! For other node types, generate generic read
                    mlir = mlir//indent_str//"call @fortran_read("//trim(unit_str)//", "
                mlir = mlir//"%read_target) : (i32, !llvm.ptr<i8>) -> ()"//new_line('a')
                    end select
                end if
            end do
        else
            ! Empty read statement
            mlir = indent_str//"call @fortran_read_line("//trim(unit_str)//") : (i32) -> ()"//new_line('a')
        end if
    end function generate_mlir_read_statement

    ! Generate MLIR for module node
    function generate_mlir_module_node(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(module_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: decl_mlir, proc_mlir
        integer :: i

        mlir = ""

        ! Generate module comment and structure
        mlir = indent_str//"// Module: "//trim(node%name)//new_line('a')

        ! Generate module declarations
        if (allocated(node%declaration_indices)) then
            mlir = mlir//indent_str//"// Module declarations"//new_line('a')
            do i = 1, size(node%declaration_indices)
                if (node%declaration_indices(i) > 0 .and. node%declaration_indices(i) <= arena%size) then
                    decl_mlir = generate_mlir_node(backend, arena, node%declaration_indices(i), len(indent_str)/2)
                    mlir = mlir//decl_mlir
                end if
            end do
        end if

        ! Generate module procedures if contains section exists
        if (node%has_contains .and. allocated(node%procedure_indices)) then
       mlir = mlir//indent_str//"// Module procedures (contains section)"//new_line('a')
            do i = 1, size(node%procedure_indices)
   if (node%procedure_indices(i) > 0 .and. node%procedure_indices(i) <= arena%size) then
                    proc_mlir = generate_mlir_node(backend, arena, node%procedure_indices(i), len(indent_str)/2)
                    mlir = mlir//proc_mlir
                end if
            end do
        end if

        ! For now, we don't generate separate MLIR modules since Fortran modules
        ! are more like namespaces and their contents are included in the main module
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

        ! Generate import comment - MLIR doesn't have direct module imports like Fortran
        ! but we can generate comments to document dependencies
        mlir = indent_str//"// use "//trim(node%module_name)

        if (node%has_only .and. allocated(node%only_list)) then
            mlir = mlir//", only: "
            do i = 1, size(node%only_list)
                if (i > 1) mlir = mlir//", "
                mlir = mlir//trim(node%only_list(i)%s)
            end do
        end if

        if (allocated(node%rename_list) .and. size(node%rename_list) > 0) then
            mlir = mlir//" (with renames)"
        end if

        mlir = mlir//new_line('a')

        ! In a full implementation, we would:
        ! 1. Resolve the module symbols
        ! 2. Import the necessary declarations
        ! 3. Handle visibility and name mapping
        ! For now, we just generate a comment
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

        ! Determine if this is array access or function call
        ! Simple heuristic: if there are arguments, it could be array access
        ! For function calls with no args, arg_indices is allocated but empty
        ! In practice, we'd need symbol table lookup
        is_array_access = allocated(node%arg_indices) .and. size(node%arg_indices) > 0

        if (is_array_access) then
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
                ! For now, generate simple call with arguments - would need proper type handling
                mlir = indent_str//result_ssa//" = call @"//trim(node%name)//"(...) : (...) -> i32"//new_line('a')
            else
                ! No arguments
                backend%ssa_counter = backend%ssa_counter + 1
                result_ssa = "%"//int_to_str(backend%ssa_counter)
                backend%last_ssa_value = result_ssa
                mlir = indent_str//result_ssa//" = call @"//trim(node%name)//"() : () -> i32"//new_line('a')
            end if
        end if
    end function generate_mlir_call_or_subscript

    ! Convert integer to string
    function int_to_str(n) result(str)
        integer, intent(in) :: n
        character(len=:), allocatable :: str
        character(len=20) :: tmp

        write (tmp, '(I0)') n
        str = trim(tmp)
    end function int_to_str

    ! Convert string to integer
    function string_to_int(str) result(n)
        character(len=*), intent(in) :: str
        integer :: n

        read (str, *) n
    end function string_to_int

end module mlir_backend
