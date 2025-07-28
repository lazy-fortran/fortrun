! MLIR I/O Operations Module
! This module contains all I/O related functions for the MLIR backend
module mlir_io_operations
    use backend_interface
    use ast_core
    use ast_core, only: LITERAL_INTEGER, LITERAL_REAL, LITERAL_STRING, LITERAL_COMPLEX
    use mlir_utils
    use mlir_types
    use mlir_hlfir_helpers
    use string_utils, only: int_to_str, string_to_int, str_to_int
    implicit none

    private
    public :: generate_mlir_print_statement, generate_mlir_write_statement, generate_mlir_read_statement
    public :: generate_io_error_check, generate_simple_print_for_compile, generate_print_with_printf
    public :: generate_io_runtime_decls, generate_hlfir_io_runtime_decls
    public :: generate_print_runtime_calls, generate_write_runtime_calls, generate_read_runtime_calls

    ! Forward declaration of backend type to avoid circular dependencies
    type, abstract :: mlir_backend_t
        integer :: ssa_counter = 0
        character(len=:), allocatable :: last_ssa_value
    contains
        procedure(next_ssa_value_interface), deferred :: next_ssa_value
        procedure(get_symbol_memref_interface), deferred :: get_symbol_memref
    end type mlir_backend_t

    abstract interface
        function next_ssa_value_interface(this) result(ssa_name)
            import :: mlir_backend_t
            class(mlir_backend_t), intent(inout) :: this
            character(len=:), allocatable :: ssa_name
        end function next_ssa_value_interface

        function get_symbol_memref_interface(this, name) result(memref_ssa)
            import :: mlir_backend_t
            class(mlir_backend_t), intent(in) :: this
            character(len=*), intent(in) :: name
            character(len=:), allocatable :: memref_ssa
        end function get_symbol_memref_interface
    end interface

contains   function generate_mlir_print_statement(backend, arena, node, indent_str) result(mlir)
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

        ! HLFIR: Always use proper HLFIR print operations
        mlir = generate_print_runtime_calls(backend, arena, node, indent_str)
    end function generate_mlir_print_statement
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

        ! HLFIR: Always use runtime library
        mlir = generate_write_runtime_calls(backend, arena, node, indent_str)
    end function generate_mlir_write_statement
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

        ! HLFIR: Always use runtime library
        mlir = generate_read_runtime_calls(backend, arena, node, indent_str)
    end function generate_mlir_read_statement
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
    function generate_simple_print_for_compile(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(print_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: format_str, str_global, str_ptr
        integer :: i

        mlir = ""

        ! For now, just handle simple string literals with printf
        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            if (node%arg_indices(1) > 0 .and. node%arg_indices(1) <= arena%size) then
                select type (arg_node => arena%entries(node%arg_indices(1))%node)
                type is (literal_node)
                    if (arg_node%literal_kind == LITERAL_STRING) then
                        ! Create global string for format
                        backend%ssa_counter = backend%ssa_counter + 1
                        str_global = "@str_"//int_to_str(backend%ssa_counter)

                        ! Add global string declaration to backend's global_declarations
                        ! Properly escape the string for LLVM - remove quotes from the value
                        block
                            character(len=:), allocatable :: clean_value, global_decl
                            clean_value = trim(arg_node%value)
                            ! Remove surrounding quotes if present
                            if (len(clean_value) >= 2 .and. clean_value(1:1) == '"' .and. &
                                clean_value(len(clean_value):len(clean_value)) == '"') then
                                clean_value = clean_value(2:len(clean_value) - 1)
                            end if
                            format_str = clean_value//'\0A\00'  ! Add newline and null terminator
                global_decl = "  "//str_global//" = llvm.mlir.global internal constant "
                            global_decl = global_decl//'"'//format_str//'" : !llvm.array<'//int_to_str(len(clean_value) + 2)// &
                                   ' x i8>'//new_line('a')

                            ! Add to global declarations
                            if (.not. allocated(backend%global_declarations)) then
                                backend%global_declarations = ""
                            end if
   backend%global_declarations = backend%global_declarations//global_decl//new_line('a')

                            ! Return empty for inline generation
                            mlir = ""
                        end block

                        ! Get pointer to string
                        str_ptr = backend%next_ssa_value()
                        block
                            character(len=:), allocatable :: clean_value
                            integer :: actual_len
                            clean_value = trim(arg_node%value)
                            ! Remove surrounding quotes if present
                            if (len(clean_value) >= 2 .and. clean_value(1:1) == '"' .and. &
                                clean_value(len(clean_value):len(clean_value)) == '"') then
                                clean_value = clean_value(2:len(clean_value) - 1)
                            end if
                            actual_len = len(clean_value) + 2  ! +2 for \0A\00

                 mlir = mlir//indent_str//str_ptr//" = llvm.mlir.addressof "//str_global
    mlir = mlir//" : !llvm.ptr<array<"//int_to_str(actual_len)//" x i8>>"//new_line('a')

                            ! Cast to generic pointer for printf
                            backend%ssa_counter = backend%ssa_counter + 1
                            mlir = mlir//indent_str//"%"//int_to_str(backend%ssa_counter)//" = llvm.bitcast "//str_ptr
                            mlir = mlir//" : !llvm.ptr<array<"//int_to_str(actual_len)//" x i8>> to !llvm.ptr"//new_line('a')

                            ! Call printf using llvm.call with proper return type
                            backend%ssa_counter = backend%ssa_counter + 1
                           mlir = mlir//indent_str//"%"//int_to_str(backend%ssa_counter)
                            mlir = mlir//" = llvm.call @printf(%"//int_to_str(backend%ssa_counter-1)// &
                                   ") : (!llvm.ptr) -> i32"//new_line('a')
                        end block
                    end if
                end select
            end if
        end if

    end function generate_simple_print_for_compile
    function generate_print_with_printf(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(print_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: format_str, str_global
        character(len=:), allocatable :: format_ptr, result_ssa
        integer :: i

        mlir = ""

        ! Handle all types of print arguments
        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            ! Loop through all arguments
            do i = 1, size(node%arg_indices)
               if (node%arg_indices(i) > 0 .and. node%arg_indices(i) <= arena%size) then
                    select type (arg_node => arena%entries(node%arg_indices(i))%node)
                    type is (literal_node)
                        if (arg_node%literal_kind == LITERAL_STRING) then
                            ! Generate global string constant
                            format_str = trim(arg_node%value)
                            ! Remove quotes if present
                            if (len(format_str) >= 2) then
                            if (format_str(1:1) == '"' .and. format_str(len(format_str):len(format_str)) == '"') then
                                format_str = format_str(2:len(format_str) - 1)
                            end if
                            end if

                            ! Add newline for print *
                            format_str = format_str//"\n"

                            ! Create global string constant
                            backend%ssa_counter = backend%ssa_counter + 1
                            str_global = "@str_"//int_to_str(backend%ssa_counter)

                            ! Add global declaration
                            if (.not. allocated(backend%global_declarations)) then
                                backend%global_declarations = ""
                            end if

                            ! Create null-terminated string global
                            block
                                character(len=:), allocatable :: global_decl
                                character(len=:), allocatable :: array_repr
                                integer :: str_len, i

                                ! Calculate actual string length accounting for escape sequences
                                str_len = 0
                                i = 1
                                do while (i <= len(format_str))
                                if (i < len(format_str) .and. format_str(i:i) == '\' .and. format_str(i+1:i+1) == 'n') then
                                    str_len = str_len + 1  ! \n counts as 1 character
                                    i = i + 2
                                else
                                    str_len = str_len + 1
                                    i = i + 1
                                end if
                                end do
                                str_len = str_len + 1  ! +1 for null terminator

                    global_decl = "  llvm.mlir.global private constant "//str_global// &
                          "(dense<["//format_string_to_array(format_str)//", 0]> : "// &
                                          "tensor<"//int_to_str(str_len)//"xi8>) : "// &
                                           "!llvm.array<"//int_to_str(str_len)//" x i8>"

   backend%global_declarations = backend%global_declarations//global_decl//new_line('a')
                            end block

                            ! Generate printf call
                            format_ptr = backend%next_ssa_value()
          mlir = mlir//indent_str//format_ptr//" = llvm.mlir.addressof "//str_global// &
                                   " : !llvm.ptr"//new_line('a')

                            ! Call printf directly with the pointer
                            backend%ssa_counter = backend%ssa_counter + 1
                       mlir = mlir//indent_str//"%"//int_to_str(backend%ssa_counter)// &
                               " = llvm.call @printf(" // format_ptr // &
                                       ") vararg(!llvm.func<i32 (!llvm.ptr, ...)>) : (!llvm.ptr) -> i32" // new_line('a')
                        else if (arg_node%literal_kind == LITERAL_INTEGER) then
                            ! Integer literal - generate format string "%d\n" and pass the integer
                 call generate_integer_printf(backend, arg_node%value, mlir, indent_str)
                        else
                            ! Other literal types - implement proper handling
                            call backend%add_error("Unsupported literal type in print statement: "// &
                                   int_to_str(arg_node%literal_kind))
   mlir = mlir//indent_str//"// ERROR: Unsupported literal type in print"//new_line('a')
                        end if
                    type is (identifier_node)
                        ! Variable reference - load and print as integer
               call generate_variable_printf(backend, arena, arg_node, mlir, indent_str)
                    type is (binary_op_node)
                        ! Expression - evaluate and print result
             call generate_expression_printf(backend, arena, arg_node, mlir, indent_str)
                    class default
                        ! Other node types - implement proper handling
                      call backend%add_error("Unsupported node type in print statement")
      mlir = mlir//indent_str//"// ERROR: Unsupported node type in print"//new_line('a')
                    end select
                end if
            end do
        else
            ! No arguments - just print newline
            call backend%add_error("Print statement with no arguments not implemented")
            mlir = indent_str//"// ERROR: Print with no arguments"//new_line('a')
        end if

    end function generate_print_with_printf
    function generate_io_runtime_decls(indent_str) result(mlir)
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        mlir = ""

        ! Fortran I/O runtime library functions (based on Flang runtime)
        ! Begin I/O statement functions
        mlir = mlir//indent_str//"func.func private @_FortranAioBeginExternalListOutput(i32, !llvm.ptr, i32) -> !llvm.ptr"// &
               new_line('a')
        mlir = mlir//indent_str//"func.func private @_FortranAioBeginExternalListInput(i32, !llvm.ptr, i32) -> !llvm.ptr"// &
               new_line('a')
        mlir = mlir//indent_str// &
               "func.func private @_FortranAioBeginExternalFormattedOutput(!llvm.ptr, i64, i32, !llvm.ptr, i32) -> !llvm.ptr"// &
               new_line('a')

        ! Output functions
        mlir = mlir//indent_str//"func.func private @_FortranAioOutputAscii(!llvm.ptr, !llvm.ptr, i64) -> i1"//new_line('a')
        mlir = mlir//indent_str//"func.func private @_FortranAioOutputInteger32(!llvm.ptr, i32) -> i1"//new_line('a')
        mlir = mlir//indent_str//"func.func private @_FortranAioOutputReal32(!llvm.ptr, f32) -> i1"//new_line('a')
        mlir = mlir//indent_str//"func.func private @_FortranAioOutputLogical(!llvm.ptr, i1) -> i1"//new_line('a')

        ! Input functions
        mlir = mlir//indent_str//"func.func private @_FortranAioInputInteger(!llvm.ptr, !llvm.ptr, i32) -> i1"//new_line('a')

        ! End I/O statement
        mlir = mlir//indent_str//"func.func private @_FortranAioEndIoStatement(!llvm.ptr) -> i32"//new_line('a')

    end function generate_io_runtime_decls
    function generate_hlfir_io_runtime_decls(indent_str) result(mlir)
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        mlir = ""

        ! HLFIR Fortran I/O runtime library functions
        ! Begin I/O statement functions
        mlir = mlir//indent_str//"func.func private @_FortranAioBeginExternalListOutput(i32) -> !fir.ref<!fir.box<none>>"// &
               new_line('a')
        mlir = mlir//indent_str//"func.func private @_FortranAioBeginExternalListInput(i32) -> !fir.ref<!fir.box<none>>"// &
               new_line('a')
        mlir = mlir//indent_str// &
               "func.func private @_FortranAioBeginExternalFormattedOutput"// &
               "(i32, !fir.ref<!fir.char<1,?>>, i64) -> !fir.ref<!fir.box<none>>"// &
               new_line('a')

        ! Output functions
        mlir = mlir//indent_str// &
               "func.func private @_FortranAioOutputAscii"// &
               "(!fir.ref<!fir.box<none>>, !fir.ref<!fir.char<1,?>>, i64) -> i1"//new_line('a')
        mlir = mlir//indent_str// &
               "func.func private @_FortranAioOutputInteger32(!fir.ref<!fir.box<none>>, i32) -> i1"//new_line('a')
        mlir = mlir//indent_str// &
               "func.func private @_FortranAioOutputReal32(!fir.ref<!fir.box<none>>, f32) -> i1"//new_line('a')
        mlir = mlir//indent_str// &
               "func.func private @_FortranAioOutputLogical(!fir.ref<!fir.box<none>>, i1) -> i1"//new_line('a')

        ! Input functions
        mlir = mlir//indent_str// &
               "func.func private @_FortranAioInputInteger(!fir.ref<!fir.box<none>>, !fir.ref<i32>) -> i1"//new_line('a')

        ! End I/O statement
        mlir = mlir//indent_str//"func.func private @_FortranAioEndIoStatement(!fir.ref<!fir.box<none>>) -> i32"//new_line('a')

    end function generate_hlfir_io_runtime_decls
    function generate_print_runtime_calls(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(print_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: print_args, arg_list
        integer :: i

        mlir = ""

        ! HLFIR Implementation: Use hlfir.print for print statements
        arg_list = ""
        
        ! Process each argument for HLFIR print
        if (allocated(node%arg_indices)) then
            do i = 1, size(node%arg_indices)
                if (node%arg_indices(i) > 0 .and. node%arg_indices(i) <= arena%size) then
                    select type (arg_node => arena%entries(node%arg_indices(i))%node)
                    type is (literal_node)
                        select case (arg_node%literal_kind)
                        case (LITERAL_STRING)
                            ! Generate HLFIR string literal
                            ! HLFIR: Use helper function for string literals
                            mlir = mlir//generate_hlfir_string_literal(backend, trim(arg_node%value), indent_str)
                            print_args = backend%last_ssa_value
                        case (LITERAL_INTEGER)
                            ! Generate HLFIR integer constant
                            print_args = backend%next_ssa_value()
                            ! HLFIR: Use hlfir.expr for conversions
                            mlir = mlir//indent_str//print_args//" = hlfir.expr { %c = fir.convert "//trim(arg_node%value)// &
                                   " : i32 to !fir.int<4>; fir.result %c : !fir.int<4> } : !hlfir.expr<!fir.int<4>>"//new_line('a')
                        case (LITERAL_REAL)
                            ! Generate HLFIR real constant
                            print_args = backend%next_ssa_value()
                            ! HLFIR: Use hlfir.expr for conversions
                            mlir = mlir//indent_str//print_args//" = hlfir.expr { %c = fir.convert "//trim(arg_node%value)// &
                                   " : f32 to !fir.real<4>; fir.result %c : !fir.real<4> } : !hlfir.expr<!fir.real<4>>"//new_line('a')
                        case (LITERAL_LOGICAL)
                            ! Generate HLFIR logical constant
                            print_args = backend%next_ssa_value()
                            if (trim(arg_node%value) == ".true.") then
                                ! HLFIR: Use hlfir.expr for logical constants
                                mlir = mlir//indent_str//print_args//" = hlfir.expr { %c = fir.convert true : i1 to !fir.logical<1>; fir.result %c : !fir.logical<1> } : !hlfir.expr<!fir.logical<1>>"//new_line('a')
                            else
                                ! HLFIR: Use hlfir.expr for logical constants
                                mlir = mlir//indent_str//print_args//" = hlfir.expr { %c = fir.convert false : i1 to !fir.logical<1>; fir.result %c : !fir.logical<1> } : !hlfir.expr<!fir.logical<1>>"//new_line('a')
                            end if
                        case default
                            ! Unsupported literal type
                            call backend%add_error("Unsupported literal type in HLFIR print: "//int_to_str(arg_node%literal_kind))
                            print_args = backend%next_ssa_value()
                            mlir = mlir//indent_str//"// ERROR: Unsupported literal type"//new_line('a')
                        end select
                        
                        ! Add argument to arg_list for hlfir.print
                        if (len_trim(arg_list) > 0) then
                            arg_list = arg_list//", "//print_args
                        else
                            arg_list = print_args
                        end if
                        
                    class default
                        ! For other node types, generate expression and add to print
                        print_args = generate_mlir_expression(backend, arena, node%arg_indices(i), indent_str)
                        mlir = mlir//print_args
                        if (len_trim(arg_list) > 0) then
                            arg_list = arg_list//", "//backend%last_ssa_value
                        else
                            arg_list = backend%last_ssa_value
                        end if
                    end select
                end if
            end do
        end if

        ! Generate HLFIR print operation
        if (len_trim(arg_list) > 0) then
            mlir = mlir//indent_str//"hlfir.print ("//arg_list//") : ("
            ! Add type signature for arguments (simplified for now)
            mlir = mlir//"...)"//new_line('a')
        else
            ! Empty print statement (newline only)
            mlir = mlir//indent_str//"hlfir.print () : ()"//new_line('a')
        end if

    end function generate_print_runtime_calls
    function generate_write_runtime_calls(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(write_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: cookie_ssa, unit_ssa, status_ssa
        character(len=:), allocatable :: format_str, format_ssa, format_len_ssa, format_ref_ssa
        character(len=:), allocatable :: arg_ssa, iostat_var, str_ref_ssa, str_len_ssa
        integer :: i
        logical :: has_format, has_iostat

        mlir = ""
        
        ! Check if we have a format specifier
        has_format = allocated(node%format_spec) .and. len_trim(node%format_spec) > 0
        has_iostat = .false.  ! TODO: Add iostat support to AST
        
        ! Get unit number
        unit_ssa = backend%next_ssa_value()
        if (allocated(node%unit_spec)) then
            if (trim(node%unit_spec) == "*") then
                ! Standard output
                mlir = mlir//indent_str//unit_ssa//" = arith.constant 6 : i32"//new_line('a')
            else
                ! Unit number from spec
                mlir = mlir//indent_str//unit_ssa//" = arith.constant "//trim(node%unit_spec)//" : i32"//new_line('a')
            end if
        else
            ! Default to stdout
            mlir = mlir//indent_str//unit_ssa//" = arith.constant 6 : i32"//new_line('a')
        end if
        
        ! Begin I/O operation
        cookie_ssa = backend%next_ssa_value()
        if (has_format) then
            ! Formatted output
            format_str = trim(node%format_spec)
            ! Remove quotes if present
            if (len(format_str) >= 2) then
                if (format_str(1:1) == "'" .and. format_str(len(format_str):len(format_str)) == "'") then
                    format_str = format_str(2:len(format_str)-1)
                end if
            end if
            
            ! Generate format string literal
            format_ssa = backend%next_ssa_value()
            ! HLFIR: Use helper function for string literals
            mlir = mlir//generate_hlfir_string_literal(backend, format_str, indent_str)
            format_ssa = backend%last_ssa_value
            
            format_len_ssa = backend%next_ssa_value()
            mlir = mlir//indent_str//format_len_ssa//" = arith.constant "//int_to_str(len(format_str))// &
                   " : i64"//new_line('a')
            
            ! Convert format string to ref
            format_ref_ssa = backend%next_ssa_value()
            mlir = mlir//indent_str//format_ref_ssa//" = fir.convert "//format_ssa// &
                   " : (!fir.char<1,"//int_to_str(len(format_str))//&
                   ">) -> !fir.ref<!fir.char<1,?>>"//new_line('a')
            
            ! Call formatted output begin
            mlir = mlir//indent_str//cookie_ssa//" = fir.call @_FortranAioBeginExternalFormattedOutput("// &
                   unit_ssa//", "//format_ref_ssa//", "//format_len_ssa// &
                   ") : (i32, !fir.ref<!fir.char<1,?>>, i64) -> !fir.ref<!fir.box<none>>"//new_line('a')
        else
            ! List-directed output
            mlir = mlir//indent_str//cookie_ssa//" = fir.call @_FortranAioBeginExternalListOutput("// &
                   unit_ssa//") : (i32) -> !fir.ref<!fir.box<none>>"//new_line('a')
        end if
        
        ! Output each argument
        if (allocated(node%arg_indices)) then
            do i = 1, size(node%arg_indices)
                if (node%arg_indices(i) > 0 .and. node%arg_indices(i) <= arena%size) then
                    ! Output the value based on its type
                    select type (arg_node => arena%entries(node%arg_indices(i))%node)
                    type is (literal_node)
                        select case (arg_node%literal_kind)
                        case (LITERAL_STRING)
                            ! Generate string literal with fir.string_lit
                            arg_ssa = backend%next_ssa_value()
                            block
                                character(len=:), allocatable :: str_val
                                str_val = trim(arg_node%value)
                                ! Remove quotes if present
                                if (len(str_val) >= 2) then
                                    if ((str_val(1:1) == "'" .and. str_val(len(str_val):len(str_val)) == "'") .or. &
                                        (str_val(1:1) == '"' .and. str_val(len(str_val):len(str_val)) == '"')) then
                                        str_val = str_val(2:len(str_val)-1)
                                    end if
                                end if
                                ! HLFIR: Use helper function for string literals
                                mlir = mlir//generate_hlfir_string_literal(backend, str_val, indent_str)
                                arg_ssa = backend%last_ssa_value
                            end block
                            
                            ! Convert string to ref for output
                            str_ref_ssa = backend%next_ssa_value()
                            block
                                character(len=:), allocatable :: str_val2
                                str_val2 = trim(arg_node%value)
                                ! Remove quotes if present
                                if (len(str_val2) >= 2) then
                                    if ((str_val2(1:1) == "'" .and. str_val2(len(str_val2):len(str_val2)) == "'") .or. &
                                        (str_val2(1:1) == '"' .and. str_val2(len(str_val2):len(str_val2)) == '"')) then
                                        str_val2 = str_val2(2:len(str_val2)-1)
                                    end if
                                end if
                                mlir = mlir//indent_str//str_ref_ssa//" = fir.convert "//arg_ssa// &
                                       " : (!fir.char<1,"//int_to_str(len(str_val2))//&
                                       ">) -> !fir.ref<!fir.char<1,?>>"//new_line('a')
                                
                                mlir = mlir//generate_hlfir_constant(backend, int_to_str(len(str_val2)), "i64", indent_str)
                                str_len_ssa = backend%last_ssa_value
                            end block
                            
                            ! Output string
                            status_ssa = backend%next_ssa_value()
                            mlir = mlir//indent_str//status_ssa//" = fir.call @_FortranAioOutputAscii("// &
                                   cookie_ssa//", "//str_ref_ssa//", "//str_len_ssa// &
                                   ") : (!fir.ref<!fir.box<none>>, !fir.ref<!fir.char<1,?>>, i64) -> i1"//new_line('a')
                        case (LITERAL_INTEGER)
                            ! Generate integer literal
                            arg_ssa = backend%next_ssa_value()
                            mlir = mlir//indent_str//arg_ssa//" = arith.constant "//trim(arg_node%value)//" : i32"//new_line('a')
                            
                            ! Output integer
                            status_ssa = backend%next_ssa_value()
                            mlir = mlir//indent_str//status_ssa//" = fir.call @_FortranAioOutputInteger32("// &
                                   cookie_ssa//", "//arg_ssa//") : (!fir.ref<!fir.box<none>>, i32) -> i1"// &
                                   new_line('a')
                        case (LITERAL_REAL)
                            ! Generate real literal
                            arg_ssa = backend%next_ssa_value()
                            mlir = mlir//indent_str//arg_ssa//" = arith.constant "//trim(arg_node%value)//" : f32"//new_line('a')
                            
                            ! Output real
                            status_ssa = backend%next_ssa_value()
                            mlir = mlir//indent_str//status_ssa//" = fir.call @_FortranAioOutputReal32("// &
                                   cookie_ssa//", "//arg_ssa//") : (!fir.ref<!fir.box<none>>, f32) -> i1"// &
                                   new_line('a')
                        end select
                    type is (identifier_node)
                        ! Generate code to load the variable
                        mlir = mlir//generate_mlir_node(backend, arena, node%arg_indices(i), 2)
                        arg_ssa = backend%last_ssa_value
                        
                        ! Output variable - assume integer for now (TODO: track types properly)
                        status_ssa = backend%next_ssa_value()
                        mlir = mlir//indent_str//status_ssa//" = fir.call @_FortranAioOutputInteger32("// &
                               cookie_ssa//", "//arg_ssa//") : (!fir.ref<!fir.box<none>>, i32) -> i1"// &
                               new_line('a')
                    end select
                end if
            end do
        end if
        
        ! End I/O statement
        status_ssa = backend%next_ssa_value()
        mlir = mlir//indent_str//status_ssa//" = fir.call @_FortranAioEndIoStatement("// &
               cookie_ssa//") : (!fir.ref<!fir.box<none>>) -> i32"//new_line('a')
        
        ! TODO: Handle iostat if present in extended AST

    end function generate_write_runtime_calls
    function generate_read_runtime_calls(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(read_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: cookie_ssa, unit_ssa, status_ssa
        character(len=:), allocatable :: format_str, format_ssa, format_len_ssa, format_ref_ssa
        character(len=:), allocatable :: var_ssa, var_ref_ssa
        integer :: i
        logical :: has_format
        
        mlir = ""
        
        ! Check if we have a format specifier
        has_format = allocated(node%format_spec) .and. len_trim(node%format_spec) > 0
        
        ! Get unit number
        unit_ssa = backend%next_ssa_value()
        if (allocated(node%unit_spec)) then
            if (trim(node%unit_spec) == "*") then
                ! Standard input
                mlir = mlir//indent_str//unit_ssa//" = arith.constant 5 : i32"//new_line('a')
            else
                ! Unit number from spec
                mlir = mlir//indent_str//unit_ssa//" = arith.constant "//trim(node%unit_spec)//" : i32"//new_line('a')
            end if
        else
            ! Default to stdin
            mlir = mlir//indent_str//unit_ssa//" = arith.constant 5 : i32"//new_line('a')
        end if
        
        ! Begin I/O operation
        cookie_ssa = backend%next_ssa_value()
        if (has_format) then
            ! Formatted input
            format_str = trim(node%format_spec)
            ! Remove quotes if present
            if (len(format_str) >= 2) then
                if (format_str(1:1) == "'" .and. format_str(len(format_str):len(format_str)) == "'") then
                    format_str = format_str(2:len(format_str)-1)
                end if
            end if
            
            ! Generate format string literal
            format_ssa = backend%next_ssa_value()
            ! HLFIR: Use helper function for string literals
            mlir = mlir//generate_hlfir_string_literal(backend, format_str, indent_str)
            format_ssa = backend%last_ssa_value
            
            format_len_ssa = backend%next_ssa_value()
            mlir = mlir//indent_str//format_len_ssa//" = arith.constant "//int_to_str(len(format_str))//" : i64"//new_line('a')
            
            format_ref_ssa = backend%next_ssa_value()
            mlir = mlir//indent_str//format_ref_ssa//" = fir.convert "//format_ssa// &
                   " : (!fir.char<1,"//int_to_str(len(format_str))//&
                   ">) -> !fir.ref<!fir.char<1,?>>"//new_line('a')
            
            mlir = mlir//indent_str//cookie_ssa//" = fir.call @_FortranAioBeginExternalFormattedInput("// &
                   unit_ssa//", "//format_ref_ssa//", "//format_len_ssa// &
                   ") : (i32, !fir.ref<!fir.char<1,?>>, i64) -> !fir.ref<!fir.box<none>>"//new_line('a')
        else
            ! List-directed input
            mlir = mlir//indent_str//cookie_ssa//" = fir.call @_FortranAioBeginExternalListInput("// &
                   unit_ssa//") : (i32) -> !fir.ref<!fir.box<none>>"//new_line('a')
        end if

        ! Process each variable to read
        if (allocated(node%var_indices)) then
            do i = 1, size(node%var_indices)
               if (node%var_indices(i) > 0 .and. node%var_indices(i) <= arena%size) then
                    select type (var_node => arena%entries(node%var_indices(i))%node)
                    type is (identifier_node)
                        ! Get reference to variable
                        ! For now, generate the variable SSA directly (TODO: look up from symbol table)
                        var_ssa = "%"//trim(var_node%name)
                        
                        ! Read integer (TODO: handle other types)
                        status_ssa = backend%next_ssa_value()
                        mlir = mlir//indent_str//status_ssa//" = fir.call @_FortranAioInputInteger("// &
                               cookie_ssa//", "//var_ssa//") : (!fir.ref<!fir.box<none>>, !fir.ref<i32>) -> i1"// &
                               new_line('a')
                    end select
                end if
            end do
        end if

        ! End I/O statement
        status_ssa = backend%next_ssa_value()
        mlir = mlir//indent_str//status_ssa//" = fir.call @_FortranAioEndIoStatement("// &
               cookie_ssa//") : (!fir.ref<!fir.box<none>>) -> i32"//new_line('a')

    end function generate_read_runtime_calls

end module mlir_io_operations
