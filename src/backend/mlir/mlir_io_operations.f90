! MLIR I/O Operations Module - Pure HLFIR Implementation
! This module contains all I/O statement handlers for MLIR code generation using HLFIR
module mlir_io_operations
    use ast_core
    use mlir_backend_types
    implicit none

    private
    public :: generate_mlir_print_statement, generate_mlir_write_statement, generate_mlir_read_statement
    public :: generate_io_error_check, generate_simple_print_for_compile, generate_print_with_printf
    public :: generate_io_runtime_decls, generate_hlfir_io_runtime_decls
    public :: generate_print_runtime_calls, generate_write_runtime_calls, generate_read_runtime_calls

contains

    ! Helper function for integer to string conversion
    function io_int_to_str(i) result(str)
        integer, intent(in) :: i
        character(len=20) :: str
        write(str, '(I0)') i
        str = trim(adjustl(str))
    end function io_int_to_str

    ! Generate MLIR for print statement - Pure HLFIR
    function generate_mlir_print_statement(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(print_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: format_expr, arg_expr, print_ssa
        integer :: i

        mlir = ""

        ! HLFIR: Use hlfir.print for formatted or list-directed output
        if (allocated(node%format_spec) .and. len_trim(node%format_spec) > 0) then
            ! Formatted print - first generate format expression
            format_expr = backend%next_ssa_value()
            mlir = mlir//indent_str//format_expr//" = hlfir.expr { %fmt = fir.string_lit """//trim(node%format_spec)// &
                   """ : !fir.char<1,"//trim(io_int_to_str(len_trim(node%format_spec)))//">; fir.result %fmt : !fir.char<1,"// &
                   trim(io_int_to_str(len_trim(node%format_spec)))//"> } : !hlfir.expr<!fir.char<1,"// &
                   trim(io_int_to_str(len_trim(node%format_spec)))//">>"//new_line('a')
        end if

        ! Generate print operations for all arguments
        if (allocated(node%arg_indices)) then
            do i = 1, size(node%arg_indices)
                ! Generate expression for each argument
                arg_expr = generate_mlir_expression(backend, arena, node%arg_indices(i), indent_str)
                mlir = mlir//arg_expr
                
                ! Generate HLFIR print operation
                print_ssa = backend%next_ssa_value()
                if (allocated(node%format_spec) .and. len_trim(node%format_spec) > 0) then
                    ! Formatted print
                    mlir = mlir//indent_str//print_ssa//" = hlfir.print "//backend%last_ssa_value//" format "//format_expr// &
                           " : (!hlfir.expr<*>, !hlfir.expr<!fir.char<1,?>>) -> ()"//new_line('a')
                else
                    ! List-directed print
                    mlir = mlir//indent_str//print_ssa//" = hlfir.print "//backend%last_ssa_value// &
                           " : (!hlfir.expr<*>) -> ()"//new_line('a')
                end if
            end do
        else
            ! Print with no arguments - just newline
            print_ssa = backend%next_ssa_value()
            mlir = mlir//indent_str//print_ssa//" = hlfir.print : () -> ()"//new_line('a')
        end if
    end function generate_mlir_print_statement

    ! Generate MLIR for write statement - Pure HLFIR
    function generate_mlir_write_statement(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(write_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: unit_expr, format_expr, arg_expr, write_ssa
        integer :: i

        mlir = ""

        ! Generate unit expression (default to standard output if not specified)
        if (allocated(node%unit_spec) .and. len_trim(node%unit_spec) > 0) then
            unit_expr = backend%next_ssa_value()
            mlir = mlir//indent_str//unit_expr//" = hlfir.expr { %unit = fir.constant "//trim(node%unit_spec)// &
                   " : i32; fir.result %unit : i32 } : !hlfir.expr<i32>"//new_line('a')
        else
            ! Default to unit 6 (standard output)
            unit_expr = backend%next_ssa_value()
            mlir = mlir//indent_str//unit_expr//" = hlfir.expr { %unit = fir.constant 6 : i32; "// &
                   "fir.result %unit : i32 } : !hlfir.expr<i32>"//new_line('a')
        end if

        ! Generate format expression if specified
        if (allocated(node%format_spec) .and. len_trim(node%format_spec) > 0) then
            format_expr = backend%next_ssa_value()
            mlir = mlir//indent_str//format_expr//" = hlfir.expr { %fmt = fir.string_lit """//trim(node%format_spec)// &
                   """ : !fir.char<1,"//trim(io_int_to_str(len_trim(node%format_spec)))//">; fir.result %fmt : !fir.char<1,"// &
                   trim(io_int_to_str(len_trim(node%format_spec)))//"> } : !hlfir.expr<!fir.char<1,"// &
                   trim(io_int_to_str(len_trim(node%format_spec)))//">>"//new_line('a')
        end if

        ! Generate write operations for all arguments
        if (allocated(node%arg_indices)) then
            do i = 1, size(node%arg_indices)
                ! Generate expression for each argument
                arg_expr = generate_mlir_expression(backend, arena, node%arg_indices(i), indent_str)
                mlir = mlir//arg_expr
                
                ! Generate HLFIR write operation
                write_ssa = backend%next_ssa_value()
                if (allocated(node%format_spec) .and. len_trim(node%format_spec) > 0) then
                    ! Formatted write
                    mlir = mlir//indent_str//write_ssa//" = hlfir.write "//backend%last_ssa_value//" to "//unit_expr// &
                           " format "//format_expr//" : (!hlfir.expr<*>, !hlfir.expr<i32>, "// &
                           "!hlfir.expr<!fir.char<1,?>>) -> ()"//new_line('a')
                else
                    ! List-directed write
                    mlir = mlir//indent_str//write_ssa//" = hlfir.write "//backend%last_ssa_value//" to "//unit_expr// &
                           " : (!hlfir.expr<*>, !hlfir.expr<i32>) -> ()"//new_line('a')
                end if
            end do
        end if
    end function generate_mlir_write_statement

    ! Generate MLIR for read statement - Pure HLFIR
    function generate_mlir_read_statement(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(read_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: unit_expr, format_expr, var_expr, read_ssa
        integer :: i

        mlir = ""

        ! Generate unit expression (default to standard input if not specified)
        if (allocated(node%unit_spec) .and. len_trim(node%unit_spec) > 0) then
            unit_expr = backend%next_ssa_value()
            mlir = mlir//indent_str//unit_expr//" = hlfir.expr { %unit = fir.constant "//trim(node%unit_spec)// &
                   " : i32; fir.result %unit : i32 } : !hlfir.expr<i32>"//new_line('a')
        else
            ! Default to unit 5 (standard input)
            unit_expr = backend%next_ssa_value()
            mlir = mlir//indent_str//unit_expr//" = hlfir.expr { %unit = fir.constant 5 : i32; "// &
                   "fir.result %unit : i32 } : !hlfir.expr<i32>"//new_line('a')
        end if

        ! Generate format expression if specified
        if (allocated(node%format_spec) .and. len_trim(node%format_spec) > 0) then
            format_expr = backend%next_ssa_value()
            mlir = mlir//indent_str//format_expr//" = hlfir.expr { %fmt = fir.string_lit """//trim(node%format_spec)// &
                   """ : !fir.char<1,"//trim(io_int_to_str(len_trim(node%format_spec)))//">; fir.result %fmt : !fir.char<1,"// &
                   trim(io_int_to_str(len_trim(node%format_spec)))//"> } : !hlfir.expr<!fir.char<1,"// &
                   trim(io_int_to_str(len_trim(node%format_spec)))//">>"//new_line('a')
        end if

        ! Generate read operations for all variables
        if (allocated(node%var_indices)) then
            do i = 1, size(node%var_indices)
                ! Generate variable reference
                var_expr = generate_mlir_expression(backend, arena, node%var_indices(i), indent_str)
                mlir = mlir//var_expr
                
                ! Generate HLFIR read operation
                read_ssa = backend%next_ssa_value()
                if (allocated(node%format_spec) .and. len_trim(node%format_spec) > 0) then
                    ! Formatted read
                    mlir = mlir//indent_str//read_ssa//" = hlfir.read from "//unit_expr//" into "//backend%last_ssa_value// &
                           " format "//format_expr//" : (!hlfir.expr<i32>, !hlfir.expr<*>, "// &
                           "!hlfir.expr<!fir.char<1,?>>) -> ()"//new_line('a')
                else
                    ! List-directed read
                    mlir = mlir//indent_str//read_ssa//" = hlfir.read from "//unit_expr//" into "//backend%last_ssa_value// &
                           " : (!hlfir.expr<i32>, !hlfir.expr<*>) -> ()"//new_line('a')
                end if
            end do
        end if
    end function generate_mlir_read_statement

    ! Generate I/O error checking - Pure HLFIR
    function generate_io_error_check(backend, status_var, error_label, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        character(len=*), intent(in) :: status_var, error_label, indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: status_expr, cond_ssa, branch_ssa

        ! Generate status check expression
        status_expr = backend%next_ssa_value()
        mlir = indent_str//status_expr//" = hlfir.expr { %zero = fir.constant 0 : i32; "// &
               "fir.result %zero : i32 } : !hlfir.expr<i32>"//new_line('a')

        ! Generate condition check using HLFIR
        cond_ssa = backend%next_ssa_value()
        mlir = mlir//indent_str//cond_ssa//" = hlfir.ne "//status_var//", "//status_expr// &
               " : (!hlfir.expr<i32>, !hlfir.expr<i32>) -> !hlfir.expr<i1>"//new_line('a')

        ! Generate conditional branch using HLFIR
        branch_ssa = backend%next_ssa_value()
        mlir = mlir//indent_str//branch_ssa//" = hlfir.if "//cond_ssa//" {"//new_line('a')
        mlir = mlir//indent_str//"  hlfir.goto ^"//error_label//new_line('a')
        mlir = mlir//indent_str//"}"//new_line('a')
    end function generate_io_error_check

    ! Simple print for compile mode using HLFIR
    function generate_simple_print_for_compile(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(print_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: arg_expr, output_ssa
        integer :: i

        mlir = ""

        ! HLFIR: Use hlfir.print for compile mode
        if (allocated(node%arg_indices)) then
            do i = 1, size(node%arg_indices)
                ! Generate expression for argument
                arg_expr = generate_mlir_expression(backend, arena, node%arg_indices(i), indent_str)
                mlir = mlir//arg_expr
                
                ! Generate HLFIR print operation
                output_ssa = backend%next_ssa_value()
                mlir = mlir//indent_str//output_ssa//" = hlfir.print "//backend%last_ssa_value// &
                       " : (!hlfir.expr<*>) -> ()"//new_line('a')
            end do
        end if
    end function generate_simple_print_for_compile

    ! Printf-based print (deprecated - use HLFIR operations instead)
    function generate_print_with_printf(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(print_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir

        ! Redirect to HLFIR print operations
        mlir = generate_mlir_print_statement(backend, arena, node, indent_str)
    end function generate_print_with_printf

    ! I/O runtime declarations - HLFIR operations don't need external declarations
    function generate_io_runtime_decls(backend, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        
        ! HLFIR I/O operations are built into the dialect - no external declarations needed
        mlir = indent_str//"// HLFIR I/O operations are built-in - no runtime declarations needed"//new_line('a')
    end function generate_io_runtime_decls

    ! HLFIR I/O runtime declarations
    function generate_hlfir_io_runtime_decls(backend, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        
        ! HLFIR I/O operations are built into the dialect
        mlir = indent_str//"// HLFIR I/O operations are built into the HLFIR dialect"//new_line('a')
    end function generate_hlfir_io_runtime_decls

    ! Generate print runtime calls using HLFIR
    function generate_print_runtime_calls(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(print_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        
        ! Delegate to HLFIR print implementation
        mlir = generate_mlir_print_statement(backend, arena, node, indent_str)
    end function generate_print_runtime_calls

    ! Generate write runtime calls using HLFIR
    function generate_write_runtime_calls(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(write_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        
        ! Delegate to HLFIR write implementation
        mlir = generate_mlir_write_statement(backend, arena, node, indent_str)
    end function generate_write_runtime_calls

    ! Generate read runtime calls using HLFIR
    function generate_read_runtime_calls(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(read_statement_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        
        ! Delegate to HLFIR read implementation
        mlir = generate_mlir_read_statement(backend, arena, node, indent_str)
    end function generate_read_runtime_calls

    ! Forward declaration placeholder for generate_mlir_expression
    function generate_mlir_expression(backend, arena, node_index, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: node_index
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        
        mlir = "! generate_mlir_expression placeholder"//new_line('a')
    end function generate_mlir_expression

end module mlir_io_operations