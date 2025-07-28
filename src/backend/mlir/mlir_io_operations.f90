! MLIR I/O Operations Module
! This module contains all I/O related functions for the MLIR backend
module mlir_io_operations
    use mlir_backend_types
    use mlir_hlfir_helpers
    use ast_module
    use string_utils
    implicit none

    private
    public :: generate_mlir_print_statement, generate_mlir_write_statement, generate_mlir_read_statement
    public :: generate_io_error_check, generate_simple_print_for_compile, generate_print_with_printf
    public :: generate_io_runtime_decls, generate_hlfir_io_runtime_decls
    public :: generate_print_runtime_calls, generate_write_runtime_calls, generate_read_runtime_calls

contains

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

    ! Additional I/O functions will be extracted and added here...
    ! (The implementations would be extracted from the main file)

end module mlir_io_operations