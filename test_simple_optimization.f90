program test_simple_optimization
    use iso_fortran_env, only: error_unit
    use mlir_backend
    use backend_interface
    use ast_core, only: ast_arena_t, create_ast_stack, LITERAL_INTEGER
    use ast_factory
    implicit none

    type(ast_arena_t) :: arena
    type(mlir_backend_t) :: backend
    type(backend_options_t) :: options
    character(len=:), allocatable :: output
    character(len=256) :: error_msg
    integer :: decl_idx, prog_idx

    print *, "=== Simple MLIR Optimization Test ==="

    ! Create simple program
    arena = create_ast_stack()
    decl_idx = push_declaration(arena, "integer", "x", kind_value=4)
    prog_idx = push_program(arena, "test", [decl_idx])

    ! Test without optimization
    options%optimize = .false.
    call backend%generate_code(arena, prog_idx, options, output, error_msg)

    if (len_trim(error_msg) == 0) then
        print *, "SUCCESS: Generated MLIR without optimization"
        print *, "Length:", len(output)
    else
        print *, "ERROR:", trim(error_msg)
        stop 1
    end if

    ! Reset backend
    call backend%reset_ssa_counter()

    ! Test with optimization
    options%optimize = .true.
    call backend%generate_code(arena, prog_idx, options, output, error_msg)

    if (len_trim(error_msg) == 0) then
        print *, "SUCCESS: Generated MLIR with optimization"
    print *, "Contains optimization comment:", index(output, "Optimization enabled") > 0
        print *, "Length:", len(output)
    else
        print *, "ERROR:", trim(error_msg)
        stop 1
    end if

    print *, "=== Test completed successfully ==="
end program test_simple_optimization
