program test_hlfir_io_simple
    use backend_interface
    use backend_factory
    use ast_core, only: ast_arena_t, create_ast_stack, LITERAL_STRING
    use ast_factory
    implicit none

    type(ast_arena_t) :: arena
    class(backend_t), allocatable :: backend
    type(backend_options_t) :: options
    character(len=:), allocatable :: output
    character(len=256) :: error_msg, factory_error
    integer :: print_idx, str_idx, prog_idx

    print *, "=== Simple HLFIR I/O Test ==="

    ! Create MLIR backend
    factory_error = ""
    call create_backend("mlir", backend, factory_error)
    if (len_trim(factory_error) > 0) then
        print *, "FAIL: Could not create MLIR backend: ", trim(factory_error)
        stop 1
    end if

    ! Test simple print statement: print *, "Hello"
    arena = create_ast_stack()
    str_idx = push_literal(arena, "Hello", LITERAL_STRING)
    print_idx = push_print_statement(arena, "*", [str_idx])
    prog_idx = push_program(arena, "test", [print_idx])

    ! Generate MLIR code
    options%compile_mode = .false.
    call backend%generate_code(arena, prog_idx, options, output, error_msg)

    if (len_trim(error_msg) > 0) then
        print *, "ERROR: ", trim(error_msg)
        stop 1
    end if

    ! Show results
    print *, "=== Generated MLIR ==="
    if (allocated(output) .and. len(output) > 0) then
        print *, output
        ! Check for FIR runtime calls
        if (index(output, "fir.call @_FortranAio") > 0) then
            print *, "SUCCESS: Found HLFIR-compliant FIR runtime calls!"
        else
            print *, "ISSUE: No FIR runtime calls found"
        end if
    else
        print *, "(No MLIR output generated - this indicates the backend output issue)"
    end if
    print *, "=== End MLIR ==="

end program test_hlfir_io_simple