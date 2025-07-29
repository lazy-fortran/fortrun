program test_simple_allocate
    use backend_interface
    use backend_factory
    use ast_core
    use ast_factory
    implicit none

    type(ast_arena_t) :: arena
    class(backend_t), allocatable :: backend
    type(backend_options_t) :: options
    character(len=:), allocatable :: output
    character(len=256) :: error_msg, factory_error
    integer :: ptr_idx, alloc_idx, prog_idx

    factory_error = ""
    call create_backend("mlir", backend, factory_error)
    if (len_trim(factory_error) > 0) then
        print *, "FAIL: Could not create MLIR backend: ", trim(factory_error)
        stop 1
    end if

    arena = create_ast_stack()
    
    ! Create: integer, pointer :: p
    ptr_idx = push_declaration(arena, "integer", "p", is_pointer=.true.)
    ! Create: allocate(p)
    alloc_idx = push_allocate(arena, [ptr_idx])
    prog_idx = push_program(arena, "test", [ptr_idx, alloc_idx])

    call backend%generate_code(arena, prog_idx, options, output, error_msg)

    if (len_trim(error_msg) > 0) then
        print *, "Error: ", trim(error_msg)
        stop 1
    end if
    
    print *, "=== Generated MLIR ==="
    print *, output
    print *, "=== End MLIR ==="
    
    if (index(output, "fir.allocmem") > 0) then
        print *, "SUCCESS: Uses fir.allocmem"
    else
        print *, "FAIL: Does not use fir.allocmem"
    end if
    
end program test_simple_allocate