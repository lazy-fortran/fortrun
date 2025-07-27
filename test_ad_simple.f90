program test_ad_simple
    use mlir_backend
    use backend_interface
    use ast_core, only: ast_arena_t, create_ast_stack, LITERAL_REAL
    use ast_factory
    implicit none

    type(ast_arena_t) :: arena
    type(mlir_backend_t) :: backend
    type(backend_options_t) :: options
    character(len=:), allocatable :: output
    character(len=256) :: error_msg
    integer :: func_idx, param_idx, body_idx, prog_idx

    print *, "Testing basic AD functionality..."

    ! Create simple function: f(x) = x * x
    arena = create_ast_stack()
    param_idx = push_declaration(arena, "real", "x", kind_value=4)
    body_idx = push_binary_op(arena, &
                              push_identifier(arena, "x"), &
                              push_identifier(arena, "x"), "*")
    func_idx = push_function_def(arena, "square", [param_idx], [body_idx], "real")
    prog_idx = push_program(arena, "test", [func_idx])

    ! Enable AD
    options%optimize = .false.
    options%enable_ad = .true.
    options%generate_gradients = .true.
    options%generate_llvm = .true.
    call backend%generate_code(arena, prog_idx, options, output, error_msg)

    if (len_trim(error_msg) == 0) then
        print *, "SUCCESS: Generated MLIR with AD support"
        print *, "Has AD annotations:", index(output, "Enzyme AD") > 0
        print *, "Has attributes:", index(output, "attributes") > 0
        print *, "Output length:", len(output)

        ! Write to file for inspection
        open (10, file='ad_output.mlir')
        write (10, '(A)') output
        close (10)
        print *, "Output written to ad_output.mlir"
    else
        print *, "ERROR:", trim(error_msg)
    end if
end program test_ad_simple
