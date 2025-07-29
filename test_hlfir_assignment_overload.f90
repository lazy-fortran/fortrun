program test_hlfir_assignment_overload
    use ast_core, only: ast_arena_t, create_ast_stack
    use ast_factory
    use backend_interface
    use backend_factory
    implicit none

    type(ast_arena_t) :: arena
    class(backend_t), allocatable :: backend
    type(backend_options_t) :: backend_opts
    character(len=:), allocatable :: mlir_code
    character(len=256) :: error_msg
    integer :: prog_idx, interface_idx, func_idx, assign_idx
    integer :: var1_idx, var2_idx, decl1_idx, decl2_idx

    print *, "=== HLFIR Assignment Overload Test ==="

    arena = create_ast_stack()

    ! Create subroutine for assignment operator overload
    func_idx = push_subroutine_def(arena, "vector_assign", &
                                   param_indices=[integer ::], &
                                   body_indices=[integer ::])

    ! Create assignment interface
    interface_idx = push_interface_block(arena, "assignment(=)", [func_idx])

    ! Create variable declarations
    decl1_idx = push_declaration(arena, "vector", "v1")
    decl2_idx = push_declaration(arena, "vector", "v2")

    ! Create variable identifiers
    var1_idx = push_identifier(arena, "v1")
    var2_idx = push_identifier(arena, "v2")

    ! Create assignment: v1 = v2
    assign_idx = push_assignment(arena, var1_idx, var2_idx)

    prog_idx = push_program(arena, "test_assignment", [interface_idx, decl1_idx, decl2_idx, assign_idx])

    ! Configure backend for MLIR generation
    backend_opts%compile_mode = .false.

    ! Create MLIR backend
    call create_backend("mlir", backend, error_msg)
    if (len_trim(error_msg) > 0) then
        print *, "Error creating backend:", trim(error_msg)
        stop 1
    end if

    ! Generate MLIR code
    call backend%generate_code(arena, prog_idx, backend_opts, mlir_code, error_msg)
    
    if (len_trim(error_msg) > 0) then
        print *, "Error generating code:", trim(error_msg)
        stop 1
    end if

    print *, "=== Generated MLIR ==="
    if (allocated(mlir_code)) then
        print *, mlir_code
    else
        print *, "(No MLIR generated)"
    end if
    print *, "=== End MLIR ==="
    
    ! Check for proper HLFIR types
    if (index(mlir_code, "!fir.ref<!fir.type<vector>>") > 0) then
        print *, "SUCCESS: Uses proper HLFIR types (!fir.ref<!fir.type<vector>>)"
    else
        print *, "WARNING: May not use proper HLFIR types"
    end if
    
    if (index(mlir_code, "!fir.ref<none>") > 0) then
        print *, "ERROR: Still uses !fir.ref<none> (should use proper types)"
    end if
    
    if (index(mlir_code, "fir.call @vector_assign") > 0) then
        print *, "SUCCESS: Assignment overload calls correct procedure"
    else
        print *, "ERROR: Assignment overload not working"
    end if
    
end program test_hlfir_assignment_overload