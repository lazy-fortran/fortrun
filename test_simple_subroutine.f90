program test_simple_subroutine
    use mlir_backend
    use backend_interface
    use ast_core, only: ast_arena_t, create_ast_stack, create_subroutine_def, &
                        subroutine_def_node, create_program, program_node
    implicit none

    type(mlir_backend_t) :: backend
    type(backend_options_t) :: options
    character(len=:), allocatable :: output
    character(len=256) :: error_msg
    type(ast_arena_t) :: arena
    type(subroutine_def_node) :: sub_node
    type(program_node) :: prog_node
    integer, allocatable :: empty_array(:)
    integer :: sub_idx, prog_idx

    ! Create empty array for body/params
    allocate (empty_array(0))

    ! Create arena and nodes
    arena = create_ast_stack()

    ! Create a simple subroutine node
    sub_node = create_subroutine_def("hello", empty_array, empty_array, 1, 1)
    call arena%push(sub_node, "subroutine_def")
    sub_idx = arena%size

    ! Create program with subroutine
    prog_node = create_program("test", [sub_idx], 1, 1)
    call arena%push(prog_node, "program")
    prog_idx = arena%size

    ! Test MLIR generation
    options%compile_mode = .true.
    call backend%generate_code(arena, prog_idx, options, output, error_msg)

    if (len_trim(error_msg) > 0) then
        print *, "Error: ", trim(error_msg)
        stop 1
    end if

    print *, "Generated MLIR:"
    print *, output

    if (index(output, "func.func @hello") > 0) then
        print *, "SUCCESS: Subroutine generation works!"
        stop 0
    else
        print *, "FAIL: Missing subroutine function"
        stop 1
    end if

end program test_simple_subroutine
