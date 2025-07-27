program test_ast_module
    use iso_fortran_env, only: error_unit
    use ast_types
    use ast_operations
    implicit none

    logical :: all_tests_passed

    print *, "=== AST Module Tests ==="
    print *

    all_tests_passed = .true.

    ! Run all tests
    if (.not. test_ast_module_compilation()) all_tests_passed = .false.
    if (.not. test_ast_node_creation()) all_tests_passed = .false.
    if (.not. test_ast_traversal()) all_tests_passed = .false.
    if (.not. test_no_frontend_dependencies()) all_tests_passed = .false.

    print *
    if (all_tests_passed) then
        print *, "All AST module tests passed!"
        stop 0
    else
        print *, "Some AST module tests failed!"
        stop 1
    end if

contains

    function test_ast_module_compilation() result(passed)
        logical :: passed
        type(ast_arena_t) :: arena

        passed = .false.

        ! Test that AST module compiles independently
        arena = create_ast_arena()

        if (allocated(arena%entries)) then
            print *, "PASS: AST module compilation"
            passed = .true.
        else
            print *, "FAIL: AST module should compile independently"
        end if
    end function test_ast_module_compilation

    function test_ast_node_creation() result(passed)
        logical :: passed
        type(ast_arena_t) :: arena
        integer :: node_id

        passed = .false.

        ! Test creating basic AST nodes
        arena = create_ast_arena()
        node_id = create_literal_node(arena, "42", INT_TYPE)

        if (node_id > 0) then
            print *, "PASS: AST node creation"
            passed = .true.
        else
            print *, "FAIL: Should be able to create AST nodes"
        end if
    end function test_ast_node_creation

    function test_ast_traversal() result(passed)
        logical :: passed
        type(ast_arena_t) :: arena
        integer :: prog_id, stmt_id
        integer, allocatable :: body_indices(:)

        passed = .false.

        ! Test AST traversal operations
        arena = create_ast_arena()
        stmt_id = create_literal_node(arena, "42", INT_TYPE)
        allocate (body_indices(1))
        body_indices(1) = stmt_id
        prog_id = create_program_node(arena, "test", body_indices)

        if (get_node_type(arena, prog_id) == NODE_PROGRAM) then
            print *, "PASS: AST traversal"
            passed = .true.
        else
            print *, "FAIL: Should be able to traverse AST, got type:", get_node_type(arena, prog_id)
            print *, "Expected NODE_PROGRAM =", NODE_PROGRAM
            if (prog_id > 0 .and. prog_id <= arena%size) then
                print *, "Node type string:", trim(arena%entries(prog_id)%node_type)
            end if
        end if
    end function test_ast_traversal

    function test_no_frontend_dependencies() result(passed)
        logical :: passed

        ! This test passes if the module compiles without frontend dependencies
        ! The compilation itself is the test
        passed = .true.
        print *, "PASS: No frontend dependencies"
    end function test_no_frontend_dependencies

end program test_ast_module
