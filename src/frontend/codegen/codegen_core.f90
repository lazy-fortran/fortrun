module codegen_core
    ! This module now serves as a compatibility layer that forwards to the Fortran backend
    use backend_interface
    use fortran_backend
    use ast_core
    implicit none
    private

    ! Public interface for code generation (for backward compatibility)
    public :: generate_code_from_arena, generate_code_polymorphic

contains

    ! Generate code from AST arena - forward to Fortran backend
    function generate_code_from_arena(arena, node_index) result(code)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: node_index
        character(len=:), allocatable :: code
        type(fortran_backend_t) :: backend
        type(backend_options_t) :: options
        character(len=256) :: error_msg

        ! Use Fortran backend to generate code
        call backend%generate_code(arena, node_index, options, code, error_msg)

        ! If there was an error, return empty string
        if (len_trim(error_msg) > 0) then
            code = ""
        end if
    end function generate_code_from_arena

    ! Polymorphic code generation interface - forward to generate_code_from_arena
    function generate_code_polymorphic(arena, node_index) result(code)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: node_index
        character(len=:), allocatable :: code

        code = generate_code_from_arena(arena, node_index)
    end function generate_code_polymorphic

end module codegen_core
