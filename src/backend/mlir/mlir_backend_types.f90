! MLIR Backend Types Module
! This module defines the core types used by the MLIR backend
module mlir_backend_types
    use backend_interface
    implicit none

    public :: mlir_backend_t

    type, extends(backend_t) :: mlir_backend_t
        integer :: ssa_counter = 0  ! SSA value counter
        logical :: use_standard_dialects = .false.  ! Use standard MLIR dialects for LLVM lowering
        logical :: enable_ad = .false.  ! Enable automatic differentiation
        logical :: compile_mode = .false.  ! Are we compiling to executable
        logical :: emit_hlfir = .false.  ! Are we emitting HLFIR
        character(len=:), allocatable :: last_ssa_value  ! Track last generated SSA value
        character(len=:), allocatable :: current_module_name  ! Current module being processed
        character(len=:), allocatable :: global_declarations  ! Global string constants
        character(len=:), allocatable :: error_messages  ! Accumulated error messages
        ! Simple symbol table for variable names to memref SSA values
        character(len=64), allocatable :: symbol_names(:)
        character(len=32), allocatable :: symbol_memrefs(:)
        ! Loop context for tracking loop induction variables
        character(len=64) :: current_loop_var = ""  ! Current loop variable name
        character(len=32) :: current_loop_ssa = ""  ! Current loop SSA value
    contains
        procedure :: generate_code => mlir_generate_code
        procedure :: get_name => mlir_get_name
        procedure :: get_version => mlir_get_version
        procedure :: reset_ssa_counter
        procedure :: next_ssa_value
        procedure :: add_symbol
        procedure :: get_symbol_memref
        procedure :: add_error
        procedure :: resolve_module_symbols
    end type mlir_backend_t

    ! Interface for the main generate_code procedure
    abstract interface
        subroutine mlir_generate_code_interface(this, arena, prog_index, options, output, error_msg)
            import :: mlir_backend_t, ast_arena_t, backend_options_t
            class(mlir_backend_t), intent(inout) :: this
            type(ast_arena_t), intent(in) :: arena  
            integer, intent(in) :: prog_index
            type(backend_options_t), intent(in) :: options
            character(len=:), allocatable, intent(out) :: output
            character(len=:), allocatable, intent(out) :: error_msg
        end subroutine mlir_generate_code_interface
    end interface

contains

    function mlir_get_name(this) result(name)
        class(mlir_backend_t), intent(in) :: this
        character(len=:), allocatable :: name
        name = "MLIR"
    end function mlir_get_name

    function mlir_get_version(this) result(version)
        class(mlir_backend_t), intent(in) :: this
        character(len=:), allocatable :: version
        version = "1.0"
    end function mlir_get_version

    function next_ssa_value(this) result(ssa_name)
        class(mlir_backend_t), intent(inout) :: this
        character(len=:), allocatable :: ssa_name

        this%ssa_counter = this%ssa_counter + 1
        ssa_name = "%"//trim(adjustl(int_to_str(this%ssa_counter)))
    end function next_ssa_value

    ! The actual implementation procedures will be defined in separate modules

end module mlir_backend_types