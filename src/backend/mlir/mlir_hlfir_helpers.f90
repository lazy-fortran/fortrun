! HLFIR Helper Functions Module
! This module contains helper functions for generating HLFIR operations
module mlir_hlfir_helpers
    use mlir_backend_types
    use string_utils, only: int_to_str
    implicit none

    private
    public :: generate_hlfir_constant, generate_hlfir_load, generate_hlfir_string_literal

contains

    ! Helper function to generate HLFIR constant expressions
    function generate_hlfir_constant(backend, value, mlir_type, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        character(len=*), intent(in) :: value, mlir_type, indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: ssa_val

        ssa_val = backend%next_ssa_value()
        mlir = indent_str//ssa_val//" = hlfir.expr { %c = fir.constant "//value// &
               " : "//mlir_type//"; fir.result %c : "//mlir_type//" } : !hlfir.expr<"//mlir_type//">"//new_line('a')
        backend%last_ssa_value = ssa_val
    end function generate_hlfir_constant

    ! Helper function to generate HLFIR designate and load operations
    function generate_hlfir_load(backend, memref_ssa, indices, element_type, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        character(len=*), intent(in) :: memref_ssa, indices, element_type, indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: designate_ssa, load_ssa

        ! Generate hlfir.designate
        designate_ssa = backend%next_ssa_value()
        mlir = indent_str//designate_ssa//" = hlfir.designate "//memref_ssa//"["//indices//"] : (!fir.ref<!fir.array<?x"//element_type//">>, index) -> !fir.ref<"//element_type//">"//new_line('a')
        
        ! Create HLFIR expression from the load
        load_ssa = backend%next_ssa_value()
        mlir = mlir//indent_str//load_ssa//" = hlfir.expr { %val = fir.load "//designate_ssa//" : !fir.ref<"//element_type//">; fir.result %val : "//element_type//" } : !hlfir.expr<"//element_type//">"//new_line('a')
        backend%last_ssa_value = load_ssa
    end function generate_hlfir_load

    ! Helper function to generate HLFIR string literal expressions
    function generate_hlfir_string_literal(backend, string_value, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        character(len=*), intent(in) :: string_value, indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: ssa_val
        integer :: str_len

        str_len = len(string_value)
        ssa_val = backend%next_ssa_value()
        mlir = indent_str//ssa_val//" = hlfir.expr { %s = fir.string_lit """//string_value// &
               """ : !fir.char<1,"//int_to_str(str_len)//">; fir.result %s : !fir.char<1,"//int_to_str(str_len)//"> } : !hlfir.expr<!fir.char<1,"//int_to_str(str_len)//">>"//new_line('a')
        backend%last_ssa_value = ssa_val
    end function generate_hlfir_string_literal

end module mlir_hlfir_helpers