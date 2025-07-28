! MLIR Intrinsic Functions Module
! This module contains all intrinsic function handlers for MLIR code generation
module mlir_intrinsics
    use ast_core
    use ast_core, only: LITERAL_INTEGER, LITERAL_REAL, LITERAL_STRING, LITERAL_COMPLEX
    use string_utils, only: int_to_str, string_to_int
    use mlir_hlfir_helpers
    use mlir_backend_types
    implicit none

    private
    public :: is_array_intrinsic_function, generate_mlir_array_intrinsic
    public :: generate_size_intrinsic, generate_shape_intrinsic
    public :: generate_lbound_intrinsic, generate_ubound_intrinsic
    public :: generate_sum_intrinsic, generate_product_intrinsic
    public :: generate_maxval_intrinsic, generate_minval_intrinsic
    public :: is_complex_intrinsic_function, generate_mlir_complex_intrinsic
    public :: is_pointer_intrinsic_function, generate_mlir_pointer_intrinsic

contains

    ! Check if function name is an array intrinsic
    function is_array_intrinsic_function(func_name) result(is_intrinsic)
        character(len=*), intent(in) :: func_name
        logical :: is_intrinsic

        select case (trim(func_name))
      case ("size", "shape", "lbound", "ubound", "sum", "product", "maxval", "minval", &
              "count", "any", "all", "transpose", "reshape", "pack", "unpack")
            is_intrinsic = .true.
        case default
            is_intrinsic = .false.
        end select
    end function is_array_intrinsic_function

    ! Generate MLIR for array intrinsic functions
   function generate_mlir_array_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, array_arg

        mlir = ""            ! HLFIR: Use transformational intrinsic operations
            result_ssa = backend%next_ssa_value()
            backend%last_ssa_value = result_ssa
            select case (trim(node%name))
            case ("size")
                ! Get array argument
                if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
                    array_arg = generate_mlir_expression(backend, arena, node%arg_indices(1), indent_str)
                    mlir = mlir//array_arg
                    mlir = mlir//indent_str//result_ssa//" = hlfir.size "//backend%last_ssa_value// &
                           " : (!hlfir.expr<?xi32>) -> !hlfir.expr<i32>"//new_line('a')
                end if
            case ("sum")
                if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
                    array_arg = generate_mlir_expression(backend, arena, node%arg_indices(1), indent_str)
                    mlir = mlir//array_arg
                    mlir = mlir//indent_str//result_ssa//" = hlfir.sum "//backend%last_ssa_value// &
                           " : (!hlfir.expr<?xi32>) -> !hlfir.expr<i32>"//new_line('a')
                end if
            case ("maxval")
                if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
                    array_arg = generate_mlir_expression(backend, arena, node%arg_indices(1), indent_str)
                    mlir = mlir//array_arg
                    mlir = mlir//indent_str//result_ssa//" = hlfir.maxval "//backend%last_ssa_value// &
                           " : (!hlfir.expr<?xi32>) -> !hlfir.expr<i32>"//new_line('a')
                end if
            case ("minval")
                if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
                    array_arg = generate_mlir_expression(backend, arena, node%arg_indices(1), indent_str)
                    mlir = mlir//array_arg
                    mlir = mlir//indent_str//result_ssa//" = hlfir.minval "//backend%last_ssa_value// &
                           " : (!hlfir.expr<?xi32>) -> !hlfir.expr<i32>"//new_line('a')
                end if
            case ("transpose")
                if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
                    array_arg = generate_mlir_expression(backend, arena, node%arg_indices(1), indent_str)
                    mlir = mlir//array_arg
                    mlir = mlir//indent_str//result_ssa//" = hlfir.transpose "//backend%last_ssa_value// &
                           " : (!hlfir.expr<?x?xi32>) -> !hlfir.expr<?x?xi32>"//new_line('a')
                end if
            case default
                ! Fall back to low-level implementation
                mlir = generate_size_intrinsic(backend, arena, node, indent_str)
            end select
    end function generate_mlir_array_intrinsic

    ! Generate MLIR for size intrinsic
    function generate_size_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, array_ref, dim_ssa
        integer :: i

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            ! Get array argument
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"

                if (size(node%arg_indices) > 1) then
                    ! size(array, dim) - specific dimension
                    select type (dim_node => arena%entries(node%arg_indices(2))%node)
                    type is (literal_node)
                        mlir = mlir//generate_hlfir_constant_code(backend%next_ssa_value(), &
                               int_to_str(string_to_int(trim(dim_node%value)) - 1), "index", indent_str)
                        dim_ssa = backend%last_ssa_value

                        mlir = mlir//indent_str//result_ssa//" = memref.dim "//array_ref//", "//dim_ssa//" : memref<?xi32>"// &
                               new_line('a')
                    end select
                else
                    ! size(array) - total size
                    ! For simplicity, assume 1D array - would need proper rank handling
                    mlir = mlir//generate_hlfir_constant_code(backend%next_ssa_value(), "0", "index", indent_str)
                    dim_ssa = backend%last_ssa_value
                    mlir = mlir//indent_str//result_ssa//" = memref.dim "//array_ref//", "//dim_ssa//" : memref<?xi32>"// &
                           new_line('a')
                end if
            end select
        else
            ! No arguments - error
            ! Generate HLFIR constant for error case
            mlir = generate_hlfir_constant_code(backend%next_ssa_value(), "0", "i32", indent_str)
            mlir = mlir//indent_str//"// Error: size() requires array argument"//new_line('a')
        end if
    end function generate_size_intrinsic

    ! Generate MLIR for shape intrinsic
    function generate_shape_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, array_ref

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"
                mlir = mlir//indent_str//result_ssa//" = shape.shape_of "//array_ref//" : memref<?xi32> -> tensor<?xindex>"// &
                       new_line('a')
            end select
        else
            mlir = indent_str//result_ssa//" = arith.constant 0 : i32 // Error: shape() requires array argument"//new_line('a')
        end if
    end function generate_shape_intrinsic

    ! Generate MLIR for lbound intrinsic
    function generate_lbound_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        ! Fortran arrays are 1-based by default - use HLFIR constant
        mlir = mlir//generate_hlfir_constant_code(backend%next_ssa_value(), "1", "i32", indent_str)
    end function generate_lbound_intrinsic

    ! Generate MLIR for ubound intrinsic
    function generate_ubound_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, array_ref, dim_ssa

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"

                if (size(node%arg_indices) > 1) then
                    ! ubound(array, dim)
                    select type (dim_node => arena%entries(node%arg_indices(2))%node)
                    type is (literal_node)
                        backend%ssa_counter = backend%ssa_counter + 1
                        dim_ssa = "%"//int_to_str(backend%ssa_counter)
                        mlir = mlir//indent_str//dim_ssa//" = arith.constant "
                        mlir = mlir//int_to_str(string_to_int(trim(dim_node%value)) - 1)//" : index"//new_line('a')

                        mlir = mlir//indent_str//result_ssa//" = memref.dim "//array_ref//", "//dim_ssa//" : memref<?xi32>"// &
                               new_line('a')
                    end select
                else
                    ! ubound(array) for 1D
                    backend%ssa_counter = backend%ssa_counter + 1
                    dim_ssa = "%"//int_to_str(backend%ssa_counter)
          mlir = mlir//indent_str//dim_ssa//" = arith.constant 0 : index"//new_line('a')
                    mlir = mlir//indent_str//result_ssa//" = memref.dim "//array_ref//", "//dim_ssa//" : memref<?xi32>"// &
                           new_line('a')
                end if
            end select
        else
            mlir = indent_str//result_ssa//" = arith.constant 0 : i32 // Error: ubound() requires array argument"//new_line('a')
        end if
    end function generate_ubound_intrinsic

    ! Generate MLIR for sum intrinsic
    function generate_sum_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, array_ref, zero_ssa, c0_ssa, c1_ssa
        character(len=:), allocatable :: size_ssa, loop_var, elem_ssa, acc_ssa, load_ssa, add_ssa

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"

                ! Initialize accumulator to zero using HLFIR constant
                mlir = mlir//generate_hlfir_constant_code(backend%next_ssa_value(), "0", "i32", indent_str)
                zero_ssa = backend%last_ssa_value

                ! Get array size using HLFIR constant
                mlir = mlir//generate_hlfir_constant_code(backend%next_ssa_value(), "0", "index", indent_str)
                c0_ssa = backend%last_ssa_value

                backend%ssa_counter = backend%ssa_counter + 1
                size_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//size_ssa//" = memref.dim "//array_ref//", "//c0_ssa//" : memref<?xi32>"//new_line('a')

                mlir = mlir//generate_hlfir_constant_code(backend%next_ssa_value(), "1", "index", indent_str)
                c1_ssa = backend%last_ssa_value

                ! HLFIR: Use hlfir.elemental for sum reduction
                backend%ssa_counter = backend%ssa_counter + 1
                acc_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//acc_ssa//" = hlfir.elemental (%iv) = "//c0_ssa//" to "//size_ssa//" step "//c1_ssa//" : !hlfir.expr<?xi32> {"//new_line('a')
                mlir = mlir//indent_str//"  %elem = hlfir.apply "//backend%last_ssa_value//" indices %iv : (!hlfir.expr<?xi32>, index) -> i32"//new_line('a')
                mlir = mlir//indent_str//"  fir.result %elem : i32"//new_line('a')
                mlir = mlir//indent_str//"}"//new_line('a')
                ! Use hlfir.sum for the reduction
                backend%ssa_counter = backend%ssa_counter + 1
                mlir = mlir//indent_str//"%"//int_to_str(backend%ssa_counter)//" = hlfir.sum "//acc_ssa//" : (!hlfir.expr<?xi32>) -> !hlfir.expr<i32>"//new_line('a')

                ! Loop body
                backend%ssa_counter = backend%ssa_counter + 1
                loop_var = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"^bb0("//loop_var//" : index, "//result_ssa//" : i32):"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                elem_ssa = "%"//int_to_str(backend%ssa_counter)
                ! HLFIR: Use HLFIR load pattern
                mlir = mlir//generate_hlfir_load_code(backend%next_ssa_value(), backend%next_ssa_value(), array_ref, loop_var, "i32", indent_str//"  ")
                elem_ssa = backend%last_ssa_value

                backend%ssa_counter = backend%ssa_counter + 1
                add_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"  "//add_ssa//" = arith.addi "//result_ssa//", "//elem_ssa//" : i32"//new_line('a')

               mlir = mlir//indent_str//"  scf.yield "//add_ssa//" : i32"//new_line('a')
                mlir = mlir//indent_str//"}"//new_line('a')

                backend%last_ssa_value = acc_ssa
            end select
        else
            mlir = indent_str//result_ssa//" = arith.constant 0 : i32 // Error: sum() requires array argument"//new_line('a')
        end if
    end function generate_sum_intrinsic

    ! Generate MLIR for product intrinsic
    function generate_product_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: result_ssa, array_ref, one_ssa, c0_ssa, c1_ssa
        character(len=:), allocatable :: size_ssa, loop_var, elem_ssa, acc_ssa, mul_ssa

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"

                ! Initialize accumulator to one using HLFIR constant
                mlir = mlir//generate_hlfir_constant_code(backend%next_ssa_value(), "1", "i32", indent_str)
                one_ssa = backend%last_ssa_value

                ! Get array size using HLFIR constant
                mlir = mlir//generate_hlfir_constant_code(backend%next_ssa_value(), "0", "index", indent_str)
                c0_ssa = backend%last_ssa_value

                backend%ssa_counter = backend%ssa_counter + 1
                size_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//size_ssa//" = memref.dim "//array_ref//", "//c0_ssa//" : memref<?xi32>"//new_line('a')

                mlir = mlir//generate_hlfir_constant_code(backend%next_ssa_value(), "1", "index", indent_str)
                c1_ssa = backend%last_ssa_value

                ! HLFIR: Use hlfir.elemental for product reduction
                backend%ssa_counter = backend%ssa_counter + 1
                acc_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//acc_ssa//" = hlfir.elemental (%iv) = "//c0_ssa//" to "//size_ssa//" step "//c1_ssa//" : !hlfir.expr<?xi32> {"//new_line('a')
                mlir = mlir//indent_str//"  %elem = hlfir.apply "//backend%last_ssa_value//" indices %iv : (!hlfir.expr<?xi32>, index) -> i32"//new_line('a')
                mlir = mlir//indent_str//"  fir.result %elem : i32"//new_line('a')
                mlir = mlir//indent_str//"}"//new_line('a')
                ! Use hlfir.product for the reduction (if available, otherwise manual reduction)
                backend%ssa_counter = backend%ssa_counter + 1
                mlir = mlir//indent_str//"%"//int_to_str(backend%ssa_counter)//" = hlfir.product "//acc_ssa//" : (!hlfir.expr<?xi32>) -> !hlfir.expr<i32>"//new_line('a')

                ! Loop body
                backend%ssa_counter = backend%ssa_counter + 1
                loop_var = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"^bb0("//loop_var//" : index, "//result_ssa//" : i32):"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                elem_ssa = "%"//int_to_str(backend%ssa_counter)
                ! HLFIR: Use HLFIR load pattern
                mlir = mlir//generate_hlfir_load_code(backend%next_ssa_value(), backend%next_ssa_value(), array_ref, loop_var, "i32", indent_str//"  ")
                elem_ssa = backend%last_ssa_value

                backend%ssa_counter = backend%ssa_counter + 1
                mul_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"  "//mul_ssa//" = arith.muli "//result_ssa//", "//elem_ssa//" : i32"//new_line('a')

               mlir = mlir//indent_str//"  scf.yield "//mul_ssa//" : i32"//new_line('a')
                mlir = mlir//indent_str//"}"//new_line('a')

                backend%last_ssa_value = acc_ssa
            end select
        else
            mlir = indent_str//result_ssa//" = arith.constant 1 : i32 // Error: product() requires array argument"//new_line('a')
        end if
    end function generate_product_intrinsic

    ! Generate MLIR for maxval intrinsic
    function generate_maxval_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
  character(len=:), allocatable :: result_ssa, array_ref, first_elem_ssa, c0_ssa, c1_ssa
        character(len=:), allocatable :: size_ssa, loop_var, elem_ssa, acc_ssa, max_ssa

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"

                ! Initialize with first element
                backend%ssa_counter = backend%ssa_counter + 1
                c0_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//c0_ssa//" = arith.constant 0 : index"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                first_elem_ssa = "%"//int_to_str(backend%ssa_counter)
                ! HLFIR: Use HLFIR load pattern
                mlir = mlir//generate_hlfir_load_code(backend%next_ssa_value(), backend%next_ssa_value(), array_ref, c0_ssa, "i32", indent_str)
                first_elem_ssa = backend%last_ssa_value

                ! Get array size
                backend%ssa_counter = backend%ssa_counter + 1
                size_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//size_ssa//" = memref.dim "//array_ref//", "//c0_ssa//" : memref<?xi32>"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                c1_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//c1_ssa//" = arith.constant 1 : index"//new_line('a')

                ! Generate loop starting from index 1
                backend%ssa_counter = backend%ssa_counter + 1
                acc_ssa = "%"//int_to_str(backend%ssa_counter)
                ! HLFIR: Use hlfir.maxval for maximum value reduction
                mlir = mlir//indent_str//acc_ssa//" = hlfir.maxval "//backend%last_ssa_value//" : (!hlfir.expr<?xi32>) -> !hlfir.expr<i32>"//new_line('a')

                ! Loop body
                backend%ssa_counter = backend%ssa_counter + 1
                loop_var = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"^bb0("//loop_var//" : index, "//result_ssa//" : i32):"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                elem_ssa = "%"//int_to_str(backend%ssa_counter)
                ! HLFIR: Use HLFIR load pattern
                mlir = mlir//generate_hlfir_load_code(backend%next_ssa_value(), backend%next_ssa_value(), array_ref, loop_var, "i32", indent_str//"  ")
                elem_ssa = backend%last_ssa_value

                backend%ssa_counter = backend%ssa_counter + 1
                max_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"  "//max_ssa//" = arith.maxsi "//result_ssa//", "//elem_ssa//" : i32"//new_line('a')

               mlir = mlir//indent_str//"  scf.yield "//max_ssa//" : i32"//new_line('a')
                mlir = mlir//indent_str//"}"//new_line('a')

                backend%last_ssa_value = acc_ssa
            end select
        else
            mlir = indent_str//result_ssa//" = arith.constant 0 : i32 // Error: maxval() requires array argument"//new_line('a')
        end if
    end function generate_maxval_intrinsic

    ! Generate MLIR for minval intrinsic
    function generate_minval_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
  character(len=:), allocatable :: result_ssa, array_ref, first_elem_ssa, c0_ssa, c1_ssa
        character(len=:), allocatable :: size_ssa, loop_var, elem_ssa, acc_ssa, min_ssa

        mlir = ""
        backend%ssa_counter = backend%ssa_counter + 1
        result_ssa = "%"//int_to_str(backend%ssa_counter)
        backend%last_ssa_value = result_ssa

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            select type (arg_node => arena%entries(node%arg_indices(1))%node)
            type is (identifier_node)
                array_ref = "%"//trim(arg_node%name)//"_ptr"

                ! Initialize with first element
                backend%ssa_counter = backend%ssa_counter + 1
                c0_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//c0_ssa//" = arith.constant 0 : index"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                first_elem_ssa = "%"//int_to_str(backend%ssa_counter)
                ! HLFIR: Use HLFIR load pattern
                mlir = mlir//generate_hlfir_load_code(backend%next_ssa_value(), backend%next_ssa_value(), array_ref, c0_ssa, "i32", indent_str)
                first_elem_ssa = backend%last_ssa_value

                ! Get array size
                backend%ssa_counter = backend%ssa_counter + 1
                size_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//size_ssa//" = memref.dim "//array_ref//", "//c0_ssa//" : memref<?xi32>"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                c1_ssa = "%"//int_to_str(backend%ssa_counter)
           mlir = mlir//indent_str//c1_ssa//" = arith.constant 1 : index"//new_line('a')

                ! Generate loop starting from index 1
                backend%ssa_counter = backend%ssa_counter + 1
                acc_ssa = "%"//int_to_str(backend%ssa_counter)
                ! HLFIR: Use hlfir.maxval for maximum value reduction
                mlir = mlir//indent_str//acc_ssa//" = hlfir.maxval "//backend%last_ssa_value//" : (!hlfir.expr<?xi32>) -> !hlfir.expr<i32>"//new_line('a')

                ! Loop body
                backend%ssa_counter = backend%ssa_counter + 1
                loop_var = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"^bb0("//loop_var//" : index, "//result_ssa//" : i32):"//new_line('a')

                backend%ssa_counter = backend%ssa_counter + 1
                elem_ssa = "%"//int_to_str(backend%ssa_counter)
                ! HLFIR: Use HLFIR load pattern
                mlir = mlir//generate_hlfir_load_code(backend%next_ssa_value(), backend%next_ssa_value(), array_ref, loop_var, "i32", indent_str//"  ")
                elem_ssa = backend%last_ssa_value

                backend%ssa_counter = backend%ssa_counter + 1
                min_ssa = "%"//int_to_str(backend%ssa_counter)
                mlir = mlir//indent_str//"  "//min_ssa//" = arith.minsi "//result_ssa//", "//elem_ssa//" : i32"//new_line('a')

               mlir = mlir//indent_str//"  scf.yield "//min_ssa//" : i32"//new_line('a')
                mlir = mlir//indent_str//"}"//new_line('a')

                backend%last_ssa_value = acc_ssa
            end select
        else
            mlir = indent_str//result_ssa//" = arith.constant 0 : i32 // Error: minval() requires array argument"//new_line('a')
        end if
    end function generate_minval_intrinsic

    ! Check if function name is a complex intrinsic
    function is_complex_intrinsic_function(func_name) result(is_intrinsic)
        character(len=*), intent(in) :: func_name
        logical :: is_intrinsic

        select case (trim(func_name))
        case ("real", "aimag", "abs", "conjg")
            is_intrinsic = .true.
        case default
            is_intrinsic = .false.
        end select
    end function is_complex_intrinsic_function

    ! Generate MLIR for complex intrinsic functions
 function generate_mlir_complex_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: arg_mlir, arg_ssa, result_ssa

        mlir = ""

        if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
            ! Generate argument
    arg_mlir = generate_mlir_expression(backend, arena, node%arg_indices(1), indent_str)
            mlir = mlir//arg_mlir
            arg_ssa = backend%last_ssa_value

            result_ssa = backend%next_ssa_value()
            backend%last_ssa_value = result_ssa

            select case (trim(node%name))
            case ("real")
                ! Extract real part using extractvalue
                mlir = mlir//indent_str//result_ssa//" = llvm.extractvalue "//arg_ssa//"[0] : !llvm.struct<(f32, f32)>"// &
                        "  ! real("//arg_ssa//")"//new_line('a')
            case ("aimag")
                ! Extract imaginary part using extractvalue
                mlir = mlir//indent_str//result_ssa//" = llvm.extractvalue "//arg_ssa//"[1] : !llvm.struct<(f32, f32)>"// &
                        "  ! aimag("//arg_ssa//")"//new_line('a')
            case ("abs")
                ! Complex absolute value: sqrt(real^2 + imag^2)
  mlir = mlir//indent_str//result_ssa//" = func.call @complex_abs("//arg_ssa//") : "// &
                       "(!llvm.struct<(f32, f32)>) -> f32"//new_line('a')
            case ("conjg")
                ! Complex conjugate: (real, -imag)
mlir = mlir//indent_str//result_ssa//" = func.call @complex_conjg("//arg_ssa//") : "// &
                 "(!llvm.struct<(f32, f32)>) -> !llvm.struct<(f32, f32)>"//new_line('a')
            case default
                mlir = mlir//indent_str//"// Unknown complex intrinsic: "//trim(node%name)//new_line('a')
            end select
        end if
    end function generate_mlir_complex_intrinsic

    ! Check if function name is a pointer intrinsic
    function is_pointer_intrinsic_function(func_name) result(is_intrinsic)
        character(len=*), intent(in) :: func_name
        logical :: is_intrinsic

        select case (trim(func_name))
        case ("associated", "null")
            is_intrinsic = .true.
        case default
            is_intrinsic = .false.
        end select
    end function is_pointer_intrinsic_function

    ! Generate MLIR for pointer intrinsic functions
 function generate_mlir_pointer_intrinsic(backend, arena, node, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        type(call_or_subscript_node), intent(in) :: node
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: arg_mlir, arg_ssa, result_ssa
        character(len=:), allocatable :: target_mlir, target_ssa
        character(len=:), allocatable :: ptr_memref, ptr_load_ssa

        mlir = ""

        select case (trim(node%name))
        case ("associated")
            if (allocated(node%arg_indices) .and. size(node%arg_indices) > 0) then
                ! Generate first argument (pointer)
    arg_mlir = generate_mlir_expression(backend, arena, node%arg_indices(1), indent_str)
                mlir = mlir//arg_mlir
                arg_ssa = backend%last_ssa_value

                ! Get pointer memref
                if (allocated(arena%entries(node%arg_indices(1))%node)) then
                    select type (ptr_node => arena%entries(node%arg_indices(1))%node)
                    type is (identifier_node)
                        ptr_memref = backend%get_symbol_memref(trim(ptr_node%name))
                    end select
                end if

                result_ssa = backend%next_ssa_value()

                if (size(node%arg_indices) == 1) then
                    ! associated(ptr) - check if pointer is not null
                    if (len_trim(ptr_memref) > 0) then
                        ! Load pointer value
                        ptr_load_ssa = backend%next_ssa_value()
                        mlir = mlir//indent_str//ptr_load_ssa//" = memref.load "//ptr_memref// &
                               "[%c0] : memref<1x!llvm.ptr<i32>>"//new_line('a')

                        ! Create null pointer for comparison
                        result_ssa = backend%next_ssa_value()
mlir = mlir//indent_str//result_ssa//" = llvm.mlir.null : !llvm.ptr<i32>"//new_line('a')

                        ! Compare with null
                        backend%last_ssa_value = backend%next_ssa_value()
                        mlir = mlir//indent_str//backend%last_ssa_value//" = llvm.icmp ""ne"" "//ptr_load_ssa//", "// &
                               result_ssa//" : !llvm.ptr<i32>"//new_line('a')
                    else
                        ! Fallback: assume not null
            mlir = mlir//indent_str//result_ssa//" = arith.constant true"//new_line('a')
                        backend%last_ssa_value = result_ssa
                    end if
                else
                    ! associated(ptr, target) - check if pointer points to target
 target_mlir = generate_mlir_expression(backend, arena, node%arg_indices(2), indent_str)
                    mlir = mlir//target_mlir
                    target_ssa = backend%last_ssa_value

                    if (len_trim(ptr_memref) > 0) then
                        ! Load pointer value
                        ptr_load_ssa = backend%next_ssa_value()
                        mlir = mlir//indent_str//ptr_load_ssa//" = memref.load "//ptr_memref// &
                               "[%c0] : memref<1x!llvm.ptr<i32>>"//new_line('a')

                        ! Extract target address
                        result_ssa = backend%next_ssa_value()
                        if (allocated(arena%entries(node%arg_indices(2))%node)) then
                    select type (target_node => arena%entries(node%arg_indices(2))%node)
                            type is (identifier_node)
                                ! Get target memref and extract its address
                                block
                                    character(len=:), allocatable :: target_memref
                       target_memref = backend%get_symbol_memref(trim(target_node%name))
                                    if (len_trim(target_memref) > 0) then
                                        mlir = mlir//indent_str//result_ssa//" = memref.extract_aligned_pointer_as_index "// &
                                               target_memref//" : memref<1xi32> -> index"//new_line('a')
                                    else
mlir = mlir//indent_str//result_ssa//" = llvm.mlir.null : !llvm.ptr<i32>"//new_line('a')
                                    end if
                                end block
                            end select
                        end if

                        ! Compare pointer with target address
                        backend%last_ssa_value = backend%next_ssa_value()
                        mlir = mlir//indent_str//backend%last_ssa_value//" = llvm.icmp ""eq"" "//ptr_load_ssa//", "// &
                               result_ssa//" : !llvm.ptr<i32>"//new_line('a')
                    else
                        ! Fallback: assume false
           mlir = mlir//indent_str//result_ssa//" = arith.constant false"//new_line('a')
                        backend%last_ssa_value = result_ssa
                    end if
                end if
            else
                ! No arguments - generate false
                result_ssa = backend%next_ssa_value()
                mlir = indent_str//result_ssa//" = arith.constant false"//new_line('a')
                backend%last_ssa_value = result_ssa
            end if

        case ("null")
            ! Generate null pointer constant
            result_ssa = backend%next_ssa_value()
      mlir = indent_str//result_ssa//" = llvm.mlir.null : !llvm.ptr<i32>"//new_line('a')
            backend%last_ssa_value = result_ssa

        case default
            ! Unknown pointer intrinsic
            result_ssa = backend%next_ssa_value()
            mlir = indent_str//result_ssa//" = arith.constant false"//new_line('a')
            backend%last_ssa_value = result_ssa
        end select
    end function generate_mlir_pointer_intrinsic

    ! Forward declaration placeholder for generate_mlir_expression
    function generate_mlir_expression(backend, arena, node_index, indent_str) result(mlir)
        class(mlir_backend_t), intent(inout) :: backend
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: node_index
        character(len=*), intent(in) :: indent_str
        character(len=:), allocatable :: mlir
        
        ! This should be implemented in the main backend or as an interface
        mlir = "! generate_mlir_expression placeholder"//new_line('a')
    end function generate_mlir_expression

end module mlir_intrinsics