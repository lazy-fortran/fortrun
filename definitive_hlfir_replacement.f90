! Helper module for HLFIR replacements
module hlfir_helpers
    implicit none
contains
    ! Generate constant based on emit_hlfir flag
    function gen_constant(emit_hlfir, ssa_val, value, type_str) result(mlir)
        logical, intent(in) :: emit_hlfir
        character(len=*), intent(in) :: ssa_val, value, type_str
        character(len=:), allocatable :: mlir
        
        if (emit_hlfir) then
            mlir = ssa_val//" = fir.constant "//value//" : "//type_str
        else
            mlir = ssa_val//" = arith.constant "//value//" : "//type_str
        end if
    end function gen_constant
    
    ! Generate function declaration
    function gen_func_decl(emit_hlfir, compile_mode, func_name, args, ret_type) result(mlir)
        logical, intent(in) :: emit_hlfir, compile_mode
        character(len=*), intent(in) :: func_name, args, ret_type
        character(len=:), allocatable :: mlir
        
        if (emit_hlfir) then
            mlir = "fir.func @"//func_name//"("//args//")"
        else if (compile_mode) then
            mlir = "llvm.func @"//func_name//"("//args//")"
        else
            mlir = "func.func @"//func_name//"("//args//")"
        end if
        
        if (len_trim(ret_type) > 0) then
            mlir = mlir//" -> "//ret_type
        end if
        mlir = mlir//" {"
    end function gen_func_decl
    
    ! Generate return statement
    function gen_return(emit_hlfir, compile_mode, value, type_str) result(mlir)
        logical, intent(in) :: emit_hlfir, compile_mode
        character(len=*), intent(in) :: value, type_str
        character(len=:), allocatable :: mlir
        
        if (emit_hlfir) then
            mlir = "fir.return"
        else if (compile_mode) then
            mlir = "llvm.return"
        else
            mlir = "return"
        end if
        
        if (len_trim(value) > 0) then
            mlir = mlir//" "//value
            if (len_trim(type_str) > 0) then
                mlir = mlir//" : "//type_str
            end if
        end if
    end function gen_return
    
    ! Generate alloca operation
    function gen_alloca(emit_hlfir, ssa_val, type_str) result(mlir)
        logical, intent(in) :: emit_hlfir
        character(len=*), intent(in) :: ssa_val, type_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: base_type
        
        if (emit_hlfir) then
            ! Extract base type from memref type
            base_type = type_str
            if (index(base_type, "x") > 0) then
                base_type = base_type(index(base_type, "x")+1:)
            end if
            ! Replace !llvm.ptr with !fir.ptr
            if (index(base_type, "!llvm.ptr") > 0) then
                base_type = replace_substring(base_type, "!llvm.ptr", "!fir.ptr")
            end if
            mlir = ssa_val//" = fir.alloca "//base_type
        else
            mlir = ssa_val//" = memref.alloca() : memref<"//type_str//">"
        end if
    end function gen_alloca
    
    ! Replace substring
    function replace_substring(str, old_sub, new_sub) result(new_str)
        character(len=*), intent(in) :: str, old_sub, new_sub
        character(len=:), allocatable :: new_str
        integer :: pos
        
        new_str = str
        pos = index(new_str, old_sub)
        if (pos > 0) then
            new_str = new_str(1:pos-1)//new_sub//new_str(pos+len(old_sub):)
        end if
    end function replace_substring
    
    ! Generate store operation
    function gen_store(emit_hlfir, value, target, index_val, type_str) result(mlir)
        logical, intent(in) :: emit_hlfir
        character(len=*), intent(in) :: value, target, index_val, type_str
        character(len=:), allocatable :: mlir
        character(len=:), allocatable :: base_type
        
        if (emit_hlfir) then
            base_type = type_str
            if (index(base_type, "x") > 0) then
                base_type = base_type(index(base_type, "x")+1:)
            end if
            mlir = "fir.store "//value//" to "//target//" : !fir.ref<"//base_type//">"
        else
            mlir = "memref.store "//value//", "//target//"["//index_val//"] : memref<"//type_str//">"
        end if
    end function gen_store
    
    ! Generate pointer type
    function gen_ptr_type(emit_hlfir, base_type) result(ptr_type)
        logical, intent(in) :: emit_hlfir
        character(len=*), intent(in) :: base_type
        character(len=:), allocatable :: ptr_type
        
        if (emit_hlfir) then
            ptr_type = "!fir.ptr<"//base_type//">"
        else
            ptr_type = "!llvm.ptr<"//base_type//">"
        end if
    end function gen_ptr_type
    
    ! Generate null pointer
    function gen_null_ptr(emit_hlfir, ssa_val, ptr_type) result(mlir)
        logical, intent(in) :: emit_hlfir
        character(len=*), intent(in) :: ssa_val, ptr_type
        character(len=:), allocatable :: mlir
        
        if (emit_hlfir) then
            mlir = ssa_val//" = fir.zero : !fir.ptr<"//ptr_type//">"
        else
            mlir = ssa_val//" = llvm.mlir.null : !llvm.ptr<"//ptr_type//">"
        end if
    end function gen_null_ptr
    
    ! Generate branch
    function gen_branch(emit_hlfir, target) result(mlir)
        logical, intent(in) :: emit_hlfir
        character(len=*), intent(in) :: target
        character(len=:), allocatable :: mlir
        
        if (emit_hlfir) then
            mlir = "fir.br ^"//target
        else
            mlir = "cf.br ^"//target
        end if
    end function gen_branch
    
end module hlfir_helpers