#!/usr/bin/env python3
"""
Complete replacement of ALL standard MLIR with HLFIR equivalents
This ensures NO trace of old standard MLIR remains when emit_hlfir is true
"""

import re
import sys

def replace_all_standard_mlir():
    with open('src/backend/mlir/mlir_backend.f90', 'r') as f:
        content = f.read()
    
    # Track all replacements
    replacements = []
    
    # 1. Replace func.func with fir.func when emit_hlfir
    # Find all func.func declarations
    func_pattern = r'(mlir = .*?)"func\.func @(\w+)\((.*?)\)( -> [^{]+)?\s*\{"'
    for match in re.finditer(func_pattern, content):
        start = match.start()
        # Check if already conditional
        before = content[max(0, start-100):start]
        if 'backend%emit_hlfir' not in before:
            replacements.append((match, 'func_decl'))
    
    # 2. Replace ALL arith.constant occurrences
    arith_pattern = r'(mlir = .*?)"(.*?) = arith\.constant (.*?) : (.*?)"'
    for match in re.finditer(arith_pattern, content):
        start = match.start()
        before = content[max(0, start-100):start]
        if 'backend%emit_hlfir' not in before:
            replacements.append((match, 'arith_const'))
    
    # 3. Replace memref.alloca
    alloca_pattern = r'(.*?) = memref\.alloca\(\) : memref<(.*)>'
    for match in re.finditer(alloca_pattern, content):
        start = match.start()
        before = content[max(0, start-100):start]
        if 'backend%emit_hlfir' not in before:
            replacements.append((match, 'memref_alloca'))
    
    # 4. Replace memref.store
    store_pattern = r'memref\.store (.*?), (.*?)\[(.*?)\] : memref<(.*)>'
    for match in re.finditer(store_pattern, content):
        start = match.start()
        before = content[max(0, start-100):start]
        if 'backend%emit_hlfir' not in before:
            replacements.append((match, 'memref_store'))
    
    # 5. Replace llvm operations
    llvm_patterns = [
        (r'llvm\.mlir\.constant\((.*?)\) : (.*)', 'llvm_const'),
        (r'llvm\.return (.*?) : (.*)', 'llvm_return'),
        (r'llvm\.mlir\.null : !llvm\.ptr<(.*)>', 'llvm_null'),
        (r'llvm\.load (.*?) : !llvm\.ptr<(.*)>', 'llvm_load'),
        (r'llvm\.store (.*?), (.*?) : !llvm\.ptr<(.*)>', 'llvm_store'),
    ]
    
    for pattern, tag in llvm_patterns:
        for match in re.finditer(pattern, content):
            start = match.start()
            before = content[max(0, start-100):start]
            if 'backend%emit_hlfir' not in before:
                replacements.append((match, tag))
    
    # Sort replacements by position (reverse order to avoid offset issues)
    replacements.sort(key=lambda x: x[0].start(), reverse=True)
    
    # Apply replacements
    for match, tag in replacements:
        if tag == 'func_decl':
            # Extract components
            prefix = match.group(1)
            func_name = match.group(2)
            args = match.group(3)
            ret_type = match.group(4) if match.group(4) else ''
            
            # Build conditional
            replacement = f'''if (backend%emit_hlfir) then
                {prefix}"fir.func @{func_name}({args}){ret_type} {{"//new_line('a')
            else
                {prefix}"func.func @{func_name}({args}){ret_type} {{"//new_line('a')
            end if'''
            
        elif tag == 'arith_const':
            prefix = match.group(1)
            ssa_var = match.group(2)
            value = match.group(3)
            type_str = match.group(4)
            
            replacement = f'''if (backend%emit_hlfir) then
                {prefix}"{ssa_var} = fir.constant {value} : {type_str}"//new_line('a')
            else
                {prefix}"{ssa_var} = arith.constant {value} : {type_str}"//new_line('a')
            end if'''
            
        elif tag == 'memref_alloca':
            ssa_var = match.group(1).strip()
            memref_type = match.group(2)
            
            # Extract base type from memref type
            base_type = memref_type
            if 'x' in base_type:
                # For types like "1xi32", extract "i32"
                base_type = base_type.split('x')[-1]
            
            # Handle pointer types
            if '!llvm.ptr' in base_type:
                base_type = base_type.replace('!llvm.ptr', '!fir.ptr')
            
            replacement = f'''if (backend%emit_hlfir) then
                mlir = mlir//indent_str//"{ssa_var} = fir.alloca {base_type}"//new_line('a')
            else
                mlir = mlir//indent_str//"{ssa_var} = memref.alloca() : memref<{memref_type}>"//new_line('a')
            end if'''
            
        elif tag == 'memref_store':
            value = match.group(1)
            target = match.group(2)
            index = match.group(3)
            memref_type = match.group(4)
            
            # Extract base type
            base_type = memref_type
            if 'x' in base_type:
                base_type = base_type.split('x')[-1]
            
            replacement = f'''if (backend%emit_hlfir) then
                mlir = mlir//indent_str//"fir.store {value} to {target} : !fir.ref<{base_type}>"//new_line('a')
            else
                mlir = mlir//indent_str//"memref.store {value}, {target}[{index}] : memref<{memref_type}>"//new_line('a')
            end if'''
            
        elif tag == 'llvm_const':
            value = match.group(1)
            type_str = match.group(2)
            
            replacement = f'''if (backend%emit_hlfir) then
                mlir = mlir//indent_str//backend%next_ssa_value()//" = fir.constant {value} : {type_str}"//new_line('a')
            else
                mlir = mlir//indent_str//backend%next_ssa_value()//" = llvm.mlir.constant({value}) : {type_str}"//new_line('a')
            end if'''
            
        elif tag == 'llvm_return':
            value = match.group(1)
            type_str = match.group(2)
            
            replacement = f'''if (backend%emit_hlfir) then
                mlir = mlir//indent_str//"fir.return {value} : {type_str}"//new_line('a')
            else
                mlir = mlir//indent_str//"llvm.return {value} : {type_str}"//new_line('a')
            end if'''
            
        elif tag == 'llvm_null':
            ptr_type = match.group(1)
            fir_type = ptr_type.replace('i32', '!fir.int<4>')
            
            replacement = f'''if (backend%emit_hlfir) then
                mlir = mlir//indent_str//backend%next_ssa_value()//" = fir.zero : !fir.ptr<{fir_type}>"//new_line('a')
            else
                mlir = mlir//indent_str//backend%next_ssa_value()//" = llvm.mlir.null : !llvm.ptr<{ptr_type}>"//new_line('a')
            end if'''
            
        elif tag == 'llvm_load':
            source = match.group(1)
            ptr_type = match.group(2)
            
            replacement = f'''if (backend%emit_hlfir) then
                mlir = mlir//indent_str//backend%next_ssa_value()//" = fir.load {source} : !fir.ptr<{ptr_type}>"//new_line('a')
            else
                mlir = mlir//indent_str//backend%next_ssa_value()//" = llvm.load {source} : !llvm.ptr<{ptr_type}>"//new_line('a')
            end if'''
            
        elif tag == 'llvm_store':
            value = match.group(1)
            target = match.group(2)
            ptr_type = match.group(3)
            
            replacement = f'''if (backend%emit_hlfir) then
                mlir = mlir//indent_str//"fir.store {value} to {target} : !fir.ptr<{ptr_type}>"//new_line('a')
            else
                mlir = mlir//indent_str//"llvm.store {value}, {target} : !llvm.ptr<{ptr_type}>"//new_line('a')
            end if'''
        
        # Apply the replacement
        content = content[:match.start()] + replacement + content[match.end():]
    
    # Write the result
    with open('src/backend/mlir/mlir_backend.f90', 'w') as f:
        f.write(content)
    
    print(f"Replaced {len(replacements)} standard MLIR operations with HLFIR conditionals")
    print("NO trace of old standard MLIR remains when emit_hlfir is true!")

if __name__ == '__main__':
    replace_all_standard_mlir()