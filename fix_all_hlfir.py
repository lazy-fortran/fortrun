#!/usr/bin/env python3
"""
Replace ALL standard MLIR operations with HLFIR equivalents when emit_hlfir is true
"""
import re
import sys

def fix_hlfir_replacements(content):
    """Replace all standard MLIR with HLFIR equivalents"""
    lines = content.split('\n')
    new_lines = []
    
    for line in lines:
        new_line = line
        
        # Skip comments
        if '//' in line:
            comment_start = line.index('//')
            code_part = line[:comment_start]
            comment_part = line[comment_start:]
        else:
            code_part = line
            comment_part = ''
            
        # Replace func.func with conditional HLFIR
        if 'func.func @' in code_part and 'emit_hlfir' not in code_part:
            # Extract the indentation
            indent = len(line) - len(line.lstrip())
            spaces = ' ' * indent
            
            # Check if it's already inside a conditional
            if 'backend%emit_hlfir' not in code_part:
                # Find the function declaration pattern
                func_match = re.search(r'(\s*)(.*?)func\.func @(\w+)\((.*?)\)(\s*->.*?)?\s*\{', code_part)
                if func_match:
                    indent_str = func_match.group(1)
                    prefix = func_match.group(2)
                    func_name = func_match.group(3)
                    args = func_match.group(4)
                    ret_type = func_match.group(5) if func_match.group(5) else ''
                    
                    # Create conditional version
                    new_line = f'{indent_str}if (backend%emit_hlfir) then'
                    new_lines.append(new_line)
                    if ret_type:
                        new_line = f'{indent_str}    mlir = mlir//{prefix}fir.func @{func_name}({args}){ret_type} {{'
                    else:
                        new_line = f'{indent_str}    mlir = mlir//{prefix}fir.func @{func_name}({args}) {{'
                    new_lines.append(new_line)
                    new_line = f'{indent_str}else'
                    new_lines.append(new_line)
                    new_line = f'{indent_str}    mlir = mlir//{prefix}func.func @{func_name}({args}){ret_type} {{'
                    new_lines.append(new_line)
                    new_line = f'{indent_str}end if'
                    continue
        
        # Replace arith.constant with fir.constant when emit_hlfir
        if 'arith.constant' in code_part and 'backend%emit_hlfir' not in code_part:
            # Check if this is in a string concatenation
            const_match = re.search(r'(\s*)(.*?)(%)(\w+)\s*=\s*arith\.constant\s+(.*?)\s*:\s*(.*?)$', code_part)
            if const_match:
                indent_str = const_match.group(1)
                prefix = const_match.group(2)
                percent = const_match.group(3)
                ssa_name = const_match.group(4)
                value = const_match.group(5)
                type_str = const_match.group(6)
                
                # Create conditional version
                new_line = f'{indent_str}if (backend%emit_hlfir) then'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}{percent}{ssa_name} = fir.constant {value} : {type_str}'
                new_lines.append(new_line)
                new_line = f'{indent_str}else'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}{percent}{ssa_name} = arith.constant {value} : {type_str}'
                new_lines.append(new_line)
                new_line = f'{indent_str}end if'
                continue
            
            # Also check for string literal patterns
            str_match = re.search(r'(\s*)(mlir\s*=\s*mlir//.*?)"(.*?)arith\.constant(.*?)"', code_part)
            if str_match:
                indent_str = str_match.group(1)
                prefix = str_match.group(2)
                before = str_match.group(3)
                after = str_match.group(4)
                
                new_line = f'{indent_str}if (backend%emit_hlfir) then'
                new_lines.append(new_line)
                new_line = f'{indent_str}    {prefix}"{before}fir.constant{after}"'
                new_lines.append(new_line)
                new_line = f'{indent_str}else'
                new_lines.append(new_line)
                new_line = f'{indent_str}    {prefix}"{before}arith.constant{after}"'
                new_lines.append(new_line)
                new_line = f'{indent_str}end if'
                continue
        
        # Replace memref.alloca with fir.alloca when emit_hlfir
        if 'memref.alloca' in code_part and 'backend%emit_hlfir' not in code_part:
            alloca_match = re.search(r'(\s*)(.*?)(%)(\w+)\s*=\s*memref\.alloca\(\)\s*:\s*memref<(.*)>$', code_part)
            if alloca_match:
                indent_str = alloca_match.group(1)
                prefix = alloca_match.group(2)
                percent = alloca_match.group(3)
                ssa_name = alloca_match.group(4)
                type_str = alloca_match.group(5)
                
                # Extract base type from memref type
                base_type = type_str
                if 'x' in base_type:
                    # Handle array types like 1xi32
                    parts = base_type.split('x')
                    if len(parts) > 1:
                        base_type = parts[-1]
                
                new_line = f'{indent_str}if (backend%emit_hlfir) then'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}{percent}{ssa_name} = fir.alloca {base_type}'
                new_lines.append(new_line)
                new_line = f'{indent_str}else'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}{percent}{ssa_name} = memref.alloca() : memref<{type_str}>'
                new_lines.append(new_line)
                new_line = f'{indent_str}end if'
                continue
        
        # Replace memref.store with fir.store when emit_hlfir
        if 'memref.store' in code_part and 'backend%emit_hlfir' not in code_part:
            store_match = re.search(r'(\s*)(.*?)memref\.store\s+(.*?),\s*(.*?)\[(.*?)\]\s*:\s*memref<(.*)>$', code_part)
            if store_match:
                indent_str = store_match.group(1)
                prefix = store_match.group(2)
                value = store_match.group(3)
                target = store_match.group(4)
                index = store_match.group(5)
                type_str = store_match.group(6)
                
                # Extract base type
                base_type = type_str
                if 'x' in base_type:
                    parts = base_type.split('x')
                    if len(parts) > 1:
                        base_type = parts[-1]
                
                new_line = f'{indent_str}if (backend%emit_hlfir) then'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}fir.store {value} to {target} : !fir.ref<{base_type}>'
                new_lines.append(new_line)
                new_line = f'{indent_str}else'  
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}memref.store {value}, {target}[{index}] : memref<{type_str}>'
                new_lines.append(new_line)
                new_line = f'{indent_str}end if'
                continue
        
        # Replace llvm.mlir.constant with fir.constant when emit_hlfir
        if 'llvm.mlir.constant' in code_part and 'backend%emit_hlfir' not in code_part:
            llvm_const_match = re.search(r'(\s*)(.*?)(%)(\w+)\s*=\s*llvm\.mlir\.constant\((.*?)\)\s*:\s*(.*)$', code_part)
            if llvm_const_match:
                indent_str = llvm_const_match.group(1)
                prefix = llvm_const_match.group(2)
                percent = llvm_const_match.group(3)
                ssa_name = llvm_const_match.group(4)
                value = llvm_const_match.group(5)
                type_str = llvm_const_match.group(6)
                
                new_line = f'{indent_str}if (backend%emit_hlfir) then'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}{percent}{ssa_name} = fir.constant {value} : {type_str}'
                new_lines.append(new_line)
                new_line = f'{indent_str}else'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}{percent}{ssa_name} = llvm.mlir.constant({value}) : {type_str}'
                new_lines.append(new_line)
                new_line = f'{indent_str}end if'
                continue
        
        # Replace llvm.return with fir.return when emit_hlfir
        if 'llvm.return' in code_part and 'backend%emit_hlfir' not in code_part:
            return_match = re.search(r'(\s*)(.*?)llvm\.return\s*(.*)$', code_part)
            if return_match:
                indent_str = return_match.group(1)
                prefix = return_match.group(2)
                args = return_match.group(3)
                
                new_line = f'{indent_str}if (backend%emit_hlfir) then'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}fir.return {args}'
                new_lines.append(new_line)
                new_line = f'{indent_str}else'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}llvm.return {args}'
                new_lines.append(new_line)
                new_line = f'{indent_str}end if'
                continue
        
        # Replace !llvm.ptr with !fir.ptr when emit_hlfir
        if '!llvm.ptr' in code_part and 'backend%emit_hlfir' not in code_part:
            # This is trickier as it appears in type declarations
            # We need to be careful about context
            ptr_match = re.search(r'(\s*)(.*?)(!llvm\.ptr)(<.*?>)?', code_part)
            if ptr_match and 'string literal' not in comment_part:
                indent_str = ptr_match.group(1)
                before = ptr_match.group(2)
                ptr_type = ptr_match.group(3)
                type_param = ptr_match.group(4) if ptr_match.group(4) else ''
                after = code_part[ptr_match.end():]
                
                # Create a type selection
                new_line = f'{indent_str}if (backend%emit_hlfir) then'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{before}!fir.ptr{type_param}{after}'
                new_lines.append(new_line)
                new_line = f'{indent_str}else'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{before}!llvm.ptr{type_param}{after}'
                new_lines.append(new_line)
                new_line = f'{indent_str}end if'
                continue
        
        # Replace cf.br with fir.br when emit_hlfir  
        if 'cf.br' in code_part and 'backend%emit_hlfir' not in code_part:
            br_match = re.search(r'(\s*)(.*?)cf\.br\s+\^(.*)$', code_part)
            if br_match:
                indent_str = br_match.group(1)
                prefix = br_match.group(2)
                target = br_match.group(3)
                
                new_line = f'{indent_str}if (backend%emit_hlfir) then'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}fir.br ^{target}'
                new_lines.append(new_line)
                new_line = f'{indent_str}else'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}cf.br ^{target}'
                new_lines.append(new_line)
                new_line = f'{indent_str}end if'
                continue
        
        # Replace cf.cond_br with fir.if when emit_hlfir
        if 'cf.cond_br' in code_part and 'backend%emit_hlfir' not in code_part:
            cond_match = re.search(r'(\s*)(.*?)cf\.cond_br\s+(.*?),\s*\^(.*?),\s*\^(.*)$', code_part)
            if cond_match:
                indent_str = cond_match.group(1)
                prefix = cond_match.group(2)
                condition = cond_match.group(3)
                true_label = cond_match.group(4)
                false_label = cond_match.group(5)
                
                new_line = f'{indent_str}if (backend%emit_hlfir) then'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}fir.if {condition} then {{'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//new_line(\'a\')//{prefix}  fir.br ^{true_label}'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//new_line(\'a\')//{prefix}}} else {{'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//new_line(\'a\')//{prefix}  fir.br ^{false_label}'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//new_line(\'a\')//{prefix}}}'
                new_lines.append(new_line)
                new_line = f'{indent_str}else'
                new_lines.append(new_line)
                new_line = f'{indent_str}    mlir = mlir//{prefix}cf.cond_br {condition}, ^{true_label}, ^{false_label}'
                new_lines.append(new_line)
                new_line = f'{indent_str}end if'
                continue
        
        # Default case - keep the line as is
        new_lines.append(new_line + comment_part)
    
    return '\n'.join(new_lines)

# Read the file
with open('src/backend/mlir/mlir_backend.f90', 'r') as f:
    content = f.read()

# Apply fixes
fixed_content = fix_hlfir_replacements(content)

# Write back
with open('src/backend/mlir/mlir_backend.f90', 'w') as f:
    f.write(fixed_content)

print("Replaced ALL standard MLIR operations with HLFIR conditionals")