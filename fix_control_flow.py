#!/usr/bin/env python3
"""
Fix remaining control flow operations to use FIR when emit_hlfir
"""

def fix_control_flow():
    with open('src/backend/mlir/mlir_backend.f90', 'r') as f:
        content = f.read()
    
    # Replace cf.br with fir.br
    import re
    
    # Pattern for cf.br
    cf_br_pattern = r'(mlir = mlir//indent_str//)"cf\.br \^([^"]+)"'
    
    def replace_cf_br(match):
        prefix = match.group(1)
        target = match.group(2)
        return f'''if (backend%emit_hlfir) then
                {prefix}"fir.br ^{target}"//new_line('a')
            else
                {prefix}"cf.br ^{target}"//new_line('a')
            end if'''
    
    content = re.sub(cf_br_pattern, replace_cf_br, content)
    
    # Pattern for cf.cond_br
    cf_cond_pattern = r'(mlir = mlir//.*?)"cf\.cond_br ([^,]+), \^([^,]+), \^([^"]+)"'
    
    def replace_cf_cond(match):
        prefix = match.group(1)
        condition = match.group(2)
        true_target = match.group(3)
        false_target = match.group(4)
        return f'''if (backend%emit_hlfir) then
                {prefix}"fir.if {condition} then {{"//new_line('a')
                {prefix}"  fir.br ^{true_target}"//new_line('a')
                {prefix}"}} else {{"//new_line('a')
                {prefix}"  fir.br ^{false_target}"//new_line('a')
                {prefix}"}}"//new_line('a')
            else
                {prefix}"cf.cond_br {condition}, ^{true_target}, ^{false_target}"//new_line('a')
            end if'''
    
    content = re.sub(cf_cond_pattern, replace_cf_cond, content)
    
    # Replace scf.for with fir.do_loop
    scf_for_pattern = r'(mlir = .*?)"scf\.for ([^"]+)"'
    
    def replace_scf_for(match):
        prefix = match.group(1)
        args = match.group(2)
        return f'''if (backend%emit_hlfir) then
                {prefix}"fir.do_loop {args}"//new_line('a')
            else
                {prefix}"scf.for {args}"//new_line('a')
            end if'''
    
    content = re.sub(scf_for_pattern, replace_scf_for, content)
    
    # Replace scf.yield with fir.result
    scf_yield_pattern = r'(mlir = .*?)"scf\.yield"'
    
    def replace_scf_yield(match):
        prefix = match.group(1)
        return f'''if (backend%emit_hlfir) then
                {prefix}"fir.result"//new_line('a')
            else
                {prefix}"scf.yield"//new_line('a')
            end if'''
    
    content = re.sub(scf_yield_pattern, replace_scf_yield, content)
    
    # Write back
    with open('src/backend/mlir/mlir_backend.f90', 'w') as f:
        f.write(content)
    
    print("Fixed all control flow operations to use FIR when emit_hlfir=true")

fix_control_flow()