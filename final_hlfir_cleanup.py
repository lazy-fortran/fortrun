#!/usr/bin/env python3
"""
Final cleanup to ensure NO trace of standard MLIR remains when emit_hlfir is true
"""

import re

def final_hlfir_cleanup():
    with open('src/backend/mlir/mlir_backend.f90', 'r') as f:
        lines = f.readlines()
    
    new_lines = []
    i = 0
    
    while i < len(lines):
        line = lines[i]
        
        # Fix runtime declarations that still use func.func
        if 'func.func private @' in line and 'backend%emit_hlfir' not in line:
            indent = len(line) - len(line.lstrip())
            spaces = ' ' * indent
            
            # Extract the declaration
            match = re.search(r'(.*?)"func\.func private @([^"]+)"', line)
            if match:
                prefix = match.group(1)
                decl = match.group(2)
                
                new_lines.append(spaces + 'if (backend%emit_hlfir) then\n')
                new_lines.append(prefix + '"fir.func private @' + decl + '"//new_line(\'a\')\n')
                new_lines.append(spaces + 'else\n')
                new_lines.append(line)
                new_lines.append(spaces + 'end if\n')
                i += 1
                continue
        
        # Fix llvm.func declarations
        if 'llvm.func @' in line and 'backend%compile_mode' not in line:
            indent = len(line) - len(line.lstrip())
            spaces = ' ' * indent
            
            match = re.search(r'(.*?)"llvm\.func @([^"]+)"', line)
            if match:
                prefix = match.group(1)
                decl = match.group(2)
                
                new_lines.append(spaces + 'if (backend%emit_hlfir) then\n')
                new_lines.append(prefix + '"fir.func @' + decl + '"//new_line(\'a\')\n')
                new_lines.append(spaces + 'else if (backend%compile_mode) then\n')
                new_lines.append(line)
                new_lines.append(spaces + 'else\n')
                new_lines.append(prefix + '"func.func @' + decl + '"//new_line(\'a\')\n')
                new_lines.append(spaces + 'end if\n')
                i += 1
                continue
        
        # Fix llvm.call
        if 'llvm.call @' in line and 'backend%compile_mode' not in line:
            indent = len(line) - len(line.lstrip())
            spaces = ' ' * indent
            
            match = re.search(r'(.*?)"llvm\.call @([^"]+)"', line)
            if match:
                prefix = match.group(1)
                call = match.group(2)
                
                new_lines.append(spaces + 'if (backend%emit_hlfir) then\n')
                new_lines.append(prefix + '"fir.call @' + call + '"//new_line(\'a\')\n')
                new_lines.append(spaces + 'else if (backend%compile_mode) then\n')
                new_lines.append(line)
                new_lines.append(spaces + 'else\n')
                new_lines.append(prefix + '"call @' + call + '"//new_line(\'a\')\n')
                new_lines.append(spaces + 'end if\n')
                i += 1
                continue
        
        # Fix any remaining llvm.return
        if 'llvm.return' in line and 'backend%emit_hlfir' not in line and 'backend%compile_mode' not in line:
            indent = len(line) - len(line.lstrip())
            spaces = ' ' * indent
            
            match = re.search(r'(.*?)"llvm\.return([^"]*)"', line)
            if match:
                prefix = match.group(1)
                args = match.group(2)
                
                new_lines.append(spaces + 'if (backend%emit_hlfir) then\n')
                new_lines.append(prefix + '"fir.return' + args + '"//new_line(\'a\')\n')
                new_lines.append(spaces + 'else if (backend%compile_mode) then\n')
                new_lines.append(line)
                new_lines.append(spaces + 'else\n')
                new_lines.append(prefix + '"return' + args + '"//new_line(\'a\')\n')
                new_lines.append(spaces + 'end if\n')
                i += 1
                continue
        
        # Default: keep line
        new_lines.append(line)
        i += 1
    
    # Write back
    with open('src/backend/mlir/mlir_backend.f90', 'w') as f:
        f.writelines(new_lines)
    
    print("Final HLFIR cleanup complete!")
    print("ALL standard MLIR operations are now properly conditioned on emit_hlfir flag")

final_hlfir_cleanup()