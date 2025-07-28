#!/usr/bin/env python3
"""
Targeted fix for critical HLFIR replacements
"""

def add_hlfir_conditionals():
    # Read the file
    with open('src/backend/mlir/mlir_backend.f90', 'r') as f:
        lines = f.readlines()
    
    # Track if we made changes
    modified = False
    new_lines = []
    i = 0
    
    while i < len(lines):
        line = lines[i]
        
        # Fix 1: arith.constant -> fir.constant
        if 'arith.constant' in line and 'backend%emit_hlfir' not in line:
            # Check if it's in the generate_mlir_literal function
            if 'generate_mlir_literal' in ''.join(lines[max(0,i-20):i]):
                # This is in literal generation - needs conditional
                indent = len(line) - len(line.lstrip())
                spaces = ' ' * indent
                
                # Insert conditional
                new_lines.append(spaces + 'if (backend%emit_hlfir) then\n')
                # Modified line with fir.constant
                new_lines.append(line.replace('arith.constant', 'fir.constant'))
                new_lines.append(spaces + 'else\n')
                # Original line
                new_lines.append(line)
                new_lines.append(spaces + 'end if\n')
                modified = True
                i += 1
                continue
        
        # Fix 2: Fix the duplicate pointer declaration issue
        if 'memref.alloca() : memref<!' in line and line.count('new_line') > 1:
            # This line was duplicated, fix it
            parts = line.split('new_line')
            if len(parts) > 2:
                line = parts[0] + 'new_line' + parts[1] + '\n'
                modified = True
        
        # Fix 3: Replace llvm.mlir.null with fir.zero when emit_hlfir
        if 'llvm.mlir.null' in line and 'backend%emit_hlfir' not in line:
            indent = len(line) - len(line.lstrip())
            spaces = ' ' * indent
            
            new_lines.append(spaces + 'if (backend%emit_hlfir) then\n')
            # Use fir.zero for null pointers in HLFIR
            new_lines.append(line.replace('llvm.mlir.null : !llvm.ptr', 'fir.zero : !fir.ptr'))
            new_lines.append(spaces + 'else\n')
            new_lines.append(line)
            new_lines.append(spaces + 'end if\n')
            modified = True
            i += 1
            continue
        
        # Fix 4: do_loop generation should use fir.do_loop when emit_hlfir
        if 'scf.for' in line and 'backend%emit_hlfir' not in line:
            if 'generate_mlir_do_loop' in ''.join(lines[max(0,i-30):i]):
                indent = len(line) - len(line.lstrip())
                spaces = ' ' * indent
                
                new_lines.append(spaces + 'if (backend%emit_hlfir) then\n')
                # Replace scf.for with fir.do_loop
                new_lines.append(line.replace('scf.for', 'fir.do_loop'))
                new_lines.append(spaces + 'else\n')
                new_lines.append(line)
                new_lines.append(spaces + 'end if\n')
                modified = True
                i += 1
                continue
        
        # Default: keep the line
        new_lines.append(line)
        i += 1
    
    if modified:
        # Write back
        with open('src/backend/mlir/mlir_backend.f90', 'w') as f:
            f.writelines(new_lines)
        print("Applied targeted HLFIR fixes")
        return True
    return False

# Apply targeted fixes
if add_hlfir_conditionals():
    print("Successfully added HLFIR conditionals")
else:
    print("No additional changes needed")

# Now let's fix the literal generation specifically
def fix_literal_generation():
    with open('src/backend/mlir/mlir_backend.f90', 'r') as f:
        content = f.read()
    
    # Find and fix the generate_mlir_literal function
    import re
    
    # Pattern to find the literal generation for non-strings
    pattern = r'(case default.*?\n.*?)(mlir = indent_str//ssa_val//" = arith\.constant ".*?//new_line)'
    
    def replacement(match):
        before = match.group(1)
        const_line = match.group(2)
        
        # Extract the parts we need
        parts = re.search(r'(.*?)(ssa_val)//" = arith\.constant "(.*?)" : "(.*?)"//(.*)', const_line)
        if parts:
            prefix = parts.group(1)
            ssa = parts.group(2)
            value = parts.group(3)
            type_str = parts.group(4)
            suffix = parts.group(5)
            
            return before + f'''if (backend%emit_hlfir) then
                mlir = indent_str//{ssa}//" = fir.constant "//trim(node%value)//" : "//mlir_type//{suffix}
            else
                {const_line}
            end if'''
        return match.group(0)
    
    content = re.sub(pattern, replacement, content, flags=re.DOTALL)
    
    with open('src/backend/mlir/mlir_backend.f90', 'w') as f:
        f.write(content)
    
    print("Fixed literal generation")

fix_literal_generation()