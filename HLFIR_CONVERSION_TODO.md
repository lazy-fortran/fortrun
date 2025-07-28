# HLFIR Conversion TODO List

## Critical Issues Found in mlir_backend.f90

### 1. Function Declarations
- **Line 359, 380, 392**: `func.func` should be `fir.global` for functions when emit_hlfir is true
- **Line 566, 569, 607**: `func.func` declarations should use HLFIR function declarations

### 2. Constants
- **Line 386, 413, 476, 506**: `arith.constant` should be replaced with FIR equivalents
  - Integer constants: Use `fir.constant` or appropriate FIR operations
  - For exit codes: Should use FIR integer constants

### 3. Memory Operations  
- **Line 780**: `memref.alloca() : memref<!llvm.ptr<memref<...>>>` - WRONG!
  - Should use `fir.alloca` for stack allocations
  - Should use `!fir.ptr` or `!fir.ref` types, not `!llvm.ptr`
- **Line 784**: `memref.alloca() : memref<1x!llvm.ptr<...>>` - WRONG!
  - Should use HLFIR allocation with proper FIR types
- **Line 888, 917, 951**: `memref.store` and `memref.copy` - WRONG!
  - Should use `hlfir.assign` for assignments
  - Should use `fir.store` for low-level stores
- **Line 1010**: `memref.extract_aligned_pointer_as_index` - WRONG!
  - Should use HLFIR pointer operations

### 4. Control Flow
- **Multiple locations**: `cf.cond_br`, `cf.br` should be replaced with `fir.if` and structured control flow

### 5. LLVM Operations (when emit_hlfir is true)
- **Line 183**: `llvm.func @printf` - Should declare using FIR runtime functions
- **Line 383, 410, 472, 503**: `llvm.mlir.constant` - Should use `fir.constant`
- **Line 384, 411, 473, 504**: `llvm.return` - Should use proper returns
- **Line 997**: `llvm.mlir.null` - Should use FIR null pointer representation
- **Line 1004**: `llvm.load` - Should use `fir.load`
- **Line 1021**: `llvm.store` - Should use `fir.store`

### 6. Type Issues
- **Line 717**: `!llvm.ptr<i8>` - Should be `!fir.ref<!fir.char<1,?>>` for strings
- **Multiple**: All `!llvm.ptr` types should be replaced with appropriate `!fir.ref` or `!fir.ptr` types

### 7. Loop Constructs
- Uses of `scf.for`, `scf.while` should be replaced with `fir.do_loop` when emit_hlfir is true

### 8. Standard Dialect Usage
- Any remaining `std.` operations should be converted to FIR equivalents

## Specific Functions to Review

1. `generate_mlir_declaration` - Uses memref operations extensively
2. `generate_mlir_assignment` - Uses memref.store instead of hlfir.assign
3. `generate_mlir_pointer_assignment` - Uses LLVM operations
4. `generate_mlir_allocate` - Uses standard MLIR allocation
5. `generate_mlir_do_loop` - Check for proper fir.do_loop usage
6. `generate_mlir_if_statement` - Uses cf.cond_br instead of fir.if
7. `generate_mlir_literal` - Uses arith.constant for non-strings

## Pattern to Follow

When `backend%emit_hlfir` is true:
- Replace `arith.*` with `fir.*` operations
- Replace `memref.*` with `hlfir.*` or `fir.*` operations  
- Replace `cf.*` with structured FIR control flow
- Replace `scf.*` with `fir.do_loop` and similar
- Replace `func.func` with appropriate HLFIR declarations
- Replace all `!llvm.ptr` with `!fir.ref` or `!fir.ptr`
- Replace `llvm.*` operations with FIR equivalents

## Priority Areas

1. **Variable declarations** - Currently using memref.alloca
2. **Assignments** - Currently using memref.store
3. **Control flow** - Currently using cf.* operations
4. **Function definitions** - Currently using func.func
5. **Type system** - Currently mixing LLVM and standard types with FIR