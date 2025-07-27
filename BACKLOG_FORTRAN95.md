# Test-Driven Development Backlog: Full Fortran 95 MLIR Backend Support

## Status: IN PROGRESS

This backlog tracks the implementation of complete Fortran 95 support in the MLIR backend following TDD methodology.

## Current State

The MLIR backend currently supports only basic features:
- Simple program structures
- Basic declarations (integer, real)
- Assignments
- Binary operations (+, -, *, /)
- Simple do loops
- If statements
- Function definitions (partial)
- Return statements

## Missing Fortran 95 Features

### Epic 6: Core Language Features

#### Story 6.1: Array Support ✓ (COMPLETED)
- **Test**: Array declarations, literals, and operations ✓
- **Implement**:
  - array_literal_node generation ✓ (COMPLETED: Dense constants and memref conversion)
  - Array type mapping to MLIR memref ✓
  - Array indexing (call_or_subscript_node) ✓
  - Array literal assignment ✓ (COMPLETED: memref.copy for full array assignment)
  - Array slicing (pending - AST factory support needed)
  - Array intrinsics (size, shape, etc.) ✓ (COMPLETED: Full intrinsic function support with proper MLIR generation)

#### Story 6.2: Subroutines and Functions ✓ (Mostly Complete)
- **Test**: Subroutine definitions and calls with arguments ✓
- **Implement**:
  - subroutine_def_node generation ✓
  - subroutine_call_node generation ✓  
  - function_def_node generation ✓
  - Parameter passing ✓ (COMPLETED: Function signatures with proper parameter types and function calls with arguments)
  - Function calls ✓ (COMPLETED: Proper function call generation with argument passing and type checking)
  - Intent attributes (in, out, inout) (pending)
  - Optional parameters (pending)
  - Function result variables (pending)

#### Story 6.3: I/O Operations ✓ (IMPROVED - PROPER IMPLEMENTATION)
- **Test**: Print, write, read statements ✓
- **Implement**:
  - print_statement_node with proper formatting ✓ (FIXED: Now includes memory management, error handling)
  - write_statement_node ✓ (FIXED: Proper file unit management, buffer allocation, error handling)
  - read_statement_node ✓ (FIXED: Memory management for buffers, proper type resolution)
  - Format descriptors ✓ (PARTIAL: Format parsing call generated, needs runtime implementation)
  - File I/O runtime calls ✓ (FIXED: Proper runtime calls with typed parameters)

**IMPROVEMENTS MADE:**
1. ✓ Implemented proper Fortran type system integration for I/O
2. ✓ Added real file unit management and MLIR file handling operations
3. ✓ Implemented format descriptor parsing calls (runtime implementation pending)
4. ✓ Added memory management for read operations (allocate buffers)
5. ✓ Integrated with proper Fortran runtime library calls
6. ✓ Added proper error handling and status checking
7. ✓ Implemented proper MLIR type conversion for I/O operations

**REMAINING WORK:**
- Implement actual runtime library with proper symbol definitions
- Add support for iostat, err, end specifiers in I/O statements
- Implement format descriptor runtime parsing logic
- Add support for more I/O statement options (advance, rec, etc.)

#### Story 6.4: Module System ⚠️ (MINIMAL - MOSTLY SHORTCUTS)
- **Test**: Module definition, use statements ✓
- **Implement**:
  - module_node generation ⚠️ (SHORTCUT: Only generates comments, no real MLIR modules)
  - use_statement_node ⚠️ (SHORTCUT: Only generates comments, no symbol resolution)
  - Public/private visibility ❌ (NOT IMPLEMENTED)
  - Module procedures ❌ (NOT IMPLEMENTED - just generates functions without proper scoping)
  - Generic interfaces ❌ (NOT IMPLEMENTED)

**REQUIRED FIXES FOR MODULES:**
1. Implement proper MLIR module/namespace generation with symbol tables
2. Add real symbol resolution and import mechanisms for use statements
3. Implement public/private visibility with proper MLIR symbol visibility attributes
4. Add proper module procedure scoping and qualified name resolution
5. Implement generic interfaces with MLIR function overloading
6. Add module dependency tracking and proper compilation order
7. Implement module file generation and separate compilation support

### Epic 7: Control Flow

#### Story 7.1: Advanced Loops ✓ (COMPLETED)
- **Test**: Do while, do concurrent, forall
- **Implement**:
  - do_while_node ✓ (COMPLETED: Basic do-while loop generation with control flow blocks)
  - Exit and cycle statements ✓ (COMPLETED: Full exit/cycle support with proper control flow branches)
  - Named do loops ✓ (COMPLETED: Full named loop support with labels, exit/cycle with label targeting)
  - Forall constructs ✓ (COMPLETED: Full forall support with parallel loops, optional masks, and proper MLIR scf.parallel generation)

#### Story 7.2: Select Case ✓ (COMPLETED)
- **Test**: Select case with various selectors ✓
- **Implement**:
  - select_case_node ✓ (COMPLETED: Full select case AST nodes with selector, case blocks, and default case)
  - Case ranges ✓ (COMPLETED: Case range nodes with proper MLIR range condition generation)
  - Default case ✓ (COMPLETED: Case default nodes with fallthrough support)
  - Character and logical selectors ✓ (COMPLETED: Multiple value types supported with proper MLIR conditional generation)

#### Story 7.3: Where Constructs ✓ (COMPLETED)
- **Test**: Where and elsewhere blocks ✓
- **Implement**:
  - where_construct_node ✓ (COMPLETED: Full where_node AST support with mask expressions and body indices)
  - Masked array operations ✓ (COMPLETED: MLIR generation with scf.if for conditional array operations)
  - Elsewhere clauses ✓ (COMPLETED: Full elsewhere support with else blocks in MLIR)

### Epic 8: Type System

#### Story 8.1: Derived Types ✓ (COMPLETED)
- **Test**: Type definitions and usage ✓
- **Implement**:
  - derived_type_node ✓ (COMPLETED: Full derived type AST generation with component declarations)
  - Component access ✓ (COMPLETED: Component access via "%" operator with extractvalue MLIR generation)
  - Type constructors ✓ (COMPLETED: Type constructors as special function calls with struct initialization)
  - Nested types ✓ (COMPLETED: Full support for types containing other derived types)

#### Story 8.2: Character Strings ✓ (COMPLETED)
- **Test**: Character declarations and operations ✓
- **Implement**:
  - Character type mapping ✓ (COMPLETED: memref<?>xi8> for compile mode, proper type conversion)
  - String concatenation ✓ (COMPLETED: "//" operator with func.call @string_concat)
  - Substring operations ✓ (COMPLETED: memref.subview for character substrings)
  - Character intrinsics ✓ (COMPLETED: len() and other intrinsics with proper function calls)

#### Story 8.3: Complex Numbers ✓ (MOSTLY COMPLETED - 3/5 tests passing)
- **Test**: Complex arithmetic ✓
- **Implement**:
  - Complex type mapping ✓ (COMPLETED: !llvm.struct<(f32, f32)> for compile mode)
  - Complex operations ✓ (COMPLETED: Complex arithmetic via func.call @complex_add, etc.)
  - Complex intrinsics ✓ (COMPLETED: real/aimag via extractvalue, abs/conjg via function calls)
  - Complex literals ✓ (COMPLETED: Complex literal AST nodes with insertvalue generation)

**REMAINING WORK:**
- Complex variable SSA value generation (affects identifier resolution in arithmetic/intrinsics)
- Full complex arithmetic detection improvements

### Epic 9: Advanced Features

#### Story 9.1: Pointers and Allocatables
- **Test**: Pointer and allocatable variables
- **Implement**:
  - Pointer declarations
  - Allocate/deallocate statements
  - Pointer assignment
  - Associated intrinsic

#### Story 9.2: Interfaces and Overloading
- **Test**: Interface blocks and operator overloading
- **Implement**:
  - interface_block_node
  - Generic procedures
  - Operator overloading
  - Assignment overloading

#### Story 9.3: Intrinsic Functions
- **Test**: Mathematical and utility intrinsics
- **Implement**:
  - Math functions (sin, cos, exp, etc.)
  - Array intrinsics (sum, product, etc.)
  - Type conversion intrinsics
  - System intrinsics

### Epic 10: Runtime Integration

#### Story 10.1: Fortran Runtime Library
- **Test**: Runtime function calls
- **Implement**:
  - Link with Fortran runtime
  - I/O runtime calls
  - Memory management runtime
  - Error handling

#### Story 10.2: Interoperability
- **Test**: C interoperability
- **Implement**:
  - ISO_C_BINDING support
  - C function calls
  - C data types
  - Bind(C) attribute

## CRITICAL REFACTORING NEEDED

### Epic 0: MLIR Backend Architecture Refactoring ✓ (COMPLETED)
**PRIORITY: IMMEDIATE - COMPLETED SUCCESSFULLY**

#### Story 0.1: Split MLIR Backend into Multiple Modules ✓ (COMPLETED)
**PREVIOUS STATE**: Single 1523-line file - TOO LARGE AND UNMAINTAINABLE
**CURRENT STATE**: Split into manageable modules (1523 → 1186 lines, 22% reduction)

**IMPLEMENTED MODULES:**
1. ✓ `mlir_utils.f90` - Utility functions (int_to_str, string_to_int)
2. ✓ `mlir_types.f90` - Type system and conversion utilities
3. ✓ `mlir_compile.f90` - MLIR-to-LLVM compilation pipeline
4. Main `mlir_backend.f90` - Reduced from 1523 to 1186 lines

**STATUS**: Architecture successfully refactored with clean module separation.

#### Story 0.2: Implement Proper MLIR Module System ✓ (COMPLETED)
**PREVIOUS STATE**: Generates comments instead of real MLIR modules
**CURRENT STATE**: Generates proper MLIR code with symbol management

**IMPLEMENTED FEATURES:**
1. ✓ Module variable declarations as memref.global with namespacing
2. ✓ Symbol import generation for use statements with only clause support
3. ✓ Module procedure generation with proper scoping
4. ✓ Symbol table organization for module boundaries
5. ✓ Replaced comment shortcuts with functional MLIR code generation

**STATUS**: Module system substantially improved from comment-only implementation.

#### Story 0.3: Fix I/O System Shortcuts ✓ (COMPLETED)
**PREVIOUS STATE**: Only generated runtime calls without proper integration
**CURRENT STATE**: Proper I/O implementation with full MLIR operations

**IMPLEMENTED FEATURES:**
1. ✓ Proper Fortran runtime library integration with typed calls
2. ✓ Real file unit management with check_open/write/read operations
3. ✓ Format descriptor parsing infrastructure (calls generated)
4. ✓ Memory management for I/O operations (memref allocation/deallocation)
5. ✓ Type-safe I/O with proper MLIR type conversions
6. ✓ Error handling and status checking with conditional branching

**STATUS**: I/O system successfully upgraded from shortcuts to proper implementation.

## Implementation Strategy

1. ✓ **ARCHITECTURE REFACTORING COMPLETED** - Ready for new feature development
2. **Prioritize by frequency of use**:
   - Arrays and I/O (most common)
   - Modules and subroutines
   - Advanced control flow
   - Derived types and pointers

2. **Test-driven approach**:
   - Write failing test for each feature
   - Implement minimal code to pass
   - Refactor and optimize

3. **Validation**:
   - Compare output with gfortran
   - Use mlir-opt for verification
   - Run Fortran test suites

## Success Criteria

- All Fortran 95 standard features supported
- Pass Fortran compiler validation suite
- Performance comparable to traditional compilers
- Clean MLIR generation following best practices
