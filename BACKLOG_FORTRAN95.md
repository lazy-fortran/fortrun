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

#### Story 6.1: Array Support ✓ (Partially Complete)
- **Test**: Array declarations, literals, and operations ✓
- **Implement**:
  - array_literal_node generation (pending)
  - Array type mapping to MLIR memref ✓
  - Array indexing (call_or_subscript_node) ✓
  - Array slicing (pending - AST factory support needed)
  - Array intrinsics (size, shape, etc.) (pending)

#### Story 6.2: Subroutines and Functions ✓ (Partially Complete)
- **Test**: Subroutine definitions and calls with arguments ✓
- **Implement**:
  - subroutine_def_node generation ✓
  - subroutine_call_node generation ✓  
  - function_def_node generation ✓
  - Parameter passing (pending)
  - Function calls (needs investigation)
  - Intent attributes (in, out, inout) (pending)
  - Optional parameters (pending)
  - Function result variables (pending)

#### Story 6.3: I/O Operations ✓ (Complete)
- **Test**: Print, write, read statements ✓
- **Implement**:
  - print_statement_node with proper formatting ✓
  - write_statement_node ✓
  - read_statement_node ✓
  - Format descriptors ✓
  - File I/O runtime calls ✓

#### Story 6.4: Module System
- **Test**: Module definition, use statements
- **Implement**:
  - module_node generation
  - use_statement_node
  - Public/private visibility
  - Module procedures
  - Generic interfaces

### Epic 7: Control Flow

#### Story 7.1: Advanced Loops
- **Test**: Do while, do concurrent, forall
- **Implement**:
  - do_while_node
  - Exit and cycle statements
  - Named do loops
  - Forall constructs

#### Story 7.2: Select Case
- **Test**: Select case with various selectors
- **Implement**:
  - select_case_node
  - Case ranges
  - Default case
  - Character and logical selectors

#### Story 7.3: Where Constructs
- **Test**: Where and elsewhere blocks
- **Implement**:
  - where_construct_node
  - Masked array operations
  - Elsewhere clauses

### Epic 8: Type System

#### Story 8.1: Derived Types
- **Test**: Type definitions and usage
- **Implement**:
  - derived_type_node
  - Component access
  - Type constructors
  - Nested types

#### Story 8.2: Character Strings
- **Test**: Character declarations and operations
- **Implement**:
  - Character type mapping
  - String concatenation
  - Substring operations
  - Character intrinsics

#### Story 8.3: Complex Numbers
- **Test**: Complex arithmetic
- **Implement**:
  - Complex type mapping
  - Complex operations
  - Complex intrinsics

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

## Implementation Strategy

1. **Prioritize by frequency of use**:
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
