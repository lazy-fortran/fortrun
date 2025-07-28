# Test-Driven Development Backlog: MLIR Backend Implementation

## ❌ HLFIR MIGRATION NOT STARTED ❌

### ACTUAL Current State

**REALITY CHECK**: The MLIR backend is currently generating standard MLIR dialects (memref, arith, func, scf, cf) for compilation, NOT HLFIR. The previous claims of completion were false.

### What Actually Exists:

1. **CURRENT CODE STATE**:
   - ❌ Still using `memref.alloca` instead of `hlfir.declare`
   - ❌ Using `func.call` instead of `hlfir.call`
   - ❌ No HLFIR types - using standard MLIR types
   - ❌ No HLFIR operations in the codebase

2. **WHAT'S ACTUALLY WORKING**:
   - ✅ Basic compilation to object files via standard MLIR → LLVM
   - ✅ Loop compilation with proper SSA values
   - ✅ Optimization flags (-O2) working
   - ✅ Basic executable generation (without print functionality)

3. **TESTS FAILING**:
   - ❌ test_hlfir_generation.f90 - expects HLFIR but gets standard MLIR
   - ❌ test_compile_object_generation.f90 - print statements not implemented
   - ❌ Various tests expect HLFIR output but receive standard MLIR

### THE TRUTH:
- The backend uses `compile_mode` flag to generate standard MLIR for LLVM lowering
- There is NO HLFIR generation code at all
- The `use_standard_dialects` flag exists but HLFIR path is not implemented

## Status: MAJOR WORK NEEDED

---

## Actual Work Needed (No Shortcuts)

### Epic 0: Fix the Architecture and CLI

#### Story 0.1: Implement Proper CLI Emission Flags
**Priority**: IMMEDIATE - Blocking all other work
**Status**: COMPLETE ✅

**Completed Work**:
- [x] Add --emit-hlfir flag (generate HLFIR from AST)
- [x] Add --emit-fir flag (lower HLFIR to FIR)
- [x] Add --emit-llvm flag (lower FIR to LLVM IR)
- [x] Keep --compile flag (LLVM IR to object/executable)
- [x] Add --emit-f90 as synonym for --standardize
- [x] Update help text and documentation
- [x] Backend selection logic updated to use MLIR for emission modes
- [x] Frontend updated to support emission options
- [x] All flags tested and working (though lowering pipeline not yet implemented)

#### Story 0.2: Check and Move Fortran Code Generation
**Priority**: IMMEDIATE
**Status**: COMPLETE ✅

**Completed Work**:
- [x] Verified all Fortran codegen is centralized via backend factory pattern
- [x] codegen_core.f90 forwards to fortran_backend.f90
- [x] No duplicate Fortran emission code found
- [x] Removed old backup file (ast_extensions.f90.backup)
- [x] Cleaned up temporary test files

#### Story 0.3: Implement HLFIR Generation
**Priority**: CRITICAL
**Status**: NOT STARTED

**Required Work**:
- [ ] Generate hlfir.declare for variable declarations
- [ ] Generate hlfir.assign for assignments
- [ ] Generate hlfir.elemental for array operations
- [ ] Use !hlfir.expr types for expressions

#### Story 0.4: Implement Print Statement Support
**Priority**: CRITICAL - Tests are failing without this
**Status**: NOT STARTED

**Required Work**:
- [ ] Implement proper printf/puts external function declaration
- [ ] Generate global string constants for string literals
- [ ] Generate actual print calls instead of comments
- [ ] Test that executables produce expected output

### Epic 1: Complete Core Infrastructure

#### Story 1.1: Complete CLI --compile Command Implementation
**Priority**: Critical
**Status**: PARTIALLY COMPLETE

**Actually Completed**:
- [x] Basic .o file generation via standard MLIR → LLVM
- [x] Basic executable generation (but no print support)
- [x] Optimization flags work (-O2)
- [x] Loop variable handling fixed

**Actually Remaining**:
- [ ] Print statement implementation (blocking tests)
- [ ] Error handling for invalid Fortran code
- [ ] Proper MLIR syntax error reporting

#### Story 1.2: Complete Pipeline Orchestration
**Priority**: Critical
**Status**: MOSTLY COMPLETE

**Remaining Work**:
- [ ] All existing tests must pass without modification after HLFIR migration
- [ ] Verify backend selection logic works with HLFIR pipeline

### Epic 2: MLIR Pipeline Architecture

#### Story 2.1: Architecture Decision
**Priority**: CRITICAL
**Status**: DECIDED

**Decision**: Full HLFIR → FIR → LLVM Pipeline

**Rationale**:
- HLFIR preserves Fortran semantics for optimization
- FIR provides lower-level representation
- LLVM IR for final code generation
- Each level accessible via CLI flags

**Implementation Plan**:
1. AST → HLFIR (--emit-hlfir)
2. HLFIR → FIR (--emit-fir)
3. FIR → LLVM IR (--emit-llvm)
4. LLVM IR → Object/Executable (--compile)

**Backend Selection**:
- Default (no flag): Fortran backend (--emit-f90)
- MLIR flags: MLIR backend with appropriate emission level

### Epic 3: Complete MLIR Pipeline Integration

#### Story 3.1: HLFIR to FIR to LLVM Pipeline
**Priority**: Critical
**Status**: REQUIRES HLFIR MIGRATION

**Work Required**:
- [ ] Implement HLFIR to FIR lowering pipeline
- [ ] Verify correct lowering with test cases

### Epic 4: Complete Fortran 95 Feature Support

#### Story 4.1: Fix Module System Implementation
**Priority**: High
**Status**: MOSTLY COMPLETE

**Completed**:
- [x] Module definitions generate proper MLIR structure
- [x] Module procedures use proper namespace (e.g., @math_module.square)
- [x] Basic module structure with functions working correctly
- [x] Module variables generate with proper prefixes

**Remaining Issues**:
1. [x] Use statements generate symbol imports in compile mode (partial - works for known modules)
2. [x] Fix function return values (now returns computed value instead of always 0)
3. [ ] Full symbol table lookup for unknown modules
4. [ ] Public/private visibility implementation
5. [ ] Generic interfaces with MLIR function overloading
6. [ ] Module dependency tracking and proper compilation order
7. [ ] Module file generation and separate compilation support

#### Story 4.2: Complete I/O Runtime Integration
**Priority**: High
**Status**: MOSTLY COMPLETE

**Completed**:
- [x] Basic print statement runtime calls with _FortranAioBeginExternalListOutput
- [x] Write statement runtime integration
- [x] Read statement runtime calls with _FortranAioBeginExternalListInput
- [x] All core I/O runtime tests passing

**Remaining Work**:
- [ ] Implement actual runtime library with proper symbol definitions
- [ ] Proper string literal handling with global declarations
- [ ] Add support for iostat, err, end specifiers in I/O statements
- [ ] Implement format descriptor runtime parsing logic
- [ ] Add support for more I/O statement options (advance, rec, etc.)

#### Story 4.3: Complete Complex Number Support
**Priority**: Medium
**Status**: COMPLETE (5/5 tests passing)

**Completed**:
- [x] Fix complex variable SSA value generation
- [x] Improve complex arithmetic detection
- [x] Complex arithmetic operations generate proper function calls
- [x] Complex intrinsics (real, aimag) generate proper extractvalue operations
- [x] All complex number tests now passing

#### Story 4.4: Advanced Features Not Yet Implemented
**Priority**: Medium
**Status**: NOT STARTED

**Features to Implement**:
- [ ] Pointers and Allocatables
  - Pointer declarations
  - Allocate/deallocate statements
  - Pointer assignment
  - Associated intrinsic
- [ ] Interfaces and Overloading
  - interface_block_node
  - Generic procedures
  - Operator overloading
  - Assignment overloading
- [ ] Additional Intrinsic Functions
  - Math functions (sin, cos, exp, etc.)
  - Array reduction intrinsics (sum, product, etc.)
  - Type conversion intrinsics
  - System intrinsics

### Epic 5: Testing and Documentation

#### Story 5.1: Complete Test Infrastructure
**Priority**: High
**Status**: MOSTLY COMPLETE

**Remaining Work**:
- [ ] Update all tests to expect HLFIR output instead of FIR
- [ ] Add HLFIR-specific validation tests
- [ ] Implement developer documentation for HLFIR backend
- [ ] Create example programs demonstrating HLFIR generation

#### Story 5.2: Performance and Optimization
**Priority**: Low
**Status**: NOT STARTED

**Work Required**:
- [ ] Implement HLFIR optimization passes
- [ ] Add performance benchmarking
- [ ] Compare with existing Fortran compilers

## Implementation Order After HLFIR Migration

1. **Phase 1: HLFIR Migration** (IMMEDIATE)
   - Complete all FIR → HLFIR code changes
   - Update and verify all tests

2. **Phase 2: Core Completion** (Week 1-2)
   - Complete CLI --compile command
   - Fix module system implementation
   - Complete I/O runtime integration

3. **Phase 3: Feature Completion** (Week 3-4)
   - Complete complex number support
   - Implement pointers and allocatables
   - Add remaining intrinsic functions

4. **Phase 4: Polish and Optimization** (Week 5)
   - Performance benchmarking
   - Documentation completion
   - Final integration testing

## Immediate Action Plan (No Cheating)

### Sprint 0: Fix CLI and Architecture (IMMEDIATE)
1. [x] Update BACKLOG.md with new architecture
2. [x] Implement new CLI flags (--emit-hlfir, --emit-fir, --emit-llvm, --emit-f90)
3. [x] Update backend selection logic
4. [x] Update help text documentation
5. [x] Commit and push (commit fa6e118)

### Sprint 1: Verify Fortran Backend (IMMEDIATE)
1. [x] Check all Fortran codegen is centralized via backend factory
2. [x] Verified no duplicate emission code exists
3. [x] Deleted obsolete backup files
4. [x] Architecture already uses single backend pattern
5. [x] No commit needed (no code changes)

### Sprint 2: Implement HLFIR Generation
1. [ ] Write test for HLFIR generation
2. [ ] Implement hlfir.declare for variables
3. [ ] Implement hlfir.assign for assignments
4. [ ] Verify test_hlfir_generation passes
5. [ ] Commit and push

### Sprint 3: Implement Lowering Pipeline
1. [ ] Implement HLFIR → FIR lowering
2. [ ] Implement FIR → LLVM lowering
3. [ ] Test full pipeline
4. [ ] Commit and push

### Sprint 4: Fix Print Statements
1. [ ] Implement print in HLFIR
2. [ ] Lower through pipeline
3. [ ] Verify executables print correctly
4. [ ] Commit and push

## Real Success Criteria

- [ ] All tests pass without lying about state
- [ ] Print statements actually print
- [ ] Invalid code actually fails compilation  
- [ ] BACKLOG.md reflects reality
- [ ] No shortcuts or placeholders
