# Test-Driven Development Backlog: MLIR Backend Implementation

## 🚨 IMMEDIATE MANDATORY TASK: COMPLETE HLFIR MIGRATION 🚨

### THIS MUST BE COMPLETED BEFORE ANY OTHER WORK PROCEEDS

**CRITICAL ARCHITECTURAL CHANGE**: All MLIR backend code MUST target HLFIR (High-Level Fortran IR) instead of FIR. This is NOT optional.

### STRICT MIGRATION REQUIREMENTS:

1. **DELETE ALL FIR-BASED CODE** - No obsolete code is allowed to exist
   - Find and remove ALL direct FIR references in the codebase
   - Replace with HLFIR equivalents immediately
   - NO backup copies, NO commented-out FIR code, NO "legacy" directories

2. **CODE CHANGES REQUIRED**:
   - `fir.alloca` → `hlfir.declare`
   - `fir.call` → Use appropriate HLFIR operations
   - Direct FIR types → `!hlfir.expr` types for expressions
   - Array operations → `hlfir.elemental` blocks
   - Assignments → `hlfir.assign`

3. **DOCUMENTATION UPDATES** (COMPLETED ✓):
   - BACKLOG.md - Updated with HLFIR requirements
   - CLAUDE.md - Updated backend selection for HLFIR
   - doc/design/MLIR.md - Pipeline now uses HLFIR → FIR → LLVM

4. **CODEBASE AUDIT FINDINGS**:
   - `/src/backend/mlir/mlir_backend.f90` - Contains FIR references that MUST be migrated
   - Lines 825, 1280, 1336, 1338 - Direct FIR usage to be replaced

### WHY HLFIR IS MANDATORY:
- HLFIR is the modern standard in Flang/MLIR ecosystem (2024-2025)
- Better optimization opportunities with high-level semantics preserved
- Simplified expression handling with `!hlfir.expr` types
- Enhanced array operation support via `hlfir.elemental`
- Required for future Enzyme AD integration at the right abstraction level

### MIGRATION VERIFICATION:
After migration, NO file should contain:
- Direct `fir.` operations (except after HLFIR→FIR lowering)
- FIR type constructors in initial code generation
- Legacy FIR-based test cases

## Status: BLOCKED - HLFIR MIGRATION REQUIRED

No further development can proceed until the HLFIR migration is complete.

---

## Pending Work After HLFIR Migration

### Epic 1: Complete Core Infrastructure

#### Story 1.1: Complete CLI --compile Command Implementation
**Priority**: Critical
**Status**: PARTIALLY COMPLETE

**Remaining Work**:
- [ ] Produce actual .o or executable output (currently only generates MLIR text)
- [ ] Integrate with system linker for executable generation
- [ ] Add proper error handling for compilation failures

#### Story 1.2: Complete Pipeline Orchestration
**Priority**: Critical
**Status**: MOSTLY COMPLETE

**Remaining Work**:
- [ ] All existing tests must pass without modification after HLFIR migration
- [ ] Verify backend selection logic works with HLFIR pipeline

### Epic 2: Complete MLIR Backend Foundation

#### Story 2.1: Complete HLFIR Module Generation
**Priority**: Critical
**Status**: REQUIRES HLFIR MIGRATION

**Work Required**:
- [ ] Migrate from basic FIR function emission to HLFIR
- [ ] Add MLIR syntax validation with `mlir-opt --verify-each`
- [ ] Implement round-trip testing (text → bytecode → text)

#### Story 2.2: Complete AST Node Mapping to HLFIR
**Priority**: Critical
**Status**: REQUIRES HLFIR MIGRATION

**Work Required**:
- [ ] Migrate all AST node types to HLFIR constructs
- [ ] Replace `fir.alloca` with `hlfir.declare`
- [ ] Update function calls to use HLFIR operations

#### Story 2.3: Complete Type System Integration
**Priority**: High
**Status**: REQUIRES HLFIR MIGRATION

**Work Required**:
- [ ] Map Fortran types to HLFIR types
- [ ] Use `!hlfir.expr` type for array expressions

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
**Status**: PARTIALLY COMPLETE (WITH MAJOR ISSUES)

**Current Problems**:
- Module definitions only generate comments, not real MLIR modules
- Use statements only generate comments, no symbol resolution
- No public/private visibility implementation
- No proper module procedure scoping
- No generic interfaces

**Required Fixes**:
1. [ ] Implement proper MLIR module/namespace generation with symbol tables
2. [ ] Add real symbol resolution and import mechanisms for use statements
3. [ ] Implement public/private visibility with proper MLIR symbol visibility attributes
4. [ ] Add proper module procedure scoping and qualified name resolution
5. [ ] Implement generic interfaces with MLIR function overloading
6. [ ] Add module dependency tracking and proper compilation order
7. [ ] Implement module file generation and separate compilation support

#### Story 4.2: Complete I/O Runtime Integration
**Priority**: High
**Status**: IMPROVED BUT INCOMPLETE

**Remaining Work**:
- [ ] Implement actual runtime library with proper symbol definitions
- [ ] Add support for iostat, err, end specifiers in I/O statements
- [ ] Implement format descriptor runtime parsing logic
- [ ] Add support for more I/O statement options (advance, rec, etc.)

#### Story 4.3: Complete Complex Number Support
**Priority**: Medium
**Status**: MOSTLY COMPLETE (3/5 tests passing)

**Remaining Work**:
- [ ] Fix complex variable SSA value generation
- [ ] Improve complex arithmetic detection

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

## Success Criteria

- [ ] NO FIR references in initial code generation (only HLFIR)
- [ ] All Fortran 95 standard features supported
- [ ] Pass Fortran compiler validation suite
- [ ] Performance comparable to traditional compilers
- [ ] Clean HLFIR → FIR → LLVM pipeline
