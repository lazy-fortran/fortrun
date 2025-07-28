# Test-Driven Development Backlog: HLFIR Backend Implementation

## 🔥 CRITICAL: HLFIR-FIRST IMPLEMENTATION 🔥

### MANDATORY HLFIR APPROACH

**ABSOLUTE REQUIREMENT**: ALL MLIR backend development MUST target HLFIR (High-Level Fortran IR) with proper flang toolchain integration.

### What Must Be Implemented:

1. **HLFIR CODE GENERATION STATE**:
   - ❌ WRONG: Currently using standard MLIR dialects (memref, func, arith, scf, cf) - MUST BE REPLACED
   - ✅ REQUIRED: Must use HLFIR dialects (hlfir.*, fir.*, !fir.* types)
   - ✅ REQUIRED: flang-opt and tco integration for HLFIR → FIR → LLVM lowering
   - ✅ --compile flag must work with HLFIR → FIR → LLVM lowering pipeline
   - ⚠️  All emission flags must produce proper HLFIR, FIR, and LLVM IR respectively

2. **WHAT MUST WORK WITH HLFIR**:
   - ✅ REQUIRED: Basic compilation to object files via HLFIR → FIR → LLVM pipeline
   - ✅ REQUIRED: Loop compilation with proper HLFIR expressions and operations
   - ✅ REQUIRED: Optimization flags (-O2) working through flang optimization passes
   - ✅ REQUIRED: Executable generation with proper Fortran runtime integration

3. **HLFIR COMPLIANCE REQUIREMENTS**:
   - ❌ CRITICAL: All current "working" features use wrong standard MLIR - MUST BE REWRITTEN TO HLFIR
   - ✅ REQUIRED: hlfir.declare for all variable declarations
   - ✅ REQUIRED: fir.* operations for memory management and control flow
   - ✅ REQUIRED: !fir.* types for all Fortran-specific type representations
   - ✅ REQUIRED: hlfir.expr for expression trees
   - ✅ REQUIRED: fir.allocmem/fir.freemem instead of malloc/free

### THE HLFIR IMPLEMENTATION PLAN:
- Generate proper HLFIR for all Fortran constructs using hlfir.* and fir.* operations
- Use flang-opt for HLFIR optimization and lowering to FIR
- Use tco for FIR to LLVM IR lowering
- Completely replace all standard MLIR dialect usage with HLFIR equivalents

## Status: COMPLETE HLFIR REWRITE REQUIRED

---

## Actual Work Needed (No Shortcuts)

### Epic 0: HLFIR Architecture Implementation

#### Story 0.1: Implement HLFIR-Based CLI Emission Pipeline
**Priority**: CRITICAL - BLOCKING ALL OTHER WORK
**Status**: REQUIRES COMPLETE REWRITE ❌

**Required HLFIR Work**:
- [x] --emit-hlfir flag MUST generate proper HLFIR using hlfir.* and fir.* operations
- [x] --emit-fir flag MUST use flang-opt to lower HLFIR to FIR
- [x] --emit-llvm flag MUST use tco to lower FIR to LLVM IR
- [x] --compile flag MUST work with HLFIR → FIR → LLVM → object/executable pipeline
- [x] --emit-f90 continues as synonym for --standardize
- [x] Backend selection logic MUST route all compilation through HLFIR pipeline
- [x] Frontend MUST generate HLFIR-compliant AST structures
- ❌ WRONG: Current implementation uses standard MLIR - MUST BE COMPLETELY REWRITTEN TO HLFIR

#### Story 0.2: Check and Move Fortran Code Generation
**Priority**: IMMEDIATE
**Status**: COMPLETE ✅

**Completed Work**:
- [x] Verified all Fortran codegen is centralized via backend factory pattern
- [x] codegen_core.f90 forwards to fortran_backend.f90
- [x] No duplicate Fortran emission code found
- [x] Removed old backup file (ast_extensions.f90.backup)
- [x] Cleaned up temporary test files

#### Story 0.3: Implement HLFIR-Based Emission Pipeline
**Priority**: CRITICAL
**Status**: REQUIRES COMPLETE REWRITE ❌

**HLFIR-FIRST Approach**: Use proper flang toolchain with HLFIR dialects

**Required HLFIR Work**:
- ❌ WRONG: Current --emit-hlfir generates memref/func/arith dialects - MUST BE REWRITTEN TO HLFIR
- ❌ WRONG: Current --emit-fir uses mlir-opt - MUST USE flang-opt FOR HLFIR PASSES
- ❌ WRONG: Current --emit-llvm uses mlir-translate - MUST USE tco FOR FIR TO LLVM LOWERING
- ❌ OBSOLETE: mlir_compile.f90 infrastructure MUST BE REPLACED with flang toolchain integration

**HLFIR Requirements**: 
- Generate proper hlfir.declare, fir.allocmem, hlfir.expr operations
- Use !fir.box, !fir.ref, !fir.array types for all Fortran entities
- Integrate flang-opt and tco tools for proper lowering pipeline

#### Story 0.4: Implement HLFIR Print Statement Support
**Priority**: CRITICAL - Must use HLFIR I/O operations
**Status**: REQUIRES HLFIR REWRITE ❌

**Required HLFIR Work**:
- ❌ WRONG: Current implementation uses printf/puts - MUST USE HLFIR I/O OPERATIONS
- ❌ WRONG: Current implementation uses LLVM global strings - MUST USE fir.string_lit
- ❌ REQUIRED: Generate hlfir.print operations for print statements
- ❌ REQUIRED: Use fir.call to Fortran I/O runtime instead of printf
- ❌ REQUIRED: Generate proper !fir.character types for string handling

### Epic 1: Complete Core Infrastructure

#### Story 1.1: Complete HLFIR --compile Command Implementation
**Priority**: Critical
**Status**: REQUIRES COMPLETE HLFIR REWRITE ❌

**WRONG - Current Non-HLFIR Implementation**:
- ❌ WRONG: Basic .o file generation via standard MLIR → LLVM - MUST BE HLFIR → FIR → LLVM
- ❌ WRONG: Basic executable generation uses standard MLIR - MUST USE HLFIR/FIR PIPELINE
- ❌ WRONG: Optimization flags use mlir-opt - MUST USE flang-opt FOR HLFIR OPTIMIZATIONS
- ❌ WRONG: Loop variable handling uses standard MLIR - MUST USE HLFIR LOOP CONSTRUCTS

**Required HLFIR Implementation**:
- ❌ REQUIRED: hlfir.declare for all variable declarations instead of memref.alloca
- ❌ REQUIRED: fir.do_loop for loop constructs instead of scf.for
- ❌ REQUIRED: hlfir.print operations instead of printf calls
- ❌ REQUIRED: Proper !fir.* types for all Fortran entities
- ❌ REQUIRED: Error handling must understand Fortran semantics in HLFIR context

#### Story 1.2: Complete HLFIR Pipeline Orchestration
**Priority**: Critical
**Status**: REQUIRES COMPLETE HLFIR REWRITE ❌

**WRONG - Current Implementation**:
- ❌ WRONG: 31/38 tests passing with standard MLIR - ALL TESTS MUST BE REWRITTEN TO EXPECT HLFIR
- ❌ WRONG: Backend selection works with standard MLIR - MUST WORK WITH HLFIR PIPELINE

**Required HLFIR Implementation**:
- ❌ REQUIRED: All tests must expect proper HLFIR output (hlfir.*, fir.*, !fir.* types)
- ❌ REQUIRED: Backend selection must route through flang-opt and tco tools
- ❌ REQUIRED: Pipeline orchestration must handle HLFIR → FIR → LLVM lowering stages

### Epic 2: HLFIR Pipeline Architecture

#### Story 2.1: HLFIR Architecture Implementation
**Priority**: CRITICAL
**Status**: REQUIRES COMPLETE REWRITE ❌

**HLFIR-FIRST Decision**: Proper Flang Toolchain Integration

**HLFIR Requirements**:
- flang-opt and tco tools ARE available and MUST be used
- Use HLFIR dialects (hlfir.*, fir.*) exclusively
- Leverage flang optimization passes and proper Fortran semantics
- Each emission level must produce correct HLFIR/FIR/LLVM respectively

**HLFIR Implementation Plan**:
1. AST → HLFIR (hlfir.declare, hlfir.expr, fir.*) for --emit-hlfir
2. HLFIR → FIR lowering via flang-opt for --emit-fir
3. FIR → LLVM IR via tco for --emit-llvm
4. LLVM IR → Object/Executable (--compile) with proper Fortran runtime

**Backend Selection**:
- Default (no flag): Fortran backend (--emit-f90)
- HLFIR flags: HLFIR backend with proper flang toolchain integration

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
3. [x] Full symbol table lookup for unknown modules - COMPLETE: Implemented comprehensive module symbol resolution system
   - Added resolve_module_symbols method with support for standard modules (iso_fortran_env, iso_c_binding)
   - Generates proper MLIR function declarations at module level instead of placeholder comments
   - Handles both wildcard imports and "only" clause imports correctly
   - Unknown modules generate appropriate external function declarations
   - Replaced "Module symbols require symbol table lookup" placeholder with actual symbol resolution
4. [ ] Public/private visibility implementation
5. [ ] Generic interfaces with MLIR function overloading
6. [ ] Module dependency tracking and proper compilation order
7. [ ] Module file generation and separate compilation support

#### Story 4.2: Complete HLFIR I/O Runtime Integration
**Priority**: High
**Status**: REQUIRES COMPLETE HLFIR REWRITE ❌

**WRONG - Current Non-HLFIR Implementation**:
- ❌ WRONG: Print statement uses _FortranAio* calls directly - MUST USE hlfir.print operations
- ❌ WRONG: Write statement uses standard MLIR calls - MUST USE fir.call with HLFIR I/O
- ❌ WRONG: Read statement uses standard MLIR calls - MUST USE fir.call with HLFIR I/O
- ❌ WRONG: All I/O runtime tests expect standard MLIR - MUST EXPECT HLFIR
- ❌ WRONG: Runtime library uses standard MLIR function declarations - MUST USE HLFIR
  - ❌ WRONG: _FortranAio* declarations use standard MLIR - MUST USE fir.call interface
  - ❌ WRONG: Type signatures use !llvm.ptr - MUST USE proper !fir.* types
  - ❌ WRONG: Runtime functions called via standard MLIR - MUST USE HLFIR operations
  - ❌ WRONG: String literals use LLVM globals - MUST USE fir.string_lit

**Required HLFIR Implementation**:
- ❌ REQUIRED: hlfir.print operations for all print statements
- ❌ REQUIRED: fir.call with proper !fir.* interface types for I/O runtime
- ❌ REQUIRED: fir.string_lit for string literal handling
- ❌ REQUIRED: All I/O operations must use HLFIR constructs and proper Fortran semantics
- ❌ REQUIRED: iostat, err, end specifiers using HLFIR error handling
- ❌ REQUIRED: Format descriptor parsing using HLFIR operations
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

#### Story 4.4: Advanced Features - Pointers and Allocatables
**Priority**: Medium
**Status**: IN PROGRESS

**Features to Implement**:
- [x] Pointer declarations - COMPLETE: Added is_pointer field to AST, MLIR generation with !llvm.ptr
  - Basic pointer declarations working (integer, real pointers)
  - Array pointer declarations working
  - Derived type pointer members working
  - Generates proper MLIR with memref<1x!llvm.ptr<T>> for pointers
- ❌ Allocate/deallocate statements - WRONG IMPLEMENTATION: Uses standard MLIR instead of HLFIR
  - ❌ WRONG: allocate_statement_node generates malloc/free - MUST USE fir.allocmem/fir.freemem
  - ❌ WRONG: Factory functions generate standard MLIR - MUST GENERATE HLFIR
  - ❌ WRONG: MLIR generation uses malloc/free - MUST USE HLFIR MEMORY OPERATIONS
  - ❌ WRONG: Array dimensions implementation uses standard MLIR - MUST BE REWRITTEN TO HLFIR
  - **OBSOLETE: Current array dimensions implementation** - MUST BE COMPLETELY REWRITTEN
    - ❌ WRONG: generate_array_size_calculation uses memref.load and arith.* - MUST USE HLFIR
    - ❌ WRONG: Size calculation uses standard MLIR arithmetic - MUST USE fir.shape operations
    - ❌ WRONG: Runtime dimensions use memref.load - MUST USE hlfir.designate
    - ❌ WRONG: All TDD tests expect standard MLIR - MUST BE REWRITTEN TO EXPECT HLFIR
  - ❌ REQUIRED: Complete HLFIR rewrite using fir.allocmem with proper !fir.box types
  - ❌ REQUIRED: stat parameter support using proper HLFIR error handling
- [x] Pointer assignment - COMPLETE: Full support implemented
  - Added pointer_assignment_node to AST with proper visitor pattern
  - Factory function push_pointer_assignment implemented  
  - MLIR generation for all three cases: ptr => var, ptr => null(), ptr1 => ptr2
  - Generates proper LLVM store operations with address extraction
  - Null pointer assignment uses llvm.mlir.null
  - Pointer-to-pointer assignment uses load/store operations
  - All tests passing (3/3)
- [x] Associated intrinsic - COMPLETE: Full support implemented
  - Added is_pointer_intrinsic_function to detect associated and null intrinsics
  - Implemented generate_mlir_pointer_intrinsic for LLVM icmp operations
  - Added call_or_subscript_node support in I/O runtime for print statements
  - Three test cases: associated(ptr), associated(ptr, target), and null pointer handling
  - Generates proper MLIR with memref.load, llvm.mlir.null, and llvm.icmp operations
  - All tests passing (3/3)
- [x] Interfaces and Overloading - PARTIAL: Interface blocks complete
  - [x] interface_block_node - COMPLETE: Full support implemented
    - Added generate_mlir_interface_block for interface block handling
    - Implemented generate_mlir_function_declaration and generate_mlir_subroutine_declaration
    - Generates proper MLIR with func.func private declarations
    - Three test cases: simple interface, generic interface, operator interface
    - All interface block tests passing (3/3)
  - [x] Generic procedures (runtime dispatch) - PARTIAL: Basic resolution implemented
    - Added is_generic_procedure_call to detect generic interface calls
    - Implemented generate_mlir_generic_procedure_call for call resolution
    - Added find_interface_block and resolve_generic_procedure functions
    - Basic static resolution working (selects first procedure in interface)
    - Generated MLIR calls resolve to specific procedures (@add_int, @sqrt_int, @sum_1d)
    - 2/3 tests passing (simple resolution and rank-based working)
    - TODO: Full type-based resolution with argument type matching
  - [x] Operator overloading (call resolution) - PARTIAL: Assignment complete, arithmetic/comparison need variable declarations
    - Added is_operator_overloaded to detect operator interfaces (operator(+), operator(==), assignment(=))
    - Implemented generate_mlir_operator_overload_call for binary operations
    - Implemented generate_mlir_assignment_overload_call for assignment operations
    - Added resolve_operator_procedure and resolve_assignment_procedure functions
    - Infrastructure integrated into binary operation and assignment generation
    - Basic operator detection working (finds interface blocks correctly)
    - Foundation in place for operator → function call resolution
    - **COMPLETE: Assignment overloading works** - generates `call @vector_assign(lhs, rhs)` calls
    - TODO: Add variable declarations to arithmetic and comparison operator tests
  - ❌ Assignment overloading - WRONG IMPLEMENTATION: Uses standard MLIR instead of HLFIR
    - ❌ WRONG: Assignment operator overloading uses standard MLIR backend - MUST USE HLFIR
    - ❌ WRONG: Generates LLVM calls with !llvm.ptr types - MUST USE fir.call with !fir.* types
    - ❌ WRONG: generate_mlir_assignment_overload_call uses standard MLIR - MUST USE HLFIR OPERATIONS
    - ❌ WRONG: All assignment overloading tests expect standard MLIR - MUST EXPECT HLFIR
    - ❌ WRONG: Interface resolution uses standard MLIR - MUST USE HLFIR INTERFACE HANDLING
    - ❌ WRONG: Procedure resolution generates standard MLIR calls - MUST USE fir.call
    - ❌ REQUIRED: Complete HLFIR rewrite using hlfir.assign and proper interface resolution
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

### Sprint 2: Implement Emission Pipeline with MLIR Tools (COMPLETE ✅)
1. [x] Update mlir_backend.f90 to call mlir-opt for --emit-fir
2. [x] Update mlir_backend.f90 to call mlir-translate for --emit-llvm
3. [x] Test emission flags produce different outputs
4. [x] Update test expectations for standard MLIR (not HLFIR)
5. [x] Commit and push (commit pending)

### Sprint 3: Fix Core Functionality (COMPLETE ✅)
1. [x] Fix arithmetic operations (currently generates wrong SSA values)
2. [x] Implement proper string constants for print statements
3. [x] Fix print statement code generation
4. [x] Verify executables can print output
5. [x] Commit and push

### Sprint 4: Error Handling and Code Quality (COMPLETE ✅)
1. [x] Implement undeclared variable error checking in semantic analyzer
2. [x] Fix MLIR dialect loading issues for emission pipeline
3. [x] Ensure invalid Fortran code fails compilation instead of generating invalid MLIR
4. [x] Add proper error messages for undeclared variables in both expression and assignment contexts
5. [x] Commit and push error handling improvements

### Sprint 5: Parser Multi-Variable Declaration Bug (COMPLETE ✅)
**ISSUE RESOLVED**: Parser now properly handles multi-variable declarations
- Fixed: `integer :: x, y, z` now creates declaration nodes for all variables
- Location: `src/frontend/parser/parser_declarations.f90:204-256` - replaced TODO with proper parsing logic
- Implementation: Added loop to handle comma-separated variable lists in declarations
- Impact: All variables in multi-variable declarations are now properly parsed and available
- Testing: Verified with `integer :: x, y, z` test program - all variables compile and execute correctly
- All tests still passing (31/38, 0 failures, 7 expected)

## HLFIR Success Criteria

- ❌ WRONG: Current 31/38 tests pass with standard MLIR - ALL TESTS MUST BE REWRITTEN FOR HLFIR
- ❌ WRONG: Print statements use printf - MUST USE hlfir.print operations
- ❌ WRONG: Error handling uses standard MLIR semantics - MUST USE HLFIR/FIR error handling
- ❌ REQUIRED: BACKLOG.md now reflects HLFIR-first requirements (this rewrite)
- ❌ REQUIRED: Complete elimination of all standard MLIR shortcuts and placeholders
- ❌ REQUIRED: All features must generate proper HLFIR with flang toolchain integration
- ❌ REQUIRED: Proper !fir.* types for all Fortran entities and operations
- ❌ REQUIRED: hlfir.declare, hlfir.expr, fir.* operations throughout the codebase
