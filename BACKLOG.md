# Test-Driven Development Backlog: HLFIR Backend Implementation

## 🔥 IMMEDIATE ISSUES TO RESOLVE 🔥

### Critical Build & Test Infrastructure Issues
1. **Test Framework Not Running**
   - `fpm test` reports "No tests to run" despite 222+ test files
   - Tests compile but don't execute
   - Need to investigate fpm.toml configuration or test discovery

2. **Compilation Failures**
   - Multiple test files have `type(mlir_backend_t)` usage issues
   - Need to systematically fix all test files to use `class(backend_t), allocatable` with factory pattern
   - Files affected: test_character_strings.f90, test_arithmetic_operations.f90, etc.

3. **Backend Output Issue**
   - MLIR backend generates output but returns empty string in non-compile mode
   - Affects ability to verify test results
   - Located in mlir_backend_impl.f90

4. **Module Dependency Errors**
   - "Mismatch in components of derived type" errors during compilation
   - Clean rebuilds don't always resolve the issue
   - May need to review module compilation order

---

## HLFIR Implementation Guidelines (Reference)

### MANDATORY HLFIR APPROACH

**ABSOLUTE REQUIREMENT**: ALL MLIR backend development MUST use HLFIR operations wherever they exist, and fall back to appropriate dialects (FIR, arith, etc.) only where HLFIR doesn't provide an equivalent.

### Available HLFIR Operations:
1. **Variables & Expressions**: `hlfir.declare`, `hlfir.associate`, `hlfir.end_associate`, `hlfir.as_expr`, `hlfir.expr` (type, not operation)
2. **Assignments**: `hlfir.assign`, `hlfir.region_assign`, `hlfir.yield`
3. **Designators**: `hlfir.designate`, `hlfir.parent_comp`
4. **String Operations**: `hlfir.concat`, `hlfir.set_length`, `hlfir.get_length`, `hlfir.char_extremum`
5. **Array Intrinsics**: `hlfir.all`, `hlfir.any`, `hlfir.count`, `hlfir.maxval`, `hlfir.minval`, `hlfir.minloc`, `hlfir.maxloc`, `hlfir.product`, `hlfir.sum`, `hlfir.dot_product`, `hlfir.matmul`, `hlfir.transpose`, `hlfir.matmul_transpose`, `hlfir.cshift`, `hlfir.reshape`
6. **Memory Operations**: `hlfir.copy_in`, `hlfir.copy_out`, `hlfir.destroy`
7. **Shape Operations**: `hlfir.shape_of`, `hlfir.get_extent`
8. **Elemental Operations**: `hlfir.elemental`, `hlfir.yield_element`, `hlfir.apply`, `hlfir.elemental_addr`
9. **Pointer Operations**: `hlfir.null`
10. **Control Constructs**: `hlfir.forall`, `hlfir.forall_mask`, `hlfir.forall_index`, `hlfir.where`, `hlfir.elsewhere`, `hlfir.exactly_once`
11. **Utility**: `hlfir.no_reassoc`, `hlfir.eval_in_mem`

### What HLFIR Does NOT Have (use other dialects):
- ❌ No arithmetic operations (use `arith.addi`, `arith.muli`, etc. inside `hlfir.elemental`)
- ❌ No I/O operations (use FIR runtime calls: `fir.call @_FortranAio*`)
- ❌ No function calls (use `fir.call`)
- ❌ No memory allocation (use `fir.alloca`, `fir.allocmem`)
- ❌ No control flow (use `fir.if`, `fir.do_loop`, `fir.br`, etc.)

---

## Remaining Work Plan

### Epic 4: Complete Fortran 95 Feature Support

#### Story 4.1: Fix Module System Implementation
**Priority**: High
**Status**: MOSTLY COMPLETE

**Remaining Issues**:
1. [ ] Public/private visibility implementation - **REQUIRES AST CHANGES**
   - Need new AST nodes for public/private statements
   - Need visibility attributes in declaration nodes  
   - Need parser support for public/private statements
   - Need MLIR visibility attribute generation

2. [ ] Generic interfaces with MLIR function overloading - **NEEDS TYPE-BASED RESOLUTION**
   - Basic infrastructure exists but incomplete
   - Needs proper type-based argument matching for overload resolution
   - Needs correct function signature generation with arguments

3. [ ] Module dependency tracking and proper compilation order
4. [ ] Module file generation and separate compilation support

#### Story 4.2: Complete HLFIR I/O Runtime Integration
**Priority**: High
**Status**: MOSTLY COMPLETE

**Recent Completions**:
- ✅ All I/O uses FIR runtime calls (@_FortranAio*)
- ✅ Runtime library declarations with proper !fir.* types
- ✅ iostat/err/end specifiers with HLFIR error handling
- ✅ Format descriptor parsing with global format constants

**Remaining Work**:
- [ ] Add support for more I/O statement options (advance, rec, pos, etc.)
  - Tests written in test_io_statement_options.f90 (RED phase complete)
  - Need to implement AST extensions and MLIR generation
- [ ] Implement proper type-based I/O runtime calls
  - Currently all output uses @_FortranAioOutputCharacter
  - Need @_FortranAioOutputInteger32, @_FortranAioOutputReal32/64 based on expression types

#### Story 4.3: Complete Complex Number Support
**Priority**: Medium
**Status**: PARTIAL

**Completed**:
- ✅ Complex literal parsing and AST nodes
- ✅ Basic MLIR generation for complex constants

**Remaining Work**:
- [ ] Complex arithmetic operations using HLFIR
- [ ] Complex intrinsic functions (real, aimag, conjg)
- [ ] Complex I/O formatting

#### Story 4.4: Advanced Features - Pointers and Allocatables
**Priority**: Medium
**Status**: MOSTLY COMPLETE

**Remaining Work**:
- [ ] Verify HLFIR-compliant allocate/deallocate with proper error handling
- [ ] Test coverage for edge cases in pointer operations
- [ ] Documentation of pointer/allocatable implementation

### Epic 5: Testing and Documentation

#### Story 5.1: Fix Test Infrastructure
**Priority**: CRITICAL
**Status**: URGENT

**Work Required**:
- [ ] Investigate why fpm test finds no tests to run
- [ ] Fix all test files with mlir_backend_t compilation errors
- [ ] Ensure test discovery works properly
- [ ] Add test execution to CI pipeline

#### Story 5.2: Complete Test Coverage
**Priority**: High
**Status**: IN PROGRESS

**Work Required**:
- [ ] Update all tests to expect HLFIR output instead of direct FIR
- [ ] Add HLFIR-specific validation tests
- [ ] Create integration tests for complete programs
- [ ] Add performance benchmarks

#### Story 5.3: Documentation
**Priority**: Medium
**Status**: NOT STARTED

**Work Required**:
- [ ] Developer documentation for HLFIR backend architecture
- [ ] Examples of HLFIR generation patterns
- [ ] Migration guide from FIR to HLFIR
- [ ] API documentation for backend interface

### Epic 6: Optimization and Performance

#### Story 6.1: HLFIR Optimization Passes
**Priority**: Low
**Status**: NOT STARTED

**Work Required**:
- [ ] Implement HLFIR-level optimizations
- [ ] Add optimization pipeline configuration
- [ ] Benchmark against other Fortran compilers

## Implementation Order

1. **Immediate (This Week)**:
   - Fix test infrastructure issues
   - Resolve compilation errors in test files
   - Fix backend output issue for test verification

2. **Phase 1: Core Completion (Week 1-2)**:
   - Complete I/O statement options implementation
   - Fix remaining module system issues
   - Add proper type-based I/O runtime calls

3. **Phase 2: Feature Completion (Week 3-4)**:
   - Complete complex number support
   - Add remaining intrinsic functions
   - Implement optimization passes

4. **Phase 3: Polish and Documentation (Week 5)**:
   - Complete test coverage
   - Write comprehensive documentation
   - Performance benchmarking

## Success Criteria

1. All tests pass with proper HLFIR output verification
2. No direct FIR operations in initial MLIR generation
3. Proper use of HLFIR operations according to specification
4. Complete Fortran 95 feature support
5. Comprehensive test coverage and documentation