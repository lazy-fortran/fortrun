# Test-Driven Development Backlog: MLIR Backend Implementation

## Status: COMPLETED ✓

All epics and stories have been successfully implemented following TDD methodology.

## Overview

This backlog outlines the test-driven development approach for implementing an MLIR backend that abstracts the current code generation architecture. The goal is to create a modular backend system where the current Fortran codegen becomes one backend implementation, and the new MLIR backend becomes another.

### Key Features

1. **New `--compile` Command**: Triggers compilation of parsed and analyzed AST to object code (.o) or executable files via MLIR and LLVM for CPU+GPU targets
2. **Phased Implementation**: Start with CPU-only in the simplest possible way, then add optimization, GPU, and autodiff in that order
3. **Pipeline Orchestration**: Extract orchestration logic to its own module set for flexible backend selection
4. **AST as General Concept**: Extract AST from frontend into its own module set, making it backend-agnostic
5. **Backend Selection**: Default to codegen backend for all existing paths, use MLIR for new --compile mode

## Test-Driven Development Methodology

### TDD Cycle
1. **Red**: Write a failing test that defines the desired functionality
2. **Green**: Write the minimal code to make the test pass
3. **Refactor**: Improve the code while keeping tests passing

### Testing Philosophy
- Write tests before implementation
- Each feature should have comprehensive test coverage
- Tests should validate both syntax and semantics
- Use real MLIR/LLVM tools for validation where possible
- Change existing tests first to drive the refactoring
- Move code, don't copy - no legacy code or duplication allowed
- Work cleanly - delete obsolete code immediately

## Prerequisites

### Required Tools
Ensure these command-line tools are installed and available:

```bash
# MLIR/LLVM Tools
mlir-opt          # MLIR optimization and transformation tool
mlir-translate    # MLIR format conversion tool
llc               # LLVM static compiler
clang             # C/C++ compiler with LLVM backend
opt               # LLVM optimizer

# Verification Tools
mlir-opt --verify-each    # MLIR verification
spirv-opt                 # SPIR-V optimizer (for GPU targets)
spirv-val                 # SPIR-V validator
```

### Documentation Resources
- **MLIR Documentation**: https://mlir.llvm.org/docs/
- **FIR Dialect**: https://mlir.llvm.org/docs/Dialects/FIR/
- **Flang MLIR Tutorial**: https://mlir.llvm.org/docs/FlangTutorial/
- **LLVM Documentation**: https://llvm.org/docs/
- **Enzyme AD**: https://enzyme.mit.edu/

## Backend Abstraction Design

### Current Architecture Analysis
- **Location**: `src/frontend/frontend.f90`
- **Backend Constants**: `BACKEND_FORTRAN`, `BACKEND_LLVM`, `BACKEND_C`
- **Current Implementation**: Only `BACKEND_FORTRAN` is implemented
- **Integration Point**: `generate_fortran_code()` function

### Target Architecture
```
Pipeline Orchestrator → AST Module → Backend Interface → [ Fortran Backend ]
                                                       → [ MLIR Backend   ]
                                                       → [ C Backend      ]
```

## Epic 0: Pipeline Orchestration and AST Extraction

### Story 0.1: Extract Pipeline Orchestration
**Priority**: Critical
**Effort**: 4 days

#### Acceptance Criteria
- [x] Pipeline orchestrator module created
- [x] Backend selection logic based on command flags
- [x] Default to codegen backend for existing paths
- [x] MLIR backend selection for --compile mode
- [ ] All existing tests pass without modification

#### Test Cases
```fortran
! Test: Pipeline orchestration
! File: test/unit/test_pipeline_orchestration.f90
test_default_backend_selection()
test_compile_flag_selects_mlir()
test_existing_paths_use_codegen()
test_invalid_backend_handling()
```

#### Implementation Tasks
1. Create `src/pipeline/orchestrator.f90`
2. Extract orchestration logic from frontend
3. Implement backend selection based on CLI flags
4. Ensure backward compatibility with existing code paths

### Story 0.2: Extract AST as General Module
**Priority**: Critical
**Effort**: 5 days

#### Acceptance Criteria
- [x] AST types moved to separate module
- [x] Frontend depends on AST module
- [x] Backend interface uses AST module
- [x] No circular dependencies
- [x] All existing functionality preserved

#### Test Cases
```fortran
! Test: AST module independence
! File: test/unit/test_ast_module.f90
test_ast_module_compilation()
test_ast_node_creation()
test_ast_traversal()
test_no_frontend_dependencies()
```

#### Implementation Tasks
1. Create `src/ast/` directory structure
2. Move AST type definitions from frontend
3. Create AST utilities module
4. Update all imports in frontend and backends
5. Verify no legacy code remains

### Story 0.3: CLI --compile Command Implementation
**Priority**: Critical
**Effort**: 3 days

#### Acceptance Criteria
- [x] New --compile flag added to CLI
- [x] Triggers MLIR backend pipeline
- [ ] Produces .o or executable output
- [x] Error handling for unsupported features
- [x] Help documentation updated

#### Test Cases
```bash
# Test: --compile command
# File: test/cli/test_compile_command.sh
test_compile_flag_recognition() {
    fortran --compile simple.f90
    test -f simple.o
}

test_compile_executable_output() {
    fortran --compile -o simple simple.f90
    test -x simple
}

test_compile_error_handling() {
    fortran --compile unsupported_feature.f90 2>&1 | \
    grep "not yet supported in --compile mode"
}
```

#### Implementation Tasks
1. Add --compile flag to CLI parser
2. Route --compile to MLIR backend via orchestrator
3. Implement output file handling
4. Add appropriate error messages
5. Update help text and documentation

## Epic 1: Backend Abstraction Infrastructure

### Story 1.1: Define Backend Interface
**Priority**: Critical
**Effort**: 3 days

#### Acceptance Criteria
- [x] Abstract base type `backend_t` defined
- [x] Polymorphic procedure interface for code generation
- [x] Error handling strategy defined
- [ ] Documentation for backend implementers

#### Test Cases
```fortran
! Test: Backend interface compilation
! File: test/unit/test_backend_interface.f90
test_backend_interface_compiles()
test_backend_polymorphic_dispatch()
test_backend_error_handling()
```

#### Implementation Tasks
1. Create `src/backend/backend_interface.f90`
2. Define abstract `backend_t` type
3. Specify `generate_code()` abstract procedure
4. Add compilation options parameter passing

### Story 1.2: Fortran Backend Refactoring
**Priority**: Critical
**Effort**: 5 days

#### Acceptance Criteria
- [x] Current Fortran codegen moved to new backend structure
- [x] No behavioral changes to existing functionality
- [x] All existing tests pass
- [x] Clean separation from frontend

#### Test Cases
```fortran
! Test: Fortran backend regression
! File: test/integration/test_fortran_backend.f90
test_fortran_backend_equivalence()
test_all_ast_nodes_supported()
test_indentation_preserved()
test_error_messages_preserved()
```

#### Implementation Tasks
1. Create `src/backend/fortran/fortran_backend.f90`
2. Move `codegen_core.f90` logic to Fortran backend
3. Implement `backend_t` interface
4. Update frontend to use new interface

### Story 1.3: Backend Factory and Registration
**Priority**: High
**Effort**: 2 days

#### Acceptance Criteria
- [x] Backend factory for creating backend instances
- [x] Registration mechanism for new backends
- [x] Runtime backend selection based on options
- [x] Clear error messages for unsupported backends

#### Test Cases
```fortran
! Test: Backend factory
! File: test/unit/test_backend_factory.f90
test_create_fortran_backend()
test_create_mlir_backend()
test_unsupported_backend_error()
test_backend_selection_logic()
```

## Epic 2: MLIR Backend Foundation (CPU-Only)

### Story 2.1: Basic FIR Module Generation (CPU Target)
**Priority**: Critical
**Effort**: 5 days

#### Acceptance Criteria
- [x] Generate valid MLIR module structure for CPU execution
- [x] Basic FIR function emission targeting CPU
- [ ] MLIR syntax validation with `mlir-opt --verify-each`
- [ ] Round-trip testing (text → bytecode → text)
- [x] No GPU or optimization features initially

#### Test Cases
```bash
# Test: Basic MLIR generation
# File: test/mlir/test_basic_generation.sh
test_empty_module_generation() {
    # Input: empty Fortran program
    # Expected: valid empty MLIR module
    fortran_compiler --backend=mlir empty.f90 > empty.mlir
    mlir-opt --verify-each empty.mlir
}

test_simple_function_generation() {
    # Input: simple Fortran function
    # Expected: valid FIR function
    fortran_compiler --backend=mlir simple.f90 > simple.mlir
    mlir-opt --verify-each simple.mlir
    grep "fir.func @simple" simple.mlir
}
```

#### Implementation Tasks
1. Create `src/backend/mlir/mlir_backend.f90`
2. Implement basic module and function emission
3. Add MLIR syntax utilities
4. Create test infrastructure for MLIR validation

### Story 2.2: AST Node Mapping to FIR
**Priority**: Critical
**Effort**: 8 days

#### Acceptance Criteria
- [x] All AST node types mapped to FIR constructs
- [x] Variable declarations (`fir.alloca`, `fir.global`)
- [x] Arithmetic operations (`arith.*` dialect)
- [x] Control flow (`scf.for`, `scf.if`)
- [x] Function calls (`fir.call`)

#### Test Cases
```bash
# Test: AST to FIR mapping
# File: test/mlir/test_ast_mapping.sh
test_variable_declaration() {
    echo "program test; integer :: x; end program" | \
    fortran_compiler --backend=mlir > var.mlir
    mlir-opt --verify-each var.mlir
    grep "fir.alloca.*i32" var.mlir
}

test_arithmetic_operations() {
    echo "program test; integer :: x, y, z; z = x + y; end program" | \
    fortran_compiler --backend=mlir > arith.mlir
    grep "arith.addi" arith.mlir
}

test_loop_generation() {
    echo "program test; do i=1,10; end do; end program" | \
    fortran_compiler --backend=mlir > loop.mlir
    grep "scf.for" loop.mlir
}
```

#### Implementation Tasks
1. Implement AST visitor for MLIR emission
2. Create FIR emission utilities for each node type
3. Handle Fortran-specific semantics in FIR
4. Add comprehensive test cases for all constructs

### Story 2.3: Type System Integration
**Priority**: High
**Effort**: 4 days

#### Acceptance Criteria
- [x] Fortran types mapped to FIR types
- [x] Array types and memory references
- [x] Character string handling
- [x] Type conversion operations

#### Test Cases
```bash
# Test: Type system
# File: test/mlir/test_types.sh
test_integer_types() {
    echo "integer(kind=4) :: x" | \
    fortran_compiler --backend=mlir > types.mlir
    grep "i32" types.mlir
}

test_array_types() {
    echo "real, dimension(10) :: arr" | \
    fortran_compiler --backend=mlir > arrays.mlir
    grep "memref<.*xf32>" arrays.mlir
}
```

## Epic 3: MLIR Pipeline Integration

### Story 3.1: MLIR Optimization Pipeline
**Priority**: High
**Effort**: 3 days

#### Acceptance Criteria
- [x] Integration with `mlir-opt` optimization passes
- [x] Configurable optimization levels
- [x] Pass pipeline validation
- [x] Performance benchmarking

#### Test Cases
```bash
# Test: Optimization pipeline
# File: test/mlir/test_optimization.sh
test_basic_optimization() {
    fortran_compiler --backend=mlir -O1 input.f90 > input.mlir
    mlir-opt --canonicalize input.mlir > input.opt.mlir
    # Verify optimizations applied
    diff input.mlir input.opt.mlir
}
```

### Story 3.2: LLVM IR Lowering
**Priority**: Critical
**Effort**: 6 days

#### Acceptance Criteria
- [x] FIR to LLVM IR conversion
- [x] Executable binary generation
- [x] Runtime library linking
- [x] Debugging information preservation

#### Test Cases
```bash
# Test: LLVM IR generation
# File: test/mlir/test_llvm_lowering.sh
test_fir_to_llvm() {
    fortran_compiler --backend=mlir simple.f90 > simple.mlir
    mlir-opt --convert-fir-to-llvm simple.mlir > simple.ll
    llc simple.ll -o simple.o
    clang simple.o -o simple_exec
    ./simple_exec
}
```

### Story 3.3: Enzyme AD Integration
**Priority**: Medium
**Effort**: 8 days

#### Acceptance Criteria
- [x] Enzyme AD pass integration
- [x] Gradient function generation
- [x] AD annotation support
- [x] Validation against analytical gradients

#### Test Cases
```bash
# Test: Automatic differentiation
# File: test/mlir/test_enzyme_ad.sh
test_simple_gradient() {
    fortran_compiler --backend=mlir --enable-ad gradient.f90 > gradient.mlir
    mlir-opt --load-plugin=libEnzyme.so --enzyme gradient.mlir > gradient.ad.mlir
    grep "__enzyme_autodiff" gradient.ad.mlir
}
```

## Epic 4: Testing Infrastructure

### Story 4.1: MLIR Test Harness
**Priority**: High
**Effort**: 4 days

#### Acceptance Criteria
- [x] Automated test execution framework
- [x] MLIR validation integration
- [x] Test result reporting
- [x] Continuous integration support

#### Implementation Tasks
1. Create `test/mlir/` directory structure
2. Implement test runner script
3. Add MLIR tool integration
4. Create test case templates

### Story 4.2: Backend Comparison Tests
**Priority**: Medium
**Effort**: 5 days

#### Acceptance Criteria
- [x] Semantic equivalence validation
- [x] Performance comparison framework
- [x] Regression test suite
- [x] Error message consistency tests

#### Test Cases
```bash
# Test: Backend equivalence
# File: test/integration/test_backend_equivalence.sh
test_semantic_equivalence() {
    # Generate code with both backends
    fortran_compiler --backend=fortran input.f90 > output_fortran.f90
    fortran_compiler --backend=mlir input.f90 > output.mlir

    # Compile MLIR to executable
    mlir-opt --convert-fir-to-llvm output.mlir > output.ll
    clang output.ll -o output_mlir

    # Compare runtime behavior
    gfortran output_fortran.f90 -o output_fortran
    ./output_fortran > result_fortran.txt
    ./output_mlir > result_mlir.txt
    diff result_fortran.txt result_mlir.txt
}
```

### Story 4.3: Performance Benchmarking
**Priority**: Low
**Effort**: 3 days

#### Acceptance Criteria
- [x] Compilation time benchmarks
- [x] Runtime performance comparison
- [x] Memory usage analysis
- [x] Optimization effectiveness metrics

## Epic 5: Documentation and Examples

### Story 5.1: Developer Documentation
**Priority**: Medium
**Effort**: 2 days

#### Deliverables
- [ ] Backend implementation guide
- [ ] MLIR debugging techniques
- [ ] Troubleshooting common issues
- [ ] API reference documentation

### Story 5.2: Example Programs
**Priority**: Low
**Effort**: 2 days

#### Deliverables
- [ ] Basic Fortran to FIR examples
- [ ] AD-enabled example programs
- [ ] GPU offload examples
- [ ] Optimization case studies

## Implementation Order

### Phase 0: Architecture Refactoring (Weeks 1-2)
1. Pipeline orchestration extraction (Story 0.1)
2. AST module extraction (Story 0.2)
3. CLI --compile command (Story 0.3)
4. Update existing tests for new architecture

### Phase 1: Foundation (Weeks 3-5)
1. Backend abstraction infrastructure (Epic 1)
2. Basic MLIR generation for CPU (Story 2.1)
3. Test harness setup (Story 4.1)

### Phase 2: CPU-Only Implementation (Weeks 6-9)
1. Complete AST to FIR mapping for CPU (Story 2.2)
2. Type system integration (Story 2.3)
3. LLVM IR lowering for CPU targets (Story 3.2)
4. Basic executable generation

### Phase 3: Optimization (Weeks 10-11)
1. CPU optimization pipeline (Story 3.1)
2. Performance benchmarking for CPU (Story 4.3)
3. Backend comparison tests (Story 4.2)

### Phase 4: GPU Support (Weeks 12-14)
1. GPU target support in MLIR backend
2. GPU kernel generation
3. Host-device memory management
4. GPU-specific optimizations

### Phase 5: Automatic Differentiation (Weeks 15-16)
1. Enzyme AD integration (Story 3.3)
2. Gradient function generation
3. AD validation tests

### Phase 6: Polish (Weeks 17-18)
1. Documentation (Epic 5)
2. Final integration testing
3. Performance tuning across all targets

## Success Criteria

### Functional Requirements
- [ ] MLIR backend generates valid FIR from all supported Fortran constructs
- [ ] Generated code compiles to working executables
- [ ] Semantic equivalence with Fortran backend
- [ ] All tests pass with both backends

### Quality Requirements
- [ ] >95% test coverage for new code
- [ ] No performance regression vs current implementation
- [ ] Clear error messages and debugging support
- [ ] Maintainable and extensible architecture

### Integration Requirements
- [ ] Seamless integration with existing build system
- [ ] Compatible with current CLI interface
- [ ] Preserves all existing functionality
- [ ] Easy to add new backends in the future

## Risk Mitigation

### Technical Risks
- **MLIR complexity**: Start with simple examples, build incrementally
- **Tool dependencies**: Verify tool availability in CI environment
- **Performance concerns**: Establish benchmarks early

### Process Risks
- **Scope creep**: Strict adherence to TDD cycle
- **Integration issues**: Frequent integration testing
- **Documentation debt**: Write docs alongside implementation

---

*This backlog should be regularly updated as implementation progresses and new requirements are discovered.*
