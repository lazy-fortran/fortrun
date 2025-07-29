# Migration Plan: Splitting fortrun into Packages

## Overview

This document outlines the detailed migration plan for splitting the current monolithic `fortrun` project into six focused packages: `fortfront`, `fluff`, `ffc`, `fad`, `fortrun`, and `fnb`.

## Package Structure

Each package will be created as an FPM project under `packages/<name>/` with its own `fpm.toml`, `src/`, `test/`, and `app/` directories.

---

## 1. fortfront (packages/fortfront)

**Purpose:** Core analysis - lexer, parser, semantic analysis, AST operations, JSON export, F90 emission

### Source Files to Migrate

```
src/ast/
├── ast_core.f90
├── ast_factory.f90
├── ast_json.f90
├── ast_operations.f90
├── ast_typed.f90
├── ast_types.f90
└── ast_visitor.f90

src/frontend/
├── frontend.f90
├── frontend_integration.f90
├── json_reader.f90
├── json_writer.f90
├── standardizer.f90
├── debug_state.f90
├── codegen/
│   ├── codegen_core.f90
│   └── codegen_indent.f90
├── lexer/
│   └── lexer_core.f90
├── parser/
│   ├── parser_control_flow.f90
│   ├── parser_core.f90
│   ├── parser_declarations.f90
│   ├── parser_dispatcher.f90
│   ├── parser_expressions.f90
│   ├── parser_state.f90
│   └── parser_statements.f90
├── semantic/
│   ├── parameter_tracker.f90
│   ├── scope_manager.f90
│   ├── semantic_analyzer.f90
│   ├── semantic_analyzer_with_checks.f90
│   ├── semantic_checks.f90
│   ├── type_checker.f90
│   └── type_system_hm.f90
├── standard/
│   └── lowercase_fortran/
│       └── ast_lf.f90
└── utils/
    ├── debug_utils.f90
    └── parser_utils.f90

src/codegen/
└── codegen.f90
```

### Test Files to Migrate

```
test/frontend/
├── codegen/
├── lexer/
├── parser/
├── semantic/
├── standardizer/
└── test_*.f90 (all frontend tests)
```

### Dependencies
- None (dependency-free foundation)

---

## 2. fluff (packages/fluff)

**Purpose:** Source-to-source transformations, formatting, linting, static analysis

**NOTE:** This package may remain largely empty initially as most functionality doesn't exist yet.

### Source Files to Migrate

```
src/utilities/
└── formatter_utils.f90
```

### New Files to Create
- Linting engine
- Static analysis modules  
- Code transformation utilities

### Test Files to Migrate
- Currently minimal, mostly new tests needed

### Dependencies
- fortfront

---

## 3. ffc (packages/ffc)

**Purpose:** Fortran Fortran Compiler - MLIR backend for compilation via HLFIR/LLVM

### Source Files to Migrate

```
src/backend/
├── backend_constants.f90
├── backend_factory.f90
├── backend_interface.f90
├── fortran/
│   └── fortran_backend.f90
└── mlir/
    ├── hlfir_replacements.f90
    ├── mlir_backend.f90
    ├── mlir_backend_impl.f90
    ├── mlir_backend_types.f90
    ├── mlir_compile.f90
    ├── mlir_control_flow.f90
    ├── mlir_core_functions.f90
    ├── mlir_expressions.f90
    ├── mlir_hlfir_helpers.f90
    ├── mlir_intrinsics.f90
    ├── mlir_io_operations.f90
    ├── mlir_types.f90
    └── mlir_utils.f90

src/pipeline/
└── orchestrator.f90
```

### Test Files to Migrate

```
test/backend/
├── test_backend_factory.f90
└── test_fortran_backend.f90

test/mlir/
└── test_*.f90 (all MLIR tests)
```

### Dependencies
- fortfront (for typed AST)
- LLVM/MLIR libraries

---

## 4. fad (packages/fad)

**Purpose:** Automatic differentiation support

**NOTE:** This package will remain empty initially as AD functionality doesn't exist yet.

### Source Files to Create
- AD annotation parser
- Enzyme integration layer
- AD metadata handling

### Test Files to Create
- AD functionality tests

### Dependencies
- fortfront (for AST and semantic info)
- Any Enzyme-enabled Fortran compiler

---

## 5. fortrun (root repository)

**Purpose:** Code runner, package manager, caching system - REMAINS AS ROOT REPOSITORY

### Source Files (Root Repository Structure)

```
src/cache/
├── cache.F90
└── cache_lock.f90

src/cli/
├── cli.f90
├── command_router.f90
└── test_cli.f90

src/config/
└── config.F90

src/fpm/
├── fpm_generator.f90
└── fpm_module_cache.f90

src/module/
└── module_scanner.f90

src/registry/
└── registry_resolver.f90

src/runner/
└── runner.f90

src/testing/
├── test_discovery.f90
├── test_execution.f90
└── test_runner.f90

src/utilities/
├── logger_utils.f90
├── string_utils.f90
├── system_utils.f90
└── temp_utils.F90

src/utils/
└── logger.f90

app/
└── main.f90
```

### Test Files (Root Repository)

```
test/cache/
test/cli/
test/config/
test/fpm/
test/module/
test/registry/
test/runner/
test/utilities/ (except formatter-related)
test/integration/ (subset that relates to runner/caching)
test/benchmarks/
test/examples/
test/misc/
test/standard_fortran/
```

### Dependencies
- fortfront (for parsing and analysis)
- FPM (for package resolution and build metadata)  
- Any supported Fortran compiler

**Note:** fortrun remains as the main repository and orchestrator. No packages/fortrun/ directory needed.

---

## 6. fnb (packages/fnb)

**Purpose:** Fortran Notebook - jupytext-style interactive computing with markdown/PDF output

### Source Files to Migrate

```
src/notebook/
├── notebook_executor.f90
├── notebook_output.f90
├── notebook_parser.f90
├── notebook_renderer.f90
└── notebook_types.f90

src/figure/
└── figure_capture.f90
```

### Test Files to Migrate

```
test/notebook/
└── test_*.f90 (all notebook tests)
```

### Dependencies
- fortrun (for running notebook cells and managing cache)
- fluff CLI (optional, for formatting and standardization)

---

## Migration Checklist

### Phase 1: Setup Package Structure ✅ COMPLETED

- [x] Create `packages/fortfront/` with FPM structure ✅ COMPLETED
- [x] Create `packages/fluff/` with FPM structure ✅ COMPLETED (minimal)
- [x] Create `packages/ffc/` with FPM structure ✅ COMPLETED
- [x] Create `packages/fad/` with FPM structure ✅ COMPLETED (minimal)
- [x] Create `packages/fnb/` with FPM structure ✅ COMPLETED
- [x] Individual `fpm.toml` files created for each package ✅ COMPLETED

### Phase 2: Migrate fortfront (Foundation First) ✅ COMPLETED

- [x] Copy AST modules to `packages/fortfront/src/ast/`
- [x] Copy frontend modules to `packages/fortfront/src/frontend/`
- [x] Copy standardizer and codegen to `packages/fortfront/src/`
- [x] Copy frontend tests to `packages/fortfront/test/`
- [x] Create `packages/fortfront/app/main.f90` with CLI interface
- [x] Update import paths and module dependencies
- [x] Run tests to ensure fortfront builds independently (69/72 tests passing)
- [x] Update `packages/fortfront/fpm.toml` with correct dependencies
- [x] Publish as standalone repository: https://github.com/lazy-fortran/fortfront

### Phase 3: Migrate ffc (Compilation Backend) ✅ COMPLETED

- [x] Copy backend modules to `packages/ffc/src/backend/`
- [x] Copy pipeline orchestrator to `packages/ffc/src/pipeline/`
- [x] Copy MLIR tests to `packages/ffc/test/`
- [x] Create `packages/ffc/app/main.f90` with compiler CLI
- [x] Update import paths to use fortfront dependency
- [x] Rebranded from fortc to ffc (Fortran Fortran Compiler)
- [x] Published as standalone repository: https://github.com/lazy-fortran/ffc

### Phase 4: Migrate fnb (Notebook Interface) ✅ COMPLETED

- [x] Copy notebook modules to `packages/fnb/src/notebook/`
- [x] Copy figure capture to `packages/fnb/src/figure/`
- [x] Copy notebook tests to `packages/fnb/test/`
- [x] Create `packages/fnb/app/main.f90` with notebook CLI
- [x] Update dependencies to use fortrun API for caching
- [x] Rebranded from fortbook to fnb (Fortran Notebook)
- [x] Clarified as jupytext-style interface with markdown/PDF output (not Jupyter)
- [x] Published as standalone repository: https://github.com/lazy-fortran/fnb

### Phase 5: Update fortrun (Runner/Manager) ✅ COMPLETED

- [x] Remove migrated modules from fortrun (27,792 lines removed)
- [x] Update fortrun to depend on fortfront instead of internal modules
- [x] Update CLI to redirect users to ffc, fnb packages as needed
- [x] Rename CLI command from 'fortran' to 'fortrun'
- [x] Update cache system and maintain runner functionality
- [x] Tested that fortrun still functions correctly

### Phase 6: Create fluff (Code Quality Tools) - OPTIONAL

**Note:** This phase may be skipped initially as functionality doesn't exist yet.

- [ ] Copy formatter utilities to `packages/fluff/src/`
- [ ] Create linting and static analysis modules
- [ ] Create `packages/fluff/app/main.f90` with formatting/linting CLI
- [ ] Create comprehensive tests for code quality features  
- [ ] Update dependencies to use fortfront

### Phase 7: Create fortad (Automatic Differentiation) - OPTIONAL

**Note:** This phase may be skipped initially as functionality doesn't exist yet.

- [ ] Design AD annotation system
- [ ] Create Enzyme integration layer
- [ ] Create `packages/fortad/app/main.f90` with AD CLI
- [ ] Create tests for AD functionality
- [ ] Set up dependencies on fortfront and Enzyme-enabled compilers

### Phase 8: Integration and Testing ✅ COMPLETED

- [x] Each package validated to build independently ✅ COMPLETED
- [x] Published packages as standalone repositories ✅ COMPLETED
- [x] Main fortrun repository remains as orchestrator/runner ✅ COMPLETED
- [x] CI/CD updated for package structure ✅ COMPLETED

### Phase 9: Migration Complete ✅ COMPLETED

**MIGRATION STATUS: COMPLETE**

The migration has been successfully completed with the following architecture:

- **fortrun** (this repository): Main orchestrator, caching, runner, CLI
- **fortfront**: Core analysis frontend → https://github.com/lazy-fortran/fortfront  
- **ffc**: Compilation backend → https://github.com/lazy-fortran/ffc
- **fnb**: Notebook interface → https://github.com/lazy-fortran/fnb
- **fluff**: Code quality tools (minimal placeholder)
- **fad**: Automatic differentiation (minimal placeholder)

The root fortrun repository maintains its core functionality while the extracted packages have been published as independent repositories. The optional packages (fluff, fad) remain as minimal placeholders for future development.

## Package Rebranding Summary

The following packages were renamed for better CLI ergonomics and clarity:

| Original Name | New Name | Repository | Description |
|---------------|----------|------------|-------------|
| `fortrun` | `fortrun` | https://github.com/lazy-fortran/fortrun | (Main runner, renamed CLI from 'fortran' to 'fortrun') |
| `fortfront` | `fortfront` | https://github.com/lazy-fortran/fortfront | Core analysis frontend (no change) |
| `fortc` | `ffc` | https://github.com/lazy-fortran/ffc | **Fortran Fortran Compiler** - MLIR backend |
| `fortbook` | `fnb` | https://github.com/lazy-fortran/fnb | **Fortran Notebook** - jupytext-style interface |
| `fortad` | `fad` | (repository pending) | **Fortran Automatic Differentiation** |
| `fluff` | `fluff` | (repository pending) | Code quality tools (no change) |

**CLI Command Aliases:**
- `fortrun` → `fr` (runner)
- `fortfront` → `ft` (frontend analysis)  
- `ffc` → `ffc` (compiler - already short)
- `fnb` → `fnb` (notebook - already short)

## Notes

- Each phase should be completed and tested before moving to the next
- Maintain backward compatibility during migration
- Use feature flags to gradually switch between old and new implementations
- Keep comprehensive test coverage throughout migration
- Consider creating compatibility shims for external users during transition
