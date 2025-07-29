## Architecture Overview

The *lazy fortran* toolchain splits work across several packages: fortfront, fluff, ffc, fad, fortrun, and fnb — each focused on a clear purpose. This keeps code organized, dependencies minimal, and interfaces straightforward.

---

### 1. fortfront

**Purpose:** Core analysis.

**Includes:**

- AST types for untyped and typed trees
- Lexer and parser to build the untyped AST
- Semantic analyzer to resolve names, infer and check types, and produce a typed AST

**Outputs:**

- Untyped AST
- Typed AST
- Standard Fortran (F90) code emission
- JSON export of tokens, ASTs

**API & CLI:**

- Programmatic API for lexing, parsing, and semantic analysis
- API and minimal CLI (`fortfront`) with subcommands to dump tokens, AST, typed AST in JSON, or emit Standard Fortran

**Dependencies:** None

---

### 2. fluff

**Purpose:** Source-to-source transformations and static checks.

**Features:**

- Source code formatter for *lazy fortran* and Standard Fortran
- Advanced linting with diagnostics (inspired by Rust analyzer)
- Static analysis checks and code quality enforcement
- Code transformations and refactoring suggestions

**Interfaces:** Provides CLI subcommands for formatting, linting, and static analysis.

**Dependencies:**

- fortfront only

---

### 3. ffc

**Purpose:** Fortran Fortran Compiler - MLIR compilation backend.

**Features:**

- Lower typed AST to HLFIR (an MLIR dialect)
- Continue lowering to LLVM IR and produce object code
- Includes the MLIR backend implementation

**Interfaces:** Offers a compiler CLI (`ffc`) to produce object code.

**Dependencies:**

- fortfront for typed AST
- LLVM/MLIR libraries

---

### 4. fad

**Purpose:** Automatic differentiation.

**Features:**

- Supports `!$ad` annotations to mark functions/subroutines for differentiation
- Integrates with Enzyme at the IR level during compilation
- Works with any Enzyme-enabled compiler (fortc, Flang, etc.)
- Details of IR integration to be defined

**Interfaces:** Exposes compiler flags or annotations to enable AD on marked routines.

**Dependencies:**

- fortfront for AST and semantic info
- Any Enzyme-enabled Fortran compiler (ffc, Flang, etc.)

---

### 5. fortrun

**Purpose:** Code runner and package manager.

**Features:**

- Executes *lazy fortran* or Standard Fortran applications
- Global source and object cache for rapid incremental builds and runs
- Manages dependencies, project layout, and environments (inspired by Go, Rust, Julia, Python)
- Provides caching API for other packages

**Interfaces:** Provides high-level run and build commands for development workflows, plus API for cache management.

**Dependencies:**

- fortfront for parsing and analysis
- FPM for package resolution and build metadata
- Any supported Fortran compiler

---

### 6. fnb

**Purpose:** Fortran Notebook - jupytext-style interactive computing.

**Features:**

- Implements .f and .md files as notebooks similar to jupytext
- Supports both Standard Fortran and *lazy fortran* syntax
- Provides export to Markdown and PDF

**Interfaces:** Offers API and CLI (`fnb`) to convert notebooks to Markdown or PDF

**Dependencies:**

- fortrun for running notebook cells and managing cache
- fluff CLI for formatting and standardization (optional)
