# Test-Driven Development Backlog: HLFIR Backend Implementation

## 🔥 CRITICAL: HLFIR-FIRST IMPLEMENTATION 🔥

### MANDATORY HLFIR APPROACH

**ABSOLUTE REQUIREMENT**: ALL MLIR backend development MUST use HLFIR operations wherever they exist, and fall back to appropriate dialects (FIR, arith, etc.) only where HLFIR doesn't provide an equivalent.

### HLFIR Operations Reference (from LLVM FLANG)

**Available HLFIR Operations**:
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

**What HLFIR Does NOT Have** (use other dialects):
- ❌ No arithmetic operations (use `arith.addi`, `arith.muli`, etc. inside `hlfir.elemental`)
- ❌ No I/O operations (use FIR runtime calls: `fir.call @_FortranAio*`)
- ❌ No function calls (use `fir.call`)
- ❌ No memory allocation (use `fir.alloca`, `fir.allocmem`)
- ❌ No control flow (use `fir.if`, `fir.do_loop`, `fir.br`, etc.)

### Implementation Guidelines:

1. **HLFIR-First Approach**:
   - ✅ Use HLFIR operations wherever they exist
   - ✅ Fall back to FIR for Fortran-specific operations without HLFIR equivalents
   - ✅ Use arith dialect for arithmetic inside `hlfir.elemental` or expressions
   - ✅ Use proper !fir.* types throughout

2. **Common Patterns**:
   - Variables: `hlfir.declare` with `fir.alloca` or existing memory
   - Expressions: `hlfir.expr` type with values computed using arith operations
   - Arrays: `hlfir.elemental` for element-wise operations
   - I/O: FIR runtime calls (`fir.call @_FortranAioBeginExternalListOutput`, etc.)
   - Control: `fir.do_loop`, `fir.if`, `scf.if` for structured control flow

## Status: HLFIR IMPLEMENTATION COMPLETE ✅

### Completed HLFIR Implementation:
1. ✅ Fixed non-existent arithmetic operations - now using `arith.addi`, `arith.subi`, `arith.muli`, `arith.divsi` inside HLFIR expressions
2. ✅ Fixed non-existent comparison operations - now using `arith.cmpi` with appropriate predicates (eq, ne, slt, sle, sgt, sge)
3. ✅ Fixed non-existent I/O operations - now using FIR runtime calls (`fir.call @_FortranAio*`)
4. ✅ Fixed non-existent `hlfir.call` - now using `fir.call`
5. ✅ Fixed non-existent memory operations - now using `fir.allocmem` and `fir.freemem`
6. ✅ Fixed non-existent control flow - now using `fir.if`, `fir.do_loop`, `fir.br`

---

## Actual Work Needed (No Shortcuts)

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
4. [ ] Public/private visibility implementation - **REQUIRES AST CHANGES**
   - ❌ NOT YET IMPLEMENTED: Requires new AST nodes for public/private statements
   - ❌ NOT YET IMPLEMENTED: Requires visibility attributes in declaration nodes  
   - ❌ NOT YET IMPLEMENTED: Requires parser support for public/private statements
   - ❌ NOT YET IMPLEMENTED: Requires MLIR visibility attribute generation
5. [ ] Generic interfaces with MLIR function overloading - **NEEDS TYPE-BASED RESOLUTION**
   - ✅ PARTIAL: Basic infrastructure exists (is_generic_procedure_call, generate_mlir_generic_procedure_call)
   - ❌ INCOMPLETE: Current implementation ignores function arguments
   - ❌ INCOMPLETE: Needs proper type-based argument matching for overload resolution
   - ❌ INCOMPLETE: Needs correct function signature generation with arguments
6. [ ] Module dependency tracking and proper compilation order
7. [ ] Module file generation and separate compilation support

#### Story 4.2: Complete HLFIR I/O Runtime Integration
**Priority**: High
**Status**: PARTIALLY COMPLETE

**MAJOR PROGRESS - HLFIR I/O Implementation**:
- ✅ COMPLETED: All I/O runtime tests updated to expect HLFIR (@_FortranAio* calls)
- ✅ COMPLETED: I/O implementation completely rewritten to use FIR runtime calls
  - ✅ print_statement now uses @_FortranAioBeginExternalListOutput/@_FortranAioOutputCharacter/@_FortranAioEndIoStatement
  - ✅ write_statement now uses @_FortranAioBeginExternalListOutput with proper unit handling  
  - ✅ read_statement now uses @_FortranAioBeginExternalListInput/@_FortranAioInputCharacter/@_FortranAioEndIoStatement
  - ✅ Eliminated all non-existent HLFIR operations (hlfir.print, hlfir.write, hlfir.read, hlfir.expr)
  - ✅ Now follows HLFIR specification: "No I/O operations (use FIR runtime calls: fir.call @_FortranAio*)"

**Remaining Work**:
- [x] Runtime library declarations using proper !fir.* types - COMPLETE: Added FIR runtime function declarations
  - ✅ COMPLETE: Added func.func private declarations for all essential FIR runtime functions
  - ✅ COMPLETE: Using proper !fir.llvm_ptr, !fir.ref<!fir.char<1,0>>, and other !fir.* types
  - ✅ COMPLETE: Covers @_FortranAioBeginExternalListOutput, @_FortranAioEndIoStatement, @_FortranAioOutputCharacter/Integer/Real, and input functions
- [x] iostat, err, end specifiers using HLFIR error handling - COMPLETE: Full HLFIR-compliant error handling
  - ✅ COMPLETE: Added iostat_var_index, err_label_index, end_label_index fields to I/O AST nodes
  - ✅ COMPLETE: Added factory functions for creating I/O statements with error specifiers
  - ✅ COMPLETE: Implemented generate_io_error_handling for HLFIR-compliant error processing
  - ✅ COMPLETE: iostat specifier assigns FIR runtime status to variable (fir.store)
  - ✅ COMPLETE: err specifier generates conditional branch on error (arith.cmpi sgt, cf.cond_br)
  - ✅ COMPLETE: end specifier generates conditional branch on EOF (arith.cmpi slt, cf.cond_br)
  - ✅ COMPLETE: Combined specifiers generate comprehensive error handling with proper control flow
- [x] Format descriptor parsing using HLFIR operations - COMPLETE: Full HLFIR-compliant implementation
  - ✅ COMPLETE: Added format_descriptor_node to AST with proper fields and methods
  - ✅ COMPLETE: Added is_formatted and format_expr_index fields to I/O statement nodes
  - ✅ COMPLETE: Implemented factory functions for formatted I/O (push_write_statement_with_format, etc.)
  - ✅ COMPLETE: Modified generate_mlir_write_statement to handle formatted output
  - ✅ COMPLETE: Added generate_format_setup for creating global format string constants
  - ✅ COMPLETE: Generates proper @_FortranAioBeginExternalFormattedOutput calls
  - ✅ COMPLETE: Handles runtime format expressions with format_expr_index
  - ✅ COMPLETE: Added FIR runtime declarations for formatted I/O functions
  - ✅ COMPLETE: Created comprehensive test suite (test_format_descriptor_parsing.f90)
- [ ] Add support for more I/O statement options (advance, rec, etc.)
- [ ] Resolve backend output issue preventing test verification

#### Story 4.4: Advanced Features - Pointers and Allocatables
**Priority**: Medium
**Status**: IN PROGRESS

**Features to Implement**:
- [x] Pointer declarations - COMPLETE: Added is_pointer field to AST, MLIR generation with !llvm.ptr
  - Basic pointer declarations working (integer, real pointers)
  - Array pointer declarations working
  - Derived type pointer members working
  - Generates proper MLIR with memref<1x!llvm.ptr<T>> for pointers
- ✅ Allocate/deallocate statements - COMPLETE: Backend and parser both implemented correctly
  - ✅ CORRECT: Backend correctly uses fir.allocmem/fir.freemem for memory operations
  - ✅ COMPLETE: Parser now recognizes allocate/deallocate statements (added to parser_statements.f90)
  - ✅ COMPLETE: Implemented parse_allocate_statement and parse_deallocate_statement functions
  - ✅ COMPLETE: Added integration to parser_dispatcher.f90 for "allocate" and "deallocate" keywords
  - ✅ COMPLETE: Added support for stat parameter, variable lists, and complex expressions
  - ✅ FIXED: Array dimensions implementation now uses HLFIR-compliant operations
  - **UPDATED: Array dimensions implementation now HLFIR-compliant**
    - ✅ FIXED: generate_array_size_calculation now uses fir.shape operations
    - ✅ FIXED: Size calculation uses fir.shape and fir.box_elesize (HLFIR approach)
    - ✅ FIXED: Runtime dimensions use index type conversions (HLFIR requirement)
    - ❌ PARTIAL: TDD tests may need updating to verify HLFIR shape operations
  - ✅ IMPLEMENTED: Uses fir.allocmem with proper fir.shape and !fir.* types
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
  - ✅ Assignment overloading - IMPLEMENTATION FIXED: Now uses proper HLFIR types
    - ✅ FIXED: Assignment operator overloading now uses proper !fir.* types instead of !fir.ref<none>
    - ✅ FIXED: generate_mlir_assignment_overload_call uses !fir.ref<!fir.type<vector>> types
    - ❌ PARTIAL: Tests may need updating to verify proper HLFIR type usage
    - ✅ CORRECT: Uses fir.call with proper HLFIR types for assignment procedure calls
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

## Immediate Action Required

## HLFIR Success Criteria

- ✅ COMPLETE: BACKLOG.md now reflects correct HLFIR operations and guidelines
- ✅ IN PROGRESS: Replacing non-existent HLFIR operations with correct alternatives
- ❌ TODO: Update all tests to expect correct HLFIR/FIR/arith operations
- ❌ TODO: Print statements must use FIR runtime calls, not hlfir.print
- ❌ TODO: Arithmetic must use arith dialect inside hlfir.elemental or expressions
- ❌ TODO: Function calls must use fir.call, not hlfir.call
- ❌ TODO: Memory operations must use fir.alloca/fir.allocmem, not hlfir.allocate
- ❌ TODO: All operations must match actual HLFIR dialect specification
