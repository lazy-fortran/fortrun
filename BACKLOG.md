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

## Status: HLFIR IMPLEMENTATION IN PROGRESS 🚧

### Current Issues to Fix:
1. ❌ Non-existent operations: `hlfir.add`, `hlfir.sub`, `hlfir.mul`, `hlfir.div`, etc.
2. ❌ Non-existent operations: `hlfir.eq`, `hlfir.ne`, `hlfir.lt`, `hlfir.le`, `hlfir.gt`, `hlfir.ge`
3. ❌ Non-existent operations: `hlfir.print`, `hlfir.write`, `hlfir.read`
4. ❌ Non-existent operations: `hlfir.call` (should be `fir.call`)
5. ❌ Non-existent operations: `hlfir.allocate`, `hlfir.deallocate`
6. ❌ Non-existent operations: `hlfir.if`, `hlfir.goto`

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
4. [ ] Public/private visibility implementation
5. [ ] Generic interfaces with MLIR function overloading
6. [ ] Module dependency tracking and proper compilation order
7. [ ] Module file generation and separate compilation support

#### Story 4.2: Complete HLFIR I/O Runtime Integration
**Priority**: High
**Status**: PARTIALLY COMPLETE

**Remaining Work**:
- [ ] All I/O runtime tests updated to expect HLFIR
- [ ] Runtime library declarations using proper !fir.* types
- [ ] iostat, err, end specifiers using HLFIR error handling
- [ ] Format descriptor parsing using HLFIR operations
- [ ] Add support for more I/O statement options (advance, rec, etc.)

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
