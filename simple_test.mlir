module {
  // Optimization enabled
    func.func @main() {
      %1 = arith.constant implicit none : !fir.char<1>
      func.func @simple() {
        return
      }
      %2 = fir.alloca i32 {bindc_name = "x"}
      %3 = arith.constant 42 : i32
      // Store operation
      %4 = arith.constant !ERROR: Unexpected keyword 'end' in expression : !fir.char<1>
      return
    }
  // Apply optimization passes:
  // - Constant folding
  // - Dead code elimination
  // - Loop optimization
}
