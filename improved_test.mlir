module {
  // Optimization enabled
    func.func @main() {
      %1 = fir.alloca i32 {bindc_name = "x"}
      %2 = arith.constant 42 : i32
      // Store operation
      return
    }
  // Apply optimization passes:
  // - Constant folding
  // - Dead code elimination
  // - Loop optimization
}
