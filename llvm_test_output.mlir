module {
  // Optimization enabled
    func.func @main() {
      %1 = memref.alloca() : memref<i32>
      return
    }
  // Apply optimization passes:
  // - Constant folding
  // - Dead code elimination
  // - Loop optimization
}
