module {
    func.func @main() {
      %1 = memref.alloca() : memref<i32>
      %2 = arith.constant 42 : i32
      memref.store %2, %1[] : memref<i32>
      return
    }
}
