module {
  func.func @main() -> i32 {
    %0 = llvm.mlir.constant(0 : i32) : i32
    return %0 : i32
  }
}
EOF && mlir-translate --mlir-to-llvmir test2.mlir -o test2.ll && cat test2.ll < /dev/null
