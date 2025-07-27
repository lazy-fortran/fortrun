module {
  func.func @main() -> i32 {
    %exit_code = arith.constant 0 : i32
    return %exit_code : i32
  }
}
EOF < /dev/null
