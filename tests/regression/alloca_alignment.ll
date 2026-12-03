define i64 @program(i64 %argc, i8** %argv) {
  %p = alloca i64
  store i64 7, i64* %p
  %v = load i64, i64* %p
  ret i64 %v
}
