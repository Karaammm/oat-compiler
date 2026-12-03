declare void @ll_puts(i8*)

@gstr = global [5 x i8] c"abcd\00"

define i64 @program(i64 %argc, i8** %argv) {
  %p = getelementptr [5 x i8], [5 x i8]* @gstr, i32 0, i32 3
  call void @ll_puts(i8* %p)
  ret i64 0
}
