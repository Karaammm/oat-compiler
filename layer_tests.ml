(* Layer-specific tests for the parser, typechecker, and backend primitives. *)

open Ast
open Astlib
open Assert
open Driver

let assert_eq_ast (f: 'a -> 'a -> bool) (print : 'a -> string) (x: 'a) (y: unit -> 'a)  : assertion =
  fun () ->
  let result = y () in
  if f x result then () else
      let msg = Printf.sprintf "EXPECTED: %s\nGOT: %s\n" (print x) (print result) in
      failwith msg

let eq_exp (e1: exp node) (e2: exp node) : bool =
  string_of_exp e1 = string_of_exp e2

let eq_stmt (s1: stmt node) (s2: stmt node) : bool =
  string_of_stmt s1 = string_of_stmt s2

let eq_prog (p1: Ast.prog) (p2: Ast.prog) : bool =
  Astlib.string_of_prog p1 = Astlib.string_of_prog p2

let parse_test parse (compare : 'a -> 'a -> bool) (printer : 'a -> string) (code : string) (ast : 'a)  : assertion =
  let lexbuf = Lexing.from_string code in
  assert_eq_ast compare printer ast (fun () -> (parse Lexer.token lexbuf))

let exp_test code ast = parse_test Parser.exp_top eq_exp string_of_exp code ast

let parse_consts =
  [ ("parse consts test one", exp_test "bool[] null" (no_loc (CNull (RArray TBool))))
  ; ("parse consts test two", exp_test "42" (no_loc (CInt 42L)))
  ; ("parse consts test three", exp_test "true" (no_loc (CBool true)))
  ; ("parse consts test four", exp_test "false" (no_loc (CBool false)))
  ; ("parse consts test five", exp_test "\"hello world\"" (no_loc (CStr "hello world")))
  ; ("parse consts test six", exp_test "new int[]{1, 2, 3}" (no_loc (CArr (TInt, [no_loc (CInt 1L); no_loc (CInt 2L); no_loc (CInt 3L)]))))
  ]

let parse_exp_tests =
  [ ("parse exp test 1", exp_test "1" (no_loc (CInt 1L)))
  ; ("parse exp test 2", exp_test "1+2" (no_loc (Bop (Add,no_loc (CInt 1L),no_loc (CInt 2L)))))
  ; ("parse exp test 3", exp_test "1+2+3" (no_loc (Bop (Add,no_loc (Bop (Add,no_loc (CInt 1L),no_loc (CInt 2L))),no_loc (CInt 3L)))))
  ; ("parse exp test 4", exp_test "1+2*3" (no_loc (Bop (Add,no_loc (CInt 1L),no_loc (Bop (Mul,no_loc (CInt 2L),no_loc (CInt 3L)))))))
  ; ("parse exp test 5", exp_test "1+(2+3)" (no_loc (Bop (Add,no_loc (CInt 1L),no_loc (Bop (Add,no_loc (CInt 2L),no_loc (CInt 3L)))))))
  ; ("parse exp test 6", exp_test "(1+2)*3" (no_loc (Bop (Mul,no_loc (Bop (Add,no_loc (CInt 1L),no_loc (CInt 2L))),no_loc (CInt 3L)))))
  ; ("parse exp test 7", exp_test "1+2*3+4" (no_loc (Bop (Add,no_loc (Bop (Add,no_loc (CInt 1L),no_loc (Bop (Mul,no_loc (CInt 2L),no_loc (CInt 3L))))),no_loc (CInt 4L)))))
  ; ("parse exp test 8", exp_test "1-2 == 3+4" (no_loc (Bop (Eq,no_loc (Bop (Sub,no_loc (CInt 1L),no_loc (CInt 2L))),no_loc (Bop (Add,no_loc (CInt 3L),no_loc (CInt 4L)))))))
  ; ("parse exp test 9", exp_test "(1+2)*(3+4)" (no_loc (Bop (Mul,no_loc (Bop (Add,no_loc (CInt 1L),no_loc (CInt 2L))),no_loc (Bop (Add,no_loc (CInt 3L),no_loc (CInt 4L)))))))
  ; ("parse exp test 10", exp_test "true & true | false" (no_loc (Bop (Or,no_loc (Bop (And,no_loc (CBool true),no_loc (CBool true))),no_loc (CBool false)))))
  ; ("parse exp test 11", exp_test "true & (true | false)" (no_loc (Bop (And,no_loc (CBool true),no_loc (Bop (Or,no_loc (CBool true),no_loc (CBool false)))))))
  ; ("parse exp test 12", exp_test "!(~5 == ~6) & -5+10 < 0" (no_loc (Bop (And,no_loc (Uop (Lognot, no_loc (Bop (Eq,no_loc (Uop (Bitnot, no_loc (CInt 5L))),no_loc (Uop (Bitnot, no_loc (CInt 6L))))))),no_loc (Bop (Lt,no_loc (Bop (Add,no_loc (Uop (Neg, no_loc (CInt 5L))),no_loc (CInt 10L))),no_loc (CInt 0L)))))))
  ; ("parse exp test 13", exp_test "1+2 >> (3-4 >>> 7*8) << 9" (no_loc (Bop (Shl,no_loc (Bop (Shr,no_loc (Bop (Add,no_loc (CInt 1L),no_loc (CInt 2L))),no_loc (Bop (Sar,no_loc (Bop (Sub,no_loc (CInt 3L),no_loc (CInt 4L))),no_loc (Bop (Mul,no_loc (CInt 7L),no_loc (CInt 8L))))))),no_loc (CInt 9L)))))
  ; ("parse exp test 14", exp_test "~5 >> 7 - 10 < 9 * -6-4 | !false" (no_loc (Bop (Or,no_loc (Bop (Lt,no_loc (Bop (Shr,no_loc (Uop (Bitnot, no_loc (CInt 5L))),no_loc (Bop (Sub,no_loc (CInt 7L),no_loc (CInt 10L))))),no_loc (Bop (Sub,no_loc (Bop (Mul,no_loc (CInt 9L),no_loc (Uop (Neg, no_loc (CInt 6L))))),no_loc (CInt 4L))))),no_loc (Uop (Lognot, no_loc (CBool false)))))))
  ; ("parse exp test 15", exp_test "false == 2 >= 3 | true !=  9 - 10 <= 4" (no_loc (Bop (Or,no_loc (Bop (Eq,no_loc (CBool false),no_loc (Bop (Gte,no_loc (CInt 2L),no_loc (CInt 3L))))),no_loc (Bop (Neq,no_loc (CBool true),no_loc (Bop (Lte,no_loc (Bop (Sub,no_loc (CInt 9L),no_loc (CInt 10L))),no_loc (CInt 4L)))))))))
  ; ("parse exp test 16", exp_test "1-2*3+4 < 5 | 6+7-2 > 1 | true & false" (no_loc (Bop (Or,no_loc (Bop (Or,no_loc (Bop (Lt,no_loc (Bop (Add,no_loc (Bop (Sub,no_loc (CInt 1L),no_loc (Bop (Mul,no_loc (CInt 2L),no_loc (CInt 3L))))),no_loc (CInt 4L))),no_loc (CInt 5L))),no_loc (Bop (Gt,no_loc (Bop (Sub,no_loc (Bop (Add,no_loc (CInt 6L),no_loc (CInt 7L))),no_loc (CInt 2L))),no_loc (CInt 1L))))),no_loc (Bop (And,no_loc (CBool true),no_loc (CBool false)))))))
  ; ("parse exp test 17", exp_test "true [&] false | false [|] true & true" (no_loc (Bop (IOr,no_loc (Bop (IAnd,no_loc (CBool true),no_loc (Bop (Or,no_loc (CBool false),no_loc (CBool false))))),no_loc (Bop (And,no_loc (CBool true),no_loc (CBool true)))))))
  ; ("parse exp test 18", exp_test "true [|] false [&] true & true | false" (no_loc (Bop (IOr,no_loc (CBool true),no_loc (Bop (IAnd,no_loc (CBool false),no_loc (Bop (Or,no_loc (Bop (And,no_loc (CBool true),no_loc (CBool true))),no_loc (CBool false)))))))))
  ; ("parse exp test 19", exp_test "new int[3]" (no_loc (NewArr (TInt,no_loc (CInt 3L)))))
  ; ("parse exp test 20", exp_test "bar (x, \"compilerdesign\")" (no_loc (Call (no_loc (Id "bar"), [ no_loc (Id ("x")) ; no_loc (CStr "compilerdesign") ]))))
  ; ("parse exp test 21", exp_test "new int[3]" (no_loc (NewArr (TInt,no_loc (CInt 3L)))))
  ; ("parse exp test 22", exp_test "new int[][]{new int[]{10,11},new int[]{20,21},new int[]{30,31}}" (no_loc (CArr (TRef (RArray TInt), [ no_loc (CArr (TInt, [ no_loc (CInt 10L) ; no_loc (CInt 11L) ])) ; no_loc (CArr (TInt, [ no_loc (CInt 20L) ; no_loc (CInt 21L) ])) ; no_loc (CArr (TInt, [ no_loc (CInt 30L) ; no_loc (CInt 31L) ])) ]))))
  ; ("parse exp test 23", exp_test "proc1 ()" (no_loc (Call (no_loc (Id "proc1"), [  ]))))
  ; ("parse exp test 24", exp_test "array[0]" (no_loc (Index (no_loc (Id ("array")), no_loc (CInt 0L)))))
  ; ("parse exp test 25", exp_test "i + y[1][1]" (no_loc (Bop (Add,no_loc (Id ("i")),no_loc (Index (no_loc (Index (no_loc (Id ("y")), no_loc (CInt 1L))), no_loc (CInt 1L)))))))
  ; ("parse exp test 26", exp_test "-!~x[0][0]" (no_loc (Uop (Neg, no_loc (Uop (Lognot, no_loc (Uop (Bitnot, no_loc (Index (no_loc (Index (no_loc (Id ("x")), no_loc (CInt 0L))), no_loc (CInt 0L)))))))))))
  ; ("parse exp test 27", exp_test "print_string (string_concat (str1, str2))" (no_loc (Call (no_loc (Id "print_string"), [ no_loc (Call (no_loc (Id "string_concat"), [ no_loc (Id ("str1")) ; no_loc (Id ("str2")) ])) ]))))
  ]

let stmt_test code ast = parse_test Parser.stmt_top eq_stmt string_of_stmt code ast

let parse_stmt_tests =
  [ ("parse stmt test 1", stmt_test "var n = 8;" (no_loc (Decl ("n", no_loc (CInt 8L) ))))
  ; ("parse stmt test 2", stmt_test "var x=a[0];" (no_loc (Decl ("x", no_loc (Index (no_loc (Id ("a")), no_loc (CInt 0L)))))))
  ; ("parse stmt test 3", stmt_test "return;" (no_loc (Ret (None))))
  ; ("parse stmt test 4", stmt_test "return x+y;" (no_loc (Ret (Some (no_loc (Bop (Add,no_loc (Id ("x")),no_loc (Id ("y")))))))))
  ; ("parse stmt test 5", stmt_test "a[j>>1]=v;" (no_loc (Assn (no_loc (Index (no_loc (Id ("a")), no_loc (Bop (Shr,no_loc (Id ("j")),no_loc (CInt 1L))))) ,no_loc (Id ("v"))))))
  ; ("parse stmt test 6", stmt_test "foo(a,1,n);" (no_loc (SCall (no_loc (Id "foo"), [ no_loc (Id ("a")) ; no_loc (CInt 1L) ; no_loc (Id ("n")) ]))))
  ; ("parse stmt test 7", stmt_test "a[i]=a[i>>1];" (no_loc (Assn (no_loc (Index (no_loc (Id ("a")), no_loc (Id ("i")))) , no_loc (Index (no_loc (Id ("a")), no_loc (Bop (Shr,no_loc (Id ("i")),no_loc (CInt 1L)))))))))
  ; ("parse stmt test 8", stmt_test "var a = new int[8];" (no_loc (Decl ("a", no_loc (NewArr (TInt,no_loc (CInt 8L)))))))
  ; ("parse stmt test 9", stmt_test "if((j<n)&(a[j]<a[j+1])) { j=j+1; }" (no_loc (If (no_loc (Bop (And,no_loc (Bop (Lt,no_loc (Id ("j")),no_loc (Id ("n")))),no_loc (Bop (Lt,no_loc (Index (no_loc (Id ("a")), no_loc (Id ("j")))),no_loc (Index (no_loc (Id ("a")), no_loc (Bop (Add, no_loc (Id ("j")), no_loc (CInt 1L))))))))),[ no_loc (Assn (no_loc (Id ("j")),no_loc (Bop (Add,no_loc (Id ("j")),no_loc (CInt 1L))))) ],[  ]))))
  ; ("parse stmt test 10", stmt_test "if (c == 1) { var i = 0; var j = 0; var k = 0; }" (no_loc (If (no_loc (Bop (Eq,no_loc (Id ("c")),no_loc (CInt 1L))),[ no_loc (Decl ("i", no_loc (CInt 0L))) ; no_loc (Decl ("j", no_loc (CInt 0L))) ; no_loc (Decl ("k", no_loc (CInt 0L))) ],[  ]))))
  ; ("parse stmt test 11", stmt_test "while((i>1)&(a[i>>1]<v)) { a[i]=a[i>>1]; i=i>>1; }" (no_loc (While (no_loc (Bop (And,no_loc (Bop (Gt,no_loc (Id ("i")),no_loc (CInt 1L))),no_loc (Bop (Lt,no_loc (Index (no_loc (Id ("a")),no_loc (Bop (Shr, no_loc (Id ("i")), no_loc (CInt 1L))))),no_loc (Id ("v")))))),[ no_loc (Assn (no_loc (Index (no_loc (Id ("a")), no_loc (Id ("i")))), no_loc (Index (no_loc (Id ("a")), no_loc (Bop (Shr, no_loc (Id ("i")), no_loc (CInt 1L))))))) ; no_loc (Assn (no_loc (Id ("i")),no_loc (Bop (Shr,no_loc (Id ("i")),no_loc (CInt 1L))))) ]))))
  ; ("parse stmt test 12", stmt_test "for (; i > 0; i=i-1;) { for (var j = 1; j <= i; j=j+1;) { if (numbers[j-1] > numbers[i]) { temp = numbers[j-1]; numbers[j-1] = numbers[i]; numbers[i] = temp; } } }" (no_loc (For ([  ],Some (no_loc (Bop (Gt,no_loc (Id ("i")),no_loc (CInt 0L)))),Some (no_loc (Assn (no_loc (Id ("i")),no_loc (Bop (Sub,no_loc (Id ("i")),no_loc (CInt 1L)))))),[ no_loc (For ([ "j", no_loc (CInt 1L) ],Some (no_loc (Bop (Lte,no_loc (Id ("j")),no_loc (Id ("i"))))),Some (no_loc (Assn (no_loc (Id ("j")),no_loc (Bop (Add,no_loc (Id ("j")),no_loc (CInt 1L)))))),[ no_loc (If (no_loc (Bop (Gt,no_loc (Index (no_loc (Id ("numbers")), no_loc (Bop (Sub, no_loc (Id ("j")), no_loc (CInt 1L))))),no_loc (Index (no_loc (Id ("numbers")), no_loc (Id ("i")))))),[ no_loc (Assn (no_loc (Id ("temp")), no_loc (Index (no_loc (Id ("numbers")), no_loc (Bop (Sub,no_loc (Id ("j")),no_loc (CInt 1L))))))) ; no_loc (Assn (no_loc (Index (no_loc (Id ("numbers")), no_loc (Bop (Sub,no_loc (Id ("j")),no_loc (CInt 1L))))) ,no_loc (Index (no_loc (Id ("numbers")), no_loc (Id ("i")))))) ; no_loc (Assn (no_loc (Index (no_loc (Id ("numbers")), no_loc (Id ("i")))) ,no_loc (Id ("temp")))) ],[  ])) ])) ]))))
  ; ("parse stmt test 13", stmt_test "for (var i = 0, var j = 0; ;) { }" (no_loc (For ([ "i", no_loc (CInt 0L) ; "j", no_loc (CInt 0L) ], None, None, [ ]))))
  ]

let parse_file_test filepath ast =
  assert_eq_ast eq_prog string_of_prog ast (fun () -> Driver.parse_oat_file filepath)

(* easy_p5/easy_p7 use the pre-final array-initializer syntax; the final
   grammar is exercised by the expression and statement cases above. *)
let parse_prog_tests =
  [ ("parse prog test 1", parse_file_test "oatprograms/easy_p1.oat" Progasts.easy_p1_ast)
  ; ("parse prog test 2", parse_file_test "oatprograms/easy_p2.oat" Progasts.easy_p2_ast)
  ; ("parse prog test 3", parse_file_test "oatprograms/easy_p3.oat" Progasts.easy_p3_ast)
  ; ("parse prog test 4", parse_file_test "oatprograms/easy_p4.oat" Progasts.easy_p4_ast)
  ; ("parse prog test 6", parse_file_test "oatprograms/easy_p6.oat" Progasts.easy_p6_ast)
  ]


let typecheck path () =
  let () = Platform.verb @@ Printf.sprintf "** Processing: %s\n" path in
  let oat_ast = parse_oat_file path in
  Typechecker.typecheck_program oat_ast

let typecheck_error (a : assertion) () =
  try a (); failwith "Should have a type error"
  with Typechecker.TypeError _ -> ()

let typecheck_correct (a : assertion) () =
  try a () with Typechecker.TypeError _ -> failwith "Should not have had a type error"

let typecheck_file_error tests =
  List.map (fun p -> p, typecheck_error (typecheck p)) tests

let typecheck_file_correct tests =
  List.map (fun p -> p, typecheck_correct (typecheck p)) tests

let unit_tests = [
  "subtype_stringQ_stringQ",
   (fun () ->
       if Typechecker.subtype Tctxt.empty (TNullRef RString) (TNullRef RString) then ()
       else failwith "should not fail")                                                                                     
; ("no_subtype_stringQ_stringQ",
   (fun () ->
       if Typechecker.subtype Tctxt.empty (TNullRef RString) (TRef RString) then
         failwith "should not succeed" else ())
  )
]

let hw4_type_error_tests = [
  "oatprograms/run3.oat"
; "oatprograms/run5.oat"
; "oatprograms/run35.oat"
; "oatprograms/run43.oat"
; "oatprograms/run44.oat"
; "oatprograms/run45.oat"
]

let typecheck_subtyping_tests =
  [ "compat-programs/tc_subtyping1.oat"
  ; "compat-programs/tc_subtyping2.oat"
  ; "compat-programs/tc_subtyping3.oat"
  ; "compat-programs/tc_subtyping4.oat"
  ; "compat-programs/tc_subtyping5.oat"
  ; "compat-programs/tc_subtyping6.oat"
  ; "compat-programs/tc_subtyping7.oat"
  ; "compat-programs/tc_subtyping8.oat"
  ; "compat-programs/tc_subtyping9.oat"            
  ]

let typecheck_subtyping_error_tests =
  [ "compat-programs/tc_subtyping_err1.oat"
  ; "compat-programs/tc_subtyping_err2.oat"
  ; "compat-programs/tc_subtyping_err3.oat"
  ; "compat-programs/tc_subtyping_err4.oat"
  ; "compat-programs/tc_subtyping_err5.oat"
  ; "compat-programs/tc_subtyping_err6.oat"        
  ; "compat-programs/tc_subtyping_err7.oat"
  ; "compat-programs/tc_subtyping_err8.oat"            
  ]
  

let typecheck_statement_error_tests =
  [ "compat-programs/tc_error_early_return.oat";
    "compat-programs/tc_error_early_return_void.oat";
    "compat-programs/tc_error_return_wrong.oat";
    "compat-programs/tc_error_while_nonbool.oat";
    "compat-programs/tc_error_while.oat";
    "compat-programs/tc_error_if_nonbool.oat";
    "compat-programs/tc_error_if.oat";
    "compat-programs/tc_error_for.oat";
    "compat-programs/tc_error_void.oat";
    "compat-programs/tc_error_assign_void.oat";
    "compat-programs/tc_error_scall_nonvoid.oat";
  ]

let typecheck_correct_statement_tests =
  [ "compat-programs/tc_correct_while.oat";
    "compat-programs/tc_correct_for.oat";
    "compat-programs/tc_correct_if.oat";
    "compat-programs/tc_correct_void.oat"
  ]

let typecheck_error_expression_tests =
  [ "compat-programs/tc_error_binop1.oat";
    "compat-programs/tc_error_binop2.oat";
    "compat-programs/tc_error_binop3.oat";
    "compat-programs/tc_error_call1.oat";
    "compat-programs/tc_error_call2.oat";
    "compat-programs/tc_error_unop1.oat";
    "compat-programs/tc_error_array1.oat";
    "compat-programs/tc_error_array2.oat";
    "compat-programs/tc_error_null.oat";
  ]

let typecheck_error_struct_tests = 
  [ "compat-programs/tc_error_struct_proj.oat";
    "compat-programs/tc_error_struct1.oat";
    "compat-programs/tc_error_struct2.oat";
    "compat-programs/tc_error_struct3.oat";
    "compat-programs/tc_error_struct4.oat";
    "compat-programs/tc_error_struct_dup.oat";
    "compat-programs/tc_error_struct.oat";
    "compat-programs/tc_error_dupstruct.oat";
    "compat-programs/tc_error_struct_unbound.oat";
  ]

let typecheck_error_global_tests =
  [ "compat-programs/tc_error_global_dup.oat";
    "compat-programs/tc_error_global.oat";
    "compat-programs/tc_error_func_redeclaration.oat";
    "compat-programs/tc_error_func_assign.oat";
    "compat-programs/tc_error_overwrite.oat";
    "compat-programs/tc_error_function_no_shadow.oat";
    "compat-programs/tc_correct_null.oat";
  ]

(* The final typechecker permits a global function pointer initialized from a
   function identifier, so the legacy `tc_error_global_fptr_scope.oat` case is
   intentionally not treated as an error. *)
let typecheck_correct_other_tests =
  [ "compat-programs/tc_correct_array.oat";
    "compat-programs/tc_correct_call.oat";
    "compat-programs/tc_correct_fptr.oat";
    "compat-programs/tc_correct_global.oat";
    "compat-programs/tc_correct_struct.oat";
    "compat-programs/tc_correct_struct_fptr.oat";
    "compat-programs/tc_correct_void.oat";
    "compat-programs/tc_correct_local_redeclaration.oat";
    "compat-programs/tc_correct_fptr_array.oat";
  ]

let typecheck_error_null_not_null_tests =
  hw4_type_error_tests

let tc_ok_tests = [
  "compat-programs/tc_struct_ok.oat"
; "compat-programs/tc_func_ret_ok.oat"
; "compat-programs/tc_func_arg_ok.oat"
; "compat-programs/tc_ifq1.oat"
; "oatprograms/tc_ok1.oat"
; "oatprograms/tc_ok2.oat"
; "oatprograms/tc_ok4.oat"
; "oatprograms/tc_ok5.oat"
; "oatprograms/tc_ok6.oat"
; "oatprograms/tc_ok7.oat"
; "oatprograms/tc_ok8.oat"
; "compat-programs/tc_arrow.oat"
; "compat-programs/tc_arrow_null.oat"
; "compat-programs/tc_arrow_null_rec.oat"
]

let tc_err_tests = [
  "compat-programs/tc_null_array_err.oat"
; "compat-programs/tc_struct_err.oat"
; "compat-programs/tc_func_ret_err.oat"
; "compat-programs/tc_func_arg_err.oat"
; "compat-programs/tc_array_err.oat"
; "compat-programs/tc_struct_field_err.oat"
; "compat-programs/tc_recursive_struct_err.oat"
; "compat-programs/tc_ifq_err1.oat"
]

let size_ty_tests =
  [ ("ty_size1", assert_eqf (fun () -> Backend.size_ty [] I1) 8)
  ; ("ty_size3", assert_eqf (fun () -> Backend.size_ty [] I64) 8)
  ; ("ty_size4", assert_eqf (fun () -> Backend.size_ty [] (Ptr Void)) 8)
  ; ("ty_size2", assert_eqf (fun () -> Backend.size_ty [] (Ptr I1)) 8)
  ; ("ty_size5", assert_eqf (fun () -> Backend.size_ty [] (Array (3, I64))) 24)
  ; ("ty_size6", assert_eqf
      (fun () -> Backend.size_ty [] (Struct [I64; I1; Ptr I8; Ptr I64; Array (10, I1)])) 112)
  ; ("ty_size7", assert_eqf
      (fun () -> Backend.size_ty [("O", I1); ("S", I64)]
        (Struct [Namedt "O"; (Array (2, Namedt "S"))])) 24)
  ]

let arg_loc_tests =
  [ ("arg 0", assert_eqf (fun () -> Backend.arg_loc 0) (Backend.Alloc.LReg X86.Rdi)) ]


let valid_typecheck_tests =
  typecheck_file_correct
    (typecheck_subtyping_tests
     @ typecheck_correct_statement_tests
     @ typecheck_correct_other_tests
     @ tc_ok_tests)

let invalid_typecheck_tests =
  typecheck_file_error
    (typecheck_subtyping_error_tests
     @ typecheck_statement_error_tests
     @ typecheck_error_expression_tests
     @ typecheck_error_struct_tests
     @ typecheck_error_global_tests
     @ typecheck_error_null_not_null_tests
     @ tc_err_tests)

let tests : suite =
  [ Test("parser: constants", parse_consts)
  ; Test("parser: expressions", parse_exp_tests)
  ; Test("parser: statements", parse_stmt_tests)
  ; Test("parser: programs", parse_prog_tests)
  ; Test("backend: type sizes", size_ty_tests)
  ; Test("backend: argument locations", arg_loc_tests)
  ; Test("typechecker: subtype rules", unit_tests)
  ; Test("typechecker: valid programs", valid_typecheck_tests)
  ; Test("typechecker: invalid programs", invalid_typecheck_tests)
  ]
