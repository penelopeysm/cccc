open! Core
open Cccc

let prog = {|
int main(void) {
  return 2;
}
|}

let%expect_test "test" =
  let ast = Parse.parse_exn (Lexing.from_string prog) in
  print_s [%sexp (ast : Ast.t)];
  [%expect
    {|
    (Programme
     (entry
      (Function (name (Identifier (name main)))
       (body (Return (return_value (IntLiteral (value 2))))))))
    |}]
;;
