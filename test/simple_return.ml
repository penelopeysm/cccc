open! Core

let%expect_test "return 0" =
  let prog = {|
int main(void) {
  return 0;
}
|} in
  let output = Cccc.For_testing.run prog in
  print_s [%sexp (output : Cccc.For_testing.output)];
  [%expect {| ((exit_or_signal (Ok ())) (stdout "") (stderr "")) |}]
;;

let%expect_test "return constant" =
  let prog = {|
int main(void) {
  return 2;
}
|} in
  let output = Cccc.For_testing.run prog in
  print_s [%sexp (output : Cccc.For_testing.output)];
  [%expect {| ((exit_or_signal (Error (Exit_non_zero 2))) (stdout "") (stderr "")) |}]
;;
