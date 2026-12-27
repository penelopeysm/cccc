open! Core

let%expect_test "add" =
  let prog = {|
int main(void) {
  return 2 + 3;
}
|} in
  let output = Cccc.For_testing.run prog in
  print_s [%sexp (output : Cccc.For_testing.output)];
  [%expect {| ((exit_or_signal (Error (Exit_non_zero 5))) (stdout "") (stderr "")) |}]
;;

let%expect_test "sub" =
  let prog = {|
int main(void) {
  return 4 - 1;
}
|} in
  let output = Cccc.For_testing.run prog in
  print_s [%sexp (output : Cccc.For_testing.output)];
  [%expect {| ((exit_or_signal (Error (Exit_non_zero 3))) (stdout "") (stderr "")) |}]
;;

let%expect_test "mul" =
  let prog = {|
int main(void) {
  return 4 * 30;
}
|} in
  let output = Cccc.For_testing.run prog in
  print_s [%sexp (output : Cccc.For_testing.output)];
  [%expect {| ((exit_or_signal (Error (Exit_non_zero 120))) (stdout "") (stderr "")) |}]
;;

let%expect_test "div" =
  let prog = {|
int main(void) {
  return 5/2;
}
|} in
  let output = Cccc.For_testing.run prog in
  print_s [%sexp (output : Cccc.For_testing.output)];
  [%expect {| ((exit_or_signal (Error (Exit_non_zero 2))) (stdout "") (stderr "")) |}]
;;

let%expect_test "divide by 0" =
  let prog = {|
int main(void) {
  return 1/0;
}
|} in
  let output = Cccc.For_testing.run prog in
  print_s [%sexp (output : Cccc.For_testing.output)];
  [%expect {| ((exit_or_signal (Error (Signal sigfpe))) (stdout "") (stderr "")) |}]
;;
