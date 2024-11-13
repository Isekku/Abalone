open OUnit2
open Abalone.Board

let test_hexaToMatrix _ =
  assert_equal (2, 3) (hexaToMatrix (matrixToHexa 2 3))

let test_isValid _ =
  let matrix = Array.make_matrix 9 9 Null in
  matrix.(2).(3) <- Box 1;
  assert_equal true (isValid (matrixToHexa 2 3) matrix);
  assert_equal false (isValid (matrixToHexa 1 1) matrix)

let test_isOutOfBoard _ =
  let matrix = Array.make_matrix 9 9 (Box 0) in
  matrix.(2).(3) <- Null;
  assert_equal true (isOutOfBoard (matrixToHexa 2 3) matrix);
  assert_equal false (isOutOfBoard (matrixToHexa 1 1) matrix)

let test_stringToCoordinate _ =
  assert_equal (Some (matrixToHexa 0 7)) (stringToCoordinate "A4");
  assert_equal None (stringToCoordinate "Z9");
  assert_raises (Failure "Retour au menu principal") (fun () -> stringToCoordinate "9")

let test_stringToDirection _ =
  assert_equal (Some UpLeft) (stringToDirection "1");
  assert_equal (Some DownRight) (stringToDirection "6");
  assert_equal None (stringToDirection "7");
  assert_raises (Failure "Retour au menu principal") (fun () -> stringToDirection "9")

let test_nextCoordinate _ =
  assert_equal (matrixToHexa 1 2) (nextCoordinate (matrixToHexa 2 2) UpLeft);
  assert_equal (matrixToHexa 2 3) (nextCoordinate (matrixToHexa 2 2) Right)

let test_getBox _ =
  let matrix = Array.make_matrix 9 9 Null in
  matrix.(2).(3) <- Box 1;
  assert_equal (Some (Box 1)) (getBox matrix (matrixToHexa 2 3));
  assert_equal None (getBox matrix (matrixToHexa 10 10))

let test_getX _ =
  assert_equal 2 (getX (matrixToHexa 2 3))

let test_getY _ =
  assert_equal 3 (getY (matrixToHexa 2 3))

let test_getCoordinate _ =
  assert_equal (2, 3) (getCoordinate (matrixToHexa 2 3))

let t =
  "Test Abalone" >::: [
    "test_hexaToMatrix" >:: test_hexaToMatrix;
    "test_isValid" >:: test_isValid;
    "test_isOutOfBoard" >:: test_isOutOfBoard;
    "test_stringToCoordinate" >:: test_stringToCoordinate;
    "test_stringToDirection" >:: test_stringToDirection;
    "test_nextCoordinate" >:: test_nextCoordinate;
    "test_getBox" >:: test_getBox;
    "test_getX" >:: test_getX;
    "test_getY" >:: test_getY;
    "test_getCoordinate" >:: test_getCoordinate;
  ]

let () =
  run_test_tt_main t