open OUnit2
open Abalone.Board
open QCheck
(*Test QCheck*)

(**
*@param min Valeur minimum generable (incluse)
*@param max Valeur maximum generable (incluse)
*@return Un generateur d'entier qui generera que des entiers entre min et max
*)
let boundedGen min max =
  QCheck.make
    ~print:Print.int
    (Gen.(--) min max)

(*Test de String to Coordinate via qcheck*)
let testQCheckStringToCoordinate =
  Test.make
    ~count:100
    ~name:"TestQcheckQtringToCoordinate"
    (list_of_size (QCheck.Gen.int_range 1 3) (boundedGen 63 125))
    (fun lst ->
      try 
        (* Construction de la chaîne à partir de la liste *)
        match List.length lst with
        | 2 -> 
            (* Construction de la chaîne de test *)
            let first_char = Char.chr (List.nth lst 0) in
            let second_num = (List.nth lst 1) mod 10 in
            let test_string = String.make 1 first_char ^ Int.to_string second_num in
            (* Vérification que le caractère est dans la plage valide (A-I ou a-i) *)
            let is_valid_char = 
              (first_char >= 'A' && first_char <= 'I') ||
              (first_char >= 'a' && first_char <= 'i')
            in
            if not is_valid_char then
              stringToCoordinate test_string = None
            else 
              (match stringToCoordinate test_string with
               | Some coord -> 
                   let offset c = 
                     match c with 
                     | 'A' -> 4
                     | 'a' -> 4
                     | 'B' -> 3 
                     | 'b' -> 3
                     | 'C' -> 2 
                     | 'c' -> 2
                     | 'D' -> 1 
                     | 'd' -> 1
                     | _ -> 0 
                   in
                   let start = if (first_char >= 'A' && first_char <= 'I') then 'A' else 'a' in
                   let res = 
                    matrixToHexa (Char.code first_char - Char.code start) 
                    (Char.code test_string.[1]- Char.code '0' - 1 + offset first_char) in
                   res = coord
               | None -> false)
        | _ -> stringToCoordinate ( Int.to_string ((List.nth lst 0) mod 10)) = None
      with 
      | Failure _ ->((List.nth lst 0) mod 10) = 9
      | _ -> false
    )
(*Test qcheck pour stringDirection*)
let testStringDirection = 
  (*Test pour s'assurer que les input font les bon cas en cas de changement de la methode*)
  Test.make 
  ~count:1000
  ~name:"testStringDirection"
  (small_nat)
  (fun x -> let num = x mod 10 in
    let value = (
      match num with
      |1 -> Some UpLeft
      |2 -> Some UpRight
      |3-> Some Left
      |4-> Some Right
      |5-> Some DownLeft
      |6-> Some DownRight
      |_ -> None ) in 
      try stringToDirection  (Int.to_string num) = value with
        |Failure _ -> true
        | _ -> false
      )
let testHexaToMatrixQCheck = 
  (*Test heaxToMatrix via QCheck*)
  Test.make 
  ~count:10000
  ~name:"TestHexaToMatrix"
  (pair (small_nat) (small_nat))
  (fun (a,b)-> (a,b)=hexaToMatrix(matrixToHexa a b))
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
  run_test_tt_main t;ignore (QCheck_runner.run_tests ~verbose:true [testStringDirection;testQCheckStringToCoordinate;testHexaToMatrixQCheck])