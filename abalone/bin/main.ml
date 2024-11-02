open Abalone.Board
open Abalone.Game
open Abalone.Game_view


let clear () = let _ = Sys.command "clear" in ()

let red = "\x1b[31m"
let green = "\x1b[32m"
let blue = "\x1b[34m"

let bold = "\x1b[1m"
let reset = "\x1b[0m"

let errorValue = bold ^ red ^ "Valeur incorrecte" ^ reset
(*let error s = bold ^ red ^ s ^ reset*)

let pushText = bold ^ green ^ "(1) Push" ^ reset
let pullText = bold ^ blue ^ "(2) Pull" ^ reset

let upLeftText = bold ^ "(1) Up Left\n" ^ reset
let upRightText = bold ^ "(2) Up Right\n" ^ reset
let leftText = bold ^ "(3) Left\n" ^ reset
let rightText = bold ^ "(4) Right\n" ^ reset
let downLeftPushText = bold ^ "(5) Down Left\n" ^ reset
let downRightPushText = bold ^ "(6) Down Right\n" ^ reset

let directionText = upLeftText ^ " " ^ upRightText ^ " " ^ leftText ^ " " ^ rightText ^ " " ^ downLeftPushText ^ " " ^ downRightPushText

let coordinateText view =
  display view;
  print_string ("Choisissez des coordonnées (En commençant par la ligne et ensuite par la colonne) : ");
  let value = read_line() in
  stringToCoordinate value

let directionText view preMessage=
  display view;
  print_string ("Choissiez la direction : \n" ^ directionText ^ "\n" ^ bold ^ green ^ preMessage ^ reset ^ " : ");
  let value = read_line () in
  stringToDirection value

let numberText view =
  display view;
  print_string ("Combien de pion souhaitez-vous pull ? (minimum 1 et maximum 3) : ");
  let value = read_line() in
  match value with
  |"1" -> Some 1
  |"2" -> Some 2
  |"3" -> Some 3
  |_ -> None

let rec makeState () =
  print_string "Comment souhaitez-vous jouer au jeu ?\n(1) Co-op (2) Bot : ";
  let value = read_line () in
  if value = "1" then {gameBoard = init value; players = ((Player (1, 0)), (Player (2, 0)))}
  else if value = "2" then {gameBoard = init value; players = ((Player (1, 0)), Bot 0)}
  else (
    clear ();
    print_endline errorValue;
    makeState ();
  )

let rec mainMenu state view =
  display view;
  print_string ("Quel action souhaitez vous faires ?\n" ^ pushText ^ " " ^ pullText ^ ": ");
  let value = read_line () in
  if value = "1" then (
    clear ();
    let coord = coordinateText view in match coord with
    |None -> (
      clear();
      print_endline errorValue;
      mainMenu state view;
    )
    |Some c -> (
      let dir = directionText view "Direction voulue" in match dir with
      |None -> (
        clear();
        print_endline errorValue;
        mainMenu state view;
      )
      |Some d -> (
        let play = Push {coord = c; dir = d} in
        let outcome = makePush view.player play state in
        match outcome with
        |Error _ -> (
          clear();
          print_endline errorValue; (*À changer*)
          mainMenu state view;
        )
        |Next s -> (
          clear();
          mainMenu s (switchView s view.player);
        )
        |Endgame _ -> (
          clear();
          mainMenu state view;
        )
      )
    )
  )
  else if value = "2" then (
    clear ();
    let coord = coordinateText view in match coord with
    |None -> (
      clear();
      print_endline errorValue;
      mainMenu state view;
    )
    |Some c -> (
      let numb = numberText view in match numb with
      |None -> (
          clear();
          print_endline errorValue;
          mainMenu state view;
        )
      |Some n -> (
        let dir = if n = 1 then Some Right else directionText view "Direction des alliés" in match dir with
        |None -> (
          clear();
          print_endline errorValue;
          mainMenu state view;
        )
        |Some aD -> (
          let dir = directionText view "Direction voulue" in match dir with
          |None -> (
            clear();
            print_endline errorValue;
            mainMenu state view;
          )
          |Some fD -> (
            let play = Pull {coord = c; count = n; allyDir = aD; finalDir = fD} in
            let outcome = makePull view.player play state in
            match outcome with
            |Error _ -> (
              clear();
              print_endline errorValue; (*À changer*)
              mainMenu state view;
            )
            |Next s -> (
              clear();
              mainMenu s (switchView s view.player);
            )
            |Endgame _ -> (
              clear();
              mainMenu state view;
            )
          )
        )
      )
    )
  )
  else (
    clear ();
    print_endline errorValue;
    mainMenu state view;
  )

let () =
  clear ();

  let state = makeState () in
  let (a,_) = state.players in
  let view = {playerBoard = state.gameBoard; player = a} in

  mainMenu state view