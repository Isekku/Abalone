open Game
open Board

let null_space row =
  let rec aux_null_space row i =
    if i >= Array.length row then ()
    else
      match row.(i) with
      | Null ->
          Printf.printf "  ";
          aux_null_space row (i + 1)
      | _ -> aux_null_space row (i + 1)
  in

  aux_null_space row 0

let printBoxPlayer player glow =
  if glow && player != 0 then Printf.printf "\x1b[93m\x1b[1m %d \x1b[0m " player
  else
    match player with
    | 1 -> Printf.printf "\x1b[34m %d \x1b[0m " player
    | 2 -> Printf.printf "\x1b[32m %d \x1b[0m " player
    | 3 -> Printf.printf "\x1b[33m %d \x1b[0m " player
    | _ -> Printf.printf " .  "

(*In: view
  Out: Unit, affiche dans le terminal le plateau *)
let display view =
  print_newline ();
  print_newline ();
  let print_board (board : box array array) : unit =
    print_newline ();

    Array.iteri
      (fun rowCount row ->
        let letter = Char.chr (rowCount + Char.code 'A') in
        Printf.printf " %c  " letter;
        null_space row;

        (*Espace pour creer la forme hexagonale*)
        Array.iter
          (fun elem ->
            match elem with
            | Null -> () (*N'affiche rien si ce n'est pas une case du jeu*)
            | Box player -> printBoxPlayer player false)
          row;
        print_newline ();
        print_newline () (* Saute 2 lignes par esthetisme *))
      board
  in
  print_board (getBoardByView view);
  let player = getPlayer view in
  let value = getPlayerValue player in
  if value = 3 then (
    Printf.printf "Joueur : BOT; ";
    Printf.printf "Pions restant : %d\n" (getRemaining player))
  else Printf.printf "Joueur : %d; " value;
  Printf.printf "Pions restant : %d\n" (getRemaining player)

let displayWithCoordinate view c =
  print_newline ();
  print_newline ();
  let print_board (board : box array array) : unit =
    print_newline ();

    Array.iteri
      (fun rowCount row ->
        let letter = Char.chr (rowCount + Char.code 'A') in
        Printf.printf " %c  " letter;
        null_space row;

        (*Espace pour creer la forme hexagonale*)
        Array.iteri
          (fun colCount elem ->
            match elem with
            | Null -> () (*N'affiche rien si ce n'est pas une case du jeu*)
            | Box player ->
                if getX c = rowCount && getY c = colCount then
                  printBoxPlayer player true
                else printBoxPlayer player false)
          row;
        print_newline ();
        print_newline () (* Saute 2 lignes par esthetisme *))
      board
  in
  print_board (getBoardByView view);
  let player = getPlayer view in
  let value = getPlayerValue player in
  if value = 3 then (
    Printf.printf "Joueur : BOT; ";
    Printf.printf "Pions restant : %d\n" (getRemaining player))
  else Printf.printf "Joueur : %d; " value;
  Printf.printf "Pions restant : %d\n" (getRemaining player)

let displayWithDirection view c count dir =
  let c2 = nextCoordinate c dir in
  let c3 = nextCoordinate c2 dir in
  print_newline ();
  print_newline ();
  let print_board (board : box array array) : unit =
    print_newline ();

    Array.iteri
      (fun rowCount row ->
        let letter = Char.chr (rowCount + Char.code 'A') in
        Printf.printf " %c  " letter;
        null_space row;

        (*Espace pour creer la forme hexagonale*)
        Array.iteri
          (fun colCount elem ->
            match elem with
            | Null -> () (*N'affiche rien si ce n'est pas une case du jeu*)
            | Box player ->
                let bool = 
                  (getX c = rowCount && getY c = colCount)
                  || (count >= 2 && getX c2 = rowCount && getY c2 = colCount)
                  || (count >= 3 && getX c3 = rowCount && getY c3 = colCount) in
                printBoxPlayer player bool)
          row;
        print_newline ();
        print_newline () (* Saute 2 lignes par esthetisme *))
      board
  in
  print_board (getBoardByView view);
  let player = getPlayer view in
  let value = getPlayerValue player in
  if value = 3 then (
    Printf.printf "Joueur : BOT; ";
    Printf.printf "Pions restant : %d\n" (getRemaining player))
  else Printf.printf "Joueur : %d; " value;
  Printf.printf "Pions restant : %d\n" (getRemaining player)
