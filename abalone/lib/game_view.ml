open Game
open Board

let null_space (row) = 
  let rec aux_null_space row i = 
    if i >= Array.length row then () else
      match row.(i) with 
      |Null -> Printf.printf "  "; aux_null_space row (i+1)
      |_ -> aux_null_space row (i+1)
              
  in aux_null_space row 0


  let printBoxPlayer player = 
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

    Array.iteri (fun rowCount row  -> 
      let letter = Char.chr (rowCount + Char.code 'A') in
        Printf.printf " %c  " letter;
        null_space row; (*Espace pour creer la forme hexagonale*)
        
        Array.iter (fun elem -> 
            match elem with 
            | Null ->  () (*N'affiche rien si ce n'est pas une case du jeu*)
            | Box player -> printBoxPlayer player
          ) row;
        print_newline ();print_newline () (* Saute 2 lignes par esthetisme *)
      ) board
  in
  print_board (getBoardByView view);
  let player = getPlayer view in
  let value = getPlayerValue player in
  if value = 3 then (Printf.printf "Joueur : BOT; "; Printf.printf "Pions restant : %d\n" (getRemaining player))
  else Printf.printf "Joueur : %d; " value; Printf.printf "Pions restant : %d\n" (getRemaining player)
  





