open Game
open Board

let null_space (row) = 
  let rec aux_null_space row i = 
    if i >= Array.length row then () else
      match row.(i) with 
      |Null -> Printf.printf "  "; aux_null_space row (i+1)
      |_ -> aux_null_space row (i+1)
              
  in aux_null_space row 0


(*In: view 
Out: Unit, affiche dans le terminal le plateau *)
let display view = 
  let print_board (board : box array array) : unit =
    Array.iter (fun row  -> 
        null_space row; (*Espace pour creer la forme hexagonale*)
        Array.iter (fun elem -> 
            match elem with 
            | Null ->  () (*N'affiche rien si ce n'est pas une case du jeu*)
            | Box 0 -> Printf.printf " .  "   (* Affiche . si Box 0 (car vide )*)
            | Box player -> Printf.printf " %d  " player  (* Affiche le numéro du joueur *)
          ) row;
        print_newline ();print_newline () (* Saute 2 lignes par esthetisme *)
      ) board
  in
  print_board view.playerBoard;
  match view.player with 
    |Bot pawns -> Printf.printf "Joueur : BOT; "; Printf.printf "Pions restant : %d\n" pawns
    |Player (number,pawns) -> Printf.printf "Joueur : %d; " number; Printf.printf "Pions restant : %d\n" pawns
  





