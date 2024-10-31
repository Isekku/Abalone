open Board

(* Player (number,pawns) | Bot pawns *)
type player = Player of int*int | Bot of int
type play = Push of int*int*direction | Move of int*int*int*direction*direction 
type player = Player of int | Bot
type play = Push of {coord : coordinate; dir : direction} | Pull of {coord : coordinate; numb : int; allyDir : direction; finalDir : direction}
type error = IllegalMove of string | BadCoordinate of string

type game_state = {
  board : box array array;
  players : player * player
}
type game_view  = {
  board : box array array;
  player : player
}

type outcome = Next of game_state
            |Error of error
            |Endgame of player



(*=============TODO=============*)
(*Bien definir les fonction (les changer d'endroits si necessaire)*)

val makePush : box array array -> coordinate -> direction -> int -> outcome
val makePull : box array array -> coordinate -> int -> direction -> direction -> int -> outcome

(*val act : player -> play -> box array array -> bool*)

(* 
val view : game_state -> player -> game_view
val display : game_view -> unit
val act : player -> play -> game_state
val bot : game_view -> play
*)