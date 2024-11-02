open Board

(* Player (number,pawns) | Bot pawns *)
type player = Player of int*int | Bot of int
type play = Push of {coord : coordinate; dir : direction} | Pull of {coord : coordinate; count : int; allyDir : direction; finalDir : direction}
type error = IllegalMove of string | BadCoordinate of string

type game_state = {
  gameBoard : box array array;
  players : player * player;
  round : int
}
type game_view  = {
  playerBoard : box array array;
  player : player
}

type outcome = Next of game_state
            |Error of error
            |Endgame of player



(*=============TODO=============*)
(*Bien definir les fonction (les changer d'endroits si necessaire)*)

val switchView : game_state -> player -> game_view
val makePush : player -> play -> game_state -> outcome
val makePull : player -> play -> game_state -> outcome

(*val act : player -> play -> box array array -> bool*)

(* 
val view : game_state -> player -> game_view
val display : game_view -> unit
val act : player -> play -> game_state
val bot : game_view -> play
*)