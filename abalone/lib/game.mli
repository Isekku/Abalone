type coordinate
type direction = UpLeft | UpRight | Left | Right | DownLeft | DownRight 
type box

type game_state = {
  board : box array array;
}
type game_view  = {
  board : box array array;
}

type player = Player of int | Bot
type play = Push of {coord : coordinate; dir : direction} | Pull of {coord : coordinate; numb : int; allyDir : direction; finalDir : direction}
type error = IllegalMove of string | BadCoordinate of string

type outcome = Next of game_state
            |Error of error
            |Endgame of player

val makePush : coordinate -> direction -> play
val makePull : coordinate -> int -> direction -> direction -> play

(*val act : player -> play -> box array array -> bool*)

(* val view : game_state -> player -> game_view
val display : game_view -> unit
val act : player -> play -> game_state
val bot : game_view -> play
*)