type game_state = {
  board : int array array;
}
type game_view  = {
  board : int array array;
}

type coordinate
type direction

type player = Player of int | Bot
type play = Push of {coord : coordinate; dir : direction} | Move of {coord : coordinate; numb : int; allyDir : direction; finalDir : direction}
type error = IllegalMove of string | BadCoordinate of string

type outcome = Next of game_state
            |Error of error
            |Endgame of player


(* val view : game_state -> player -> game_view
val display : game_view -> unit
val act : player -> play -> game_state
val bot : game_view -> play
*)