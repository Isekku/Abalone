type game_state = {
  board : int array array;
}
type game_view  = {
  board : int array array;
}
type direction = UpLeft | UpRight | Left | Right | DownLeft | DownRight 

type player = Player of int | Bot
type play = Push of int*int*direction | Move of int*int*int*direction*direction 
type error = IllegalMove of string | BadCoordinate of string

type outcome = Next of game_state
            |Error of error
            |Endgame of player

val view : game_state -> player -> game_view
val display : game_view -> unit
val act : player -> play -> game_state
val bot : game_view -> play