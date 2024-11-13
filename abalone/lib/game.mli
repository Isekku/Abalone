open Board

(* Player (number,pawns) | Bot pawns *)
type player
type play
type error

type game_state
type game_view

type outcome = Next of game_state
            |Error of error
            |Endgame of player


(*=============TODO=============*)
(*Bien définir les fonction (les changer d'endroits si nécessaire)*)

val switchView : game_state -> player -> game_view
val makePush : player -> play -> game_state -> outcome
val makePull : player -> play -> game_state -> outcome

(*val act : player -> play -> box array array -> bool*)
val getPlayerValue : player -> int
val getRemaining : player -> int

val makePushPlay : coordinate -> direction -> play
val makePullPlay : coordinate -> int -> direction -> direction -> play

val getBoardByView : game_view -> box array array

val getBoardByState : game_state -> box array array

val getPlayers : game_state -> player*player
val getPlayer : game_view -> player

val getRound : game_state -> int

val isPlayerBox : box -> player -> bool
val allyIsPresent : game_view -> coordinate -> direction -> int -> player -> bool

val getView : game_state -> player -> game_view
val getNewState : game_state -> int -> game_state

val getErrorMessage : error -> string

val initState : player*player -> string -> game_state
val initPlayer : int -> player

val bot : game_view -> play

(*
val view : game_state -> player -> game_view
val display : game_view -> unit
val act : player -> play -> game_state

*)