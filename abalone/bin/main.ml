open Abalone.Board
open Abalone.Game
open Abalone.Game_view

let matrix = init

let () = display ({playerBoard = matrix; player = Player (1,0)})