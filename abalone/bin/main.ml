open Abalone.Board
open Abalone.Game
open Abalone.Game_view

let matrix = init

let () = display ({board = matrix; player = Player 1})