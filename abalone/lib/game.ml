open Board

type game_state = {
  board : int array array;
}

type game_view = {
  board : int array array;
}

type coordinate = Board.coordinate
type direction = Board.direction

type player = Player of int | Bot
type play = Push of {coord : coordinate; dir : direction} | Move of {coord : coordinate; numb : int; allyDir : direction; finalDir : direction}
type error = IllegalMove of string | BadCoordinate of string

type outcome = Next of game_state
            |Error of error
            |Endgame of player

let rec canPush matrix c direction countAlly countEnnemy playerNumber =
  if not (isValid c matrix) && not (isOutOfBoard c matrix) then false else
    if isOutOfBoard c matrix then 
      if countEnnemy = 0 then false else
        if countAlly > 0 && countAlly > countEnnemy then true
        else false
    else
    match (matrix.(c.hx).(c.hy)) with
    |Box 0 -> if (countAlly <= 3 && ((countAlly = 0 && countEnnemy = 0) || countAlly > countEnnemy)) then true else false
    |Box a when a = playerNumber -> if countEnnemy > 0 then false else (true && canPush matrix (nextCoordinate c direction) direction (countAlly + 1) countEnnemy playerNumber)
    |_ -> true && canPush matrix (nextCoordinate c direction) direction countAlly (countEnnemy+1) playerNumber

let rec canPull matrix c count allyDir finalDir playerNumber=
  match matrix.(c.hx).(c.hy) with
  |Null -> false
  |Box a when a != playerNumber -> false
  |_ -> 
    if count = 0 then true else
      let newPos = nextCoordinate c finalDir in
      if not (isValid c matrix) && not (isOutOfBoard c matrix) then false else
        match matrix.(newPos.hx).(newPos.hy) with
        |Box 0 -> true && canPull matrix (nextCoordinate c allyDir) (count-1) allyDir finalDir playerNumber
        |_ -> false