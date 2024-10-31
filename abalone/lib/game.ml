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

(*Fonctions permettant de réaliser un pull*)

(** Permet de vérifier si on peut effectuer un 'push' depuis la coordonnée actuelle.
    @param matrix La matrice représentant le jeu
    @param c Les coordonnées du point actuel.
    @param direction La direction vers lequel on veut réaliser le 'push'
    @param countAlly Accumulateur permettant de compter le nombre d'allié.
    @param countEnnemy Accumulateur permettant de compter le nombre d'ennemi.
    @param playerNumber Valeur représentant le joueur actuel.
    @return Un boolean permettant de savoir si on peut effecteur le 'push'.
*)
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

(** Permet de réaliser un 'push' si possible depuis la coordonnée actuelle.
    @param matrix La matrice représentant le jeu
    @param c Les coordonnées du point actuel.
    @param direction La direction vers lequel on veut réaliser le 'push'
    @param playerNumber Valeur représentant le joueur actuel.
    @return Un outcome retournant soit l'état de notre matrice si le 'push' à pu se réaliser avec succès et une erreur sinon.
*)
let makePush matrix c direction playerNumber = 
  if not (canPush matrix c direction 0 0 playerNumber) then Error (IllegalMove "Il est interdit de faire ce coup")
  else 
    let rec move matrix c direction current =
      if isOutOfBoard c matrix then Next {board = matrix}
      else
        let temp = matrix.(c.hx).(c.hy) in
        matrix.(c.hx).(c.hy) <- current;
        if temp = Box 0 then Next {board = matrix} else move matrix (nextCoordinate c direction) direction temp;
    in move matrix c direction Null

(*Fonctions permettant de réaliser un push*)

(** Permet de vérifier si on peut effectuer un 'pull' depuis la coordonnée actuelle.
    @param matrix La matrice représentant le jeu
    @param c Les coordonnées du point actuel.
    @param count Le nombre de pion qu'on veut bouger
    @param allyDir La direction vers lequel se trouve les pions alliés.
    @param finalDir La direction vers lequel on veut bouger le(s) pion(s).
    @param playerNumber Valeur représentant le joueur actuel.
    @return Un boolean permettant de savoir si on peut effecteur le 'pull'.
*)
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

(** Permet de réaliser un 'pull' si possible depuis la coordonnée actuelle.
    @param matrix La matrice représentant le jeu
    @param c Les coordonnées du point actuel.
    @param direction La direction vers lequel on veut réaliser le 'pull'
    @param playerNumber Valeur représentant le joueur actuel.
    @return Un outcome retournant soit l'état de notre matrice si le 'pull' à pu se réaliser avec succès et une erreur sinon.
*)
let makePull matrix c count allyDir finalDir playerNumber =
  if not (canPull matrix c count allyDir finalDir playerNumber) then Error (IllegalMove "Il est interdit de faire ce coup")
  else
    let rec move matrix c count allyDir finalDir =
      if count = 0 then Next {board = matrix} else
        let newPos = nextCoordinate c finalDir in
        matrix.(newPos.hx).(newPos.hy) <- matrix.(c.hx).(c.hy);
        matrix.(c.hx).(c.hy) <- Box 0;
        move matrix (nextCoordinate c allyDir) (count-1) allyDir finalDir
    in move matrix c count allyDir finalDir

(*Probleme de typage obliger de preciser game state*)
(*
let view (state : game_state)  (player : player)  = 
  { board = Array.map Array.copy state.board ; player = player;}
*)