open Board

(* Player (number,pawns) | Bot pawns *)
type player = Player of int * int | Bot of int

type play =
  | Push of { coord : coordinate; dir : direction }
  | Pull of {
      coord : coordinate;
      count : int;
      allyDir : direction;
      finalDir : direction;
    }

type error = IllegalMove of string (*| BadCoordinate of string*)
let maxRound = 50

type game_state = {
  gameBoard : box array array;
  players : player * player;
  round : int;
}

type game_view = { playerBoard : box array array; player : player }
type outcome = Next of game_state | Error of error | Endgame of player

(** Permet de décrémenter le point d'un joueur en particulier s'il est présent dans un couple de joueurs
    @param players La liste des joueurs.
    @param player Le joueur auquel on veut incrémenter d'un point son score.
    @return Le nouveau couple de joueurs avec les points incrémenté si besoin.
*)
let getView state player =
  { playerBoard = Array.map Array.copy state.gameBoard; player }

let decrementPoint players player =
  match players with
  | a, b when a = player -> (
      match b with
      | Bot c -> (a, Bot (c - 1))
      | Player (c, d) -> (a, Player (c, d - 1)))
  | a, b when b = player -> (
      match a with
      | Bot c -> (Bot (c - 1), b)
      | Player (c, d) -> (Player (c, d - 1), b))
  | _ -> players

(**Fonction permettant d'échanger le joueur actuel
  @param state Etat du jeu actuel.
  @param player Joueur actuel.
  @return Le nouvel état du jeu avec le suivant si le joueur actuel se trouve dans l'état du jeu précédent et le même état sinon.
*)
let switchView state player =
  match state.players with
  | a, b when a = player -> { playerBoard = state.gameBoard; player = b }
  | a, b when b = player -> { playerBoard = state.gameBoard; player = a }
  | _ ->
      print_string "testostérone";
      { playerBoard = state.gameBoard; player }

(** Donne le nombre de pions restants d'un joueurs
    @param player
    @return int (Nombre de pions)
**)
let remainingPawns player =
  match player with Bot pawns -> pawns | Player (_, pawns) -> pawns

(** Vérifie si la partie est fini
    @param game_state
    @param int
    @return outcome (Le joueur gagnant ou le prochain état de jeu)
**)
let isGameOver state maxround =
  let p1, p2 = state.players in
  if state.round > maxround then  
    (if remainingPawns p1 > remainingPawns p2 then Endgame p1 
    else Endgame p2 )
  else if remainingPawns p1 <= 8 then Endgame p2 (*on regarde si le joueur il lui reste 8 pions ca veut dire que il a perdu car il commence avec 14*)
  else if remainingPawns p2 <= 8 then Endgame p1(*et il perd si il a perdu 6 pieces*)
  else Next state

(*Fonctions permettant de réaliser un pull*)

(** Permet de vérifier si on peut effectuer un 'push' depuis la coordonnée actuelle.
    @param view La vue du jeu
    @param c La coordonnée du point actuel.
    @param direction La direction vers lequel on veut réaliser le 'push'
    @param countAlly Accumulateur permettant de compter le nombre d'allié.
    @param countEnemy Accumulateur permettant de compter le nombre d'ennemi.
    @param playerNumber Valeur représentant le joueur actuel.
    @return Un boolean permettant de savoir si on peut effecteur le 'push'.
*)
let rec canPush view c direction countAlly countEnemy playerNumber =
  if (not (isValid c view.playerBoard)) && not (isOutOfBoard c view.playerBoard)
  then false
  else if isOutOfBoard c view.playerBoard then
    if countEnemy = 0 then false
    else if countAlly > 0 && countAlly > countEnemy && countAlly <= 3 then true
    else false
  else
    match view.playerBoard.(getX c).(getY c) with
    | Box 0 ->
        if
          countAlly <= 3
          && ((countAlly = 0 && countEnemy = 0) || countAlly > countEnemy)
        then true
        else false
    | Box a when a = playerNumber ->
        if countEnemy > 0 then false
        else
          true
          && canPush view
               (nextCoordinate c direction)
               direction (countAlly + 1) countEnemy playerNumber
    | _ ->
        true
        && canPush view
             (nextCoordinate c direction)
             direction countAlly (countEnemy + 1) playerNumber

(** Permet de réaliser un 'push' si possible depuis la coordonnée actuelle.
    @param player Le joueur actuel
    @param play Le coup réaliser par le joueur actuelle
    @param state L'état actuelle de notre jeu (contenant le plateau de jeu et les joueurs)
    @return Un outcome retournant soit l'état de notre matrice si le 'push' à pu se réaliser avec succès et une erreur sinon.
*)
let makePush player play state =
  match play with
  | Pull _ ->
      Error (IllegalMove "Erreur code : Essayer de faire un pull avec un push")
  | Push a ->
      let can_push =
        match player with
        | Bot _ -> canPush (getView state player) a.coord a.dir 0 0 3
        | Player (b, _) -> canPush (getView state player) a.coord a.dir 0 0 b
      in
      if not can_push then
        Error (IllegalMove "Vous ne pouvez pas réaliser de push")
      else
        let rec move matrix c direction current =
          if isOutOfBoard c matrix then
            isGameOver
              {
                gameBoard = matrix;
                players = decrementPoint state.players player;
                round = state.round;
              }
              maxRound
          else
            let temp = matrix.(getX c).(getY c) in
            matrix.(getX c).(getY c) <- current;
            if temp = Box 0 then
              isGameOver
                {
                  gameBoard = matrix;
                  players = state.players;
                  round = state.round;
                }
                maxRound
            else move matrix (nextCoordinate c direction) direction temp
        in
        move state.gameBoard a.coord a.dir (Box 0)

(*Fonctions permettant de réaliser un push*)

(** Permet de vérifier si on peut effectuer un 'pull' depuis la coordonnée actuelle.
    @param state L'état actuelle de notre jeu (contenant le plateau de jeu et les joueurs)
    @param c Les coordonnées du point actuel.
    @param count Le nombre de pion qu'on veut bouger
    @param allyDir La direction vers lequel se trouve les pions alliés.
    @param finalDir La direction vers lequel on veut bouger le(s) pion(s).
    @param playerNumber Valeur représentant le joueur actuel.
    @return Un boolean permettant de savoir si on peut effecteur le 'pull'.
*)
let rec canPull state c count allyDir finalDir playerNumber =
  if count = 0 then true else
  match state.gameBoard.(getX c).(getY c) with
  |Null -> false
  |Box a when a != playerNumber -> false
  |_ ->
      let newPos = nextCoordinate c finalDir in
      if not (isValid newPos state.gameBoard) || isOutOfBoard newPos state.gameBoard then false else
        match state.gameBoard.(getX newPos).(getY newPos) with
        |Box 0 -> true && canPull state (nextCoordinate c allyDir) (count-1) allyDir finalDir playerNumber
        |_ -> false

(** Permet de réaliser un 'push' si possible depuis la coordonnée actuelle.
    @param player Le joueur actuel
    @param play Le coup réaliser par le joueur actuelle
    @param state L'état actuelle de notre jeu (contenant le plateau de jeu et les joueurs)
    @return Un outcome retournant soit l'état de notre matrice si le 'push' à pu se réaliser avec succès et une erreur sinon.
*)
let makePull player play state =
  match play with
  | Push _ ->
      Error (IllegalMove "Erreur code : Essayer de faire un push avec un pull")
  | Pull a ->
      let can_pull =
        match player with
        | Bot _ -> canPull state a.coord a.count a.allyDir a.finalDir 3
        | Player (b, _) -> canPull state a.coord a.count a.allyDir a.finalDir b
      in
      if not can_pull then
        Error (IllegalMove "Il est interdit de faire ce coup")
      else
        let rec move matrix c count allyDir finalDir =
          if count = 0 then
            isGameOver
              {
                gameBoard = matrix;
                players = state.players;
                round = state.round;
              }
              maxRound
          else
            let newPos = nextCoordinate c finalDir in
            matrix.(getX newPos).(getY newPos) <- matrix.(getX c).(getY c);
            matrix.(getX c).(getY c) <- Box 0;
            move matrix (nextCoordinate c allyDir) (count - 1) allyDir finalDir
        in
        move state.gameBoard a.coord a.count a.allyDir a.finalDir


let act player play state =
  match play with
  |Push _ -> makePush player play state
  |Pull _ -> makePull player play state
let getPlayerValue player = match player with Bot _ -> 3 | Player (a, _) -> a
let getRemaining player = match player with Bot a -> a | Player (_, a) -> a
let makePushPlay c direc = Push { coord = c; dir = direc }

let makePullPlay c numb dir1 dir2 =
  Pull { coord = c; count = numb; allyDir = dir1; finalDir = dir2 }

let getBoardByView view = Array.map Array.copy view.playerBoard
let getBoardByState state = Array.map Array.copy state.gameBoard
let getPlayers state = state.players
let getPlayer view = view.player
let getRound state = state.round

let rec allyIsPresent view c d n player =
  n = 0 || 
  match getBox (getBoardByView view) c with
  |None -> false
  |Some a -> if getPlayerValue player = getBoxValue a then true && allyIsPresent view (nextCoordinate c d) d (n-1) player else false

let getNewState state r =
  {
    gameBoard = Array.map Array.copy state.gameBoard;
    players = state.players;
    round = r;
  }

let getErrorMessage error =
  match error with
  (*|BadCoordinate s -> "Erreur sur la coordonnées : " ^ s ^ "."*)
  | IllegalMove s -> "Erreur lors de l'exécution de l'action : " ^ s ^ "."

let isPlayerBox box player =
  match box with Null -> false | Box p -> getPlayerValue player = p

let initState players value = { gameBoard = init value; players; round = 0 }
let initPlayer value = if value = 3 then Bot 14 else Player (value, 14)


let bot view =
  let rec aux i j board =
    if i >= Array.length board - 1 && j >= Array.length board.(i) - 1 then (
      let _ = Sys.command "clear" in
      print_string "Erreur lors de l'utilisation du bot";
      exit 1)
    else
      match board.(i).(j) with
      | Box 3 ->
          let coord = matrixToHexa i j in
          let directions =
            [ Right; Left; UpRight; UpLeft; DownRight; DownLeft ]
          in
          let rec try_directions = function
            | [] ->
                if j >= Array.length board - 1 then aux (i + 1) 0 board
                else aux i (j + 1) board
            | dir :: dirs ->
                if canPush view coord dir 0 0 3 then makePushPlay coord dir
                else try_directions dirs
          in
          try_directions directions
      | _ ->
          if j >= Array.length board - 1 then aux (i + 1) 0 board
          else aux i (j + 1) board
  in
  aux 0 0 view.playerBoard
