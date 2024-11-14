open Abalone.Board
open Abalone.Game
open Abalone.Game_view


let clear () =
  let command =
  if Sys.os_type = "Win32" then "cls"
  else "clear"
in
ignore (Sys.command command)


let red = "\x1b[31m"
let green = "\x1b[32m"
let blue = "\x1b[34m"
let purple = "\x1b[35m"
let bold = "\x1b[1m"
let reset = "\x1b[0m"
let errorValue = bold ^ red ^ "Valeur incorrecte" ^ reset

let pushText = bold ^ green ^ "(1) Poussée" ^ reset
let pullText = bold ^ blue ^ "(2) Déplacement groupé" ^ reset
let upLeftText = bold ^ "(1) Up Left\n" ^ reset
let upRightText = bold ^ "(2) Up Right\n" ^ reset
let leftText = bold ^ "(3) Left\n" ^ reset
let rightText = bold ^ "(4) Right\n" ^ reset
let downLeftPushText = bold ^ "(5) Down Left\n" ^ reset
let downRightPushText = bold ^ "(6) Down Right\n" ^ reset
let throwBackText = bold ^ purple ^ "(9) Retour au menu" ^ reset
let directionText = " " ^ upLeftText ^ " " ^ upRightText ^ " " ^ leftText ^ " " ^ rightText ^ " " ^ downLeftPushText ^ " " ^ downRightPushText

(**Fonction permettant de récupérer une coordonnée en format A0 donné par l'utilisateur (sur le terminal en String) et de le convertir en type coordinate.
  @param view Vue du joueur actuel.
  @return Coordonnées si l'entrée de l'utilisateur est valide et None sinon.
*)
let coordinateText view =
  display view;
  print_string (throwBackText ^ "\n" ^ "Choisissez des coordonnées (En commençant par la ligne et ensuite par la colonne) : ");
  let value = read_line() in
  stringToCoordinate value

(**Fonction permettant de récupérer une direction donné par l'utilisateur (sur le terminal en String) et de le convertir en type direction.
  @param view Vue du joueur actuel.
  @param preMessage Message permettant de savoir l'utilité de ses coordonnées.
  @return Direction si l'entrée de l'utilisateur est valide et None sinon.
*)
let directionTextMessage view preMessage c =
  displayWithCoordinate view c;
  print_string ("Choisissez la direction : \n" ^ directionText ^ throwBackText ^ "\n" ^ bold ^ green ^ preMessage ^ reset ^ " : ");
  let value = read_line () in
  stringToDirection value

(**Fonction permettant de récupérer une direction donné par l'utilisateur (sur le terminal en String) et de le convertir en type direction.
  @param view Vue du joueur actuel.
  @param preMessage Message permettant de savoir l'utilité de ses coordonnées.
  @return Direction si l'entrée de l'utilisateur est valide et None sinon.
*)
let directionTextWithPreview view preMessage c count dir =
  displayWithDirection view c count dir;
  print_string ("Choisissez la direction : \n" ^ directionText ^ throwBackText ^ "\n" ^ bold ^ green ^ preMessage ^ reset ^ " : ");
  let value = read_line () in
  stringToDirection value

(**Fonction permettant de récupérer un nombre donné par l'utilisateur (sur le terminal en String) et de les convertir en int
  @param view Vue du joueur actuel.
  @return Entier si l'entrée de l'utilisateur est valide et None sinon.
*)
let numberText view c =
  displayWithCoordinate view c;
  print_string ("Combien de pion souhaitez-vous pull ? (minimum 1 et maximum 3) : ");
  let value = read_line() in
  match value with
  |"1" -> Some 1
  |"2" -> Some 2
  |"3" -> Some 3
  |"9" -> failwith "Retour au menu principal"
  |_ -> None


(**Fonction permettant d'afficher le joueur gagnant de la partie. Elle ferme ensuite le programme.
  @param player Le joueur gagnant.
  @return L'affichage du joueur gagnant.
*)
let endGameMessage player =
  clear();
  let value = getPlayerValue player in
  if value = 3 then (
    print_string "Vous avez perdu :(";
    exit 0;
  )
  else (
    print_string ("Le joueur " ^ (string_of_int value) ^ " a gagné la partie !");
    exit 0;
  )


(**Fonction permettant d'incrémenté le score de l'état actuel si besoin.
  @param state Etat du jeu actuel.
  @param player Joueur actuel.
  @return Etat du jeu avec le score incrémenté si nécessaire ou le même état sinon.
*)
let incrementScore state player =
  match getPlayers state with
  |(a,_) when a = player -> getNewState state ((getRound state) + 1)
  |_ -> getNewState state (getRound state)

(**Fonction permettant d'avoir l'état du jeu en fonction de si le jeu sera joué en mode coop ou avec un bot grâce à l'entrée de l'utilisateur (via le terminal).
  @return L'état du jeu si l'entrée de l'utilisateur est valide et la fonction elle-même sinon.
*)
let rec makeState () =
  print_string "Comment souhaitez-vous jouer au jeu ?\n(1) Co-op (2) Bot : ";
  let value = read_line () in
  if value = "1" then initState (initPlayer 1, initPlayer 2) value
  else if value = "2" then initState (initPlayer 1, initPlayer 3) value
  else (
    clear ();
    print_endline errorValue;
    makeState ();
  )

(**Fonction permettant de relancer le menu principal avec un message d'erreur et un affichage propre.
  @param state Etat actuel du jeu.
  @param view Vue du joueur actuel.
  @param message Message d'erreur.
  @return Affichage de l'erreur et l'affichage du menu principal.
*)
let rec errorState state view message =
  clear ();
  print_endline (bold ^ red ^ message ^ reset);
  mainMenu state view

(**Fonction permettant de relancer le menu principal avec un affichage propre.
  @param state Etat actuel du jeu.
  @param view Vue du joueur actuel.
  @return Affichage de l'erreur et l'affichage du menu principal.
*)
and cleanAndThrowBack state view =
  clear ();
  mainMenu state view;

(**Fonction permettant de gérer le tour du bot en fonction de l'état actuel du jeu et de la vue du joueur actuel.*)
and botIsPlaying state view =
  if getPlayerValue (getPlayer view) = 3 then
    let play = bot view in
    let outcome = act (getPlayer view) play state in
    match outcome with
    | Endgame p -> endGameMessage p
    | Error _ -> failwith "Erreur code"
    | Next s -> (
      let newView = switchView s (getPlayer view) in
      let newState = incrementScore s (getPlayer newView) in
      mainMenu newState newView;
    )
  else mainMenu state view

and getCoordinate view =
  clear ();
  match coordinateText view with
  | None -> raise (Failure "Coordonnées invalides")
  | Some c ->
    let player = getPlayer view in
    let board = getBoardByView view in
    match getBox board c with
    |None -> raise (Failure "Coordonnées hors limite")
    |Some a -> if getBoxValue a = getPlayerValue player then c else raise (Failure "Aucun pion allié dans la case")


(**Fonction permettant de gérer le push en fonction de l'état actuel du jeu et de la vue du joueur actuel.*)
and handlePush state view =
  let handleFailure message = errorState state view message in

  let getDirection c =
    clear ();
    match directionTextMessage view "Direction voulue" c with
    | None -> raise (Failure "Direction invalide")
    | Some d -> d
  in

  try
    let c = getCoordinate view in
    let d = getDirection c in
    let play = makePushPlay c d in
    match act (getPlayer view) play state with
    | Error s -> handleFailure (getErrorMessage s)
    | Next s ->
        clear ();
        let newView = switchView s (getPlayer view) in
        let newState = incrementScore s (getPlayer newView) in
        botIsPlaying newState newView
    | Endgame p -> endGameMessage p
  with
  | Failure f -> handleFailure f

(**Fonction permettant de gérer le pull en fonction de l'état actuel du jeu et de la vue du joueur actuel.*)
and handlePull state view =
  let handleFailure message = errorState state view message in

  let getNumber c =
    clear ();
    match numberText view c with
    | None -> raise (Failure "Mauvais format de nombre")
    | Some n -> n
  in

  let getAllyDirection c n =
    clear ();
    if n = 1 then Some Right else 
      let dir = directionTextMessage view "Direction des alliés" c in
      match dir with
      |None -> None
      |Some d -> if allyIsPresent view c d n (getPlayer view) then Some d else raise (Failure "Aucun allié(s) dans la direction")
  in

  let getFinalDirection c n aD =
    clear ();
    directionTextWithPreview view "Direction voulue" c n aD
  in

  try
    let c = getCoordinate view in
    let n = getNumber c in
    let aD = match getAllyDirection c n with
      | None -> raise (Failure "Direction des alliés invalide")
      | Some dir -> dir
    in
    match getFinalDirection c n aD with
    | None -> raise (Failure "Direction finale invalide")
    | Some fD ->
        let play = makePullPlay c n aD fD in
        match act (getPlayer view) play state with
        | Error e -> errorState state view (getErrorMessage e)
        | Next s ->
            clear ();
            let newView = switchView s (getPlayer view) in
            let newState = incrementScore s (getPlayer newView) in
            botIsPlaying newState newView
        | Endgame p -> endGameMessage p
  with
  | Failure f -> handleFailure f


(**Fonction permettant de générer le menu principal du jeu affichant le joueur actuel et le plateau. Elle permet à l'utilisateur de réaliser un 'push' ou un 'pull'
  @param state Etat actuel du jeu.
  @param view Vue du joueur actuel.
  @return Fin du programme si le jeu est terminé et s'appelle lui-même sinon.
*)
and mainMenu state view =
  display view;
  print_string ("Quel action souhaitez vous faire ?\n" ^ pushText ^ " " ^ pullText ^ " : ");
  let value = read_line () in
  match value with
  | "1" -> handlePush state view
  | "2" -> handlePull state view
  | _ -> errorState state view errorValue

(**Fonction permettant de lancer le jeu en initialisant l'état du jeu et la vue du joueur actuel.*)
let () =
  clear ();

  let state = makeState () in
  let (a,_) = getPlayers state in
  let view = getView state a in

  cleanAndThrowBack state view;