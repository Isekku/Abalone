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
(*let error s = bold ^ red ^ s ^ reset*)

let pushText = bold ^ green ^ "(1) Push" ^ reset
let pullText = bold ^ blue ^ "(2) Pull" ^ reset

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
  print_string ("Choissiez la direction : \n" ^ directionText ^ throwBackText ^ "\n" ^ bold ^ green ^ preMessage ^ reset ^ " : ");
  let value = read_line () in
  stringToDirection value

(**Fonction permettant de récupérer une direction donné par l'utilisateur (sur le terminal en String) et de le convertir en type direction.
  @param view Vue du joueur actuel.
  @param preMessage Message permettant de savoir l'utilité de ses coordonnées.
  @return Direction si l'entrée de l'utilisateur est valide et None sinon.
*)
let directionTextWithPreview view preMessage c count dir =
  displayWithDirection view c count dir;
  print_string ("Choissiez la direction : \n" ^ directionText ^ throwBackText ^ "\n" ^ bold ^ green ^ preMessage ^ reset ^ " : ");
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


(**Fonction permettant d'afficher le joueur gagnant de la parite. Elle ferme ensuite le programme.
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


(**Fonction permettant d'incrémmenté le score de l'état actuel si besoin.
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

(**Fonction permettant de générer le menu principal du jeu affichant le joueur actuel et le plateau. Elle permet à l'utilisateur de réaliser un 'push' ou un 'pull'
  @param state Etat acutel du jeu.
  @param view Vue du joueur actuel.
  @return Fin du programme si le jeu est terminé et s'appelle lui-même sinon.
*)
let rec mainMenu state view =
  display view;
  print_string ("Quel action souhaitez vous faires ?\n" ^ pushText ^ " " ^ pullText ^ " : ");
  let value = read_line () in
  if value = "1" then (
    try (
        clear();
        let coord = coordinateText view in match coord with
        |None -> errorState state view errorValue
        |Some c -> (
        try (
          clear();
          let dir = directionTextMessage view "Direction voulue" c in match dir with
          |None -> errorState state view errorValue
          |Some d -> (
            let play = makePushPlay c d in
            let outcome = makePush (getPlayer view) play state in
            match outcome with
            |Error _ -> errorState state view errorValue
            |Next s -> (
              clear();
              let newView = switchView s (getPlayer view) in
              let newState = incrementScore s (getPlayer newView) in
              botIsPlaying newState newView;
            )
            |Endgame p -> endGameMessage p
          )
        )
        with
        |Failure _ -> cleanAndThrowBack state view
      )
    )
    with
    |Failure _ -> cleanAndThrowBack state view
  )
  else if value = "2" then (
    clear ();
    try (
      let coord = coordinateText view in match coord with
      |None -> errorState state view errorValue
      |Some c -> (
        try (
          clear();
          let numb = numberText view c in match numb with
          |None -> errorState state view errorValue
          |Some n -> (
            clear();
            try (
              let dir = if n = 1 then Some Right else directionTextMessage view "Direction des alliés" c in match dir with
              |None -> errorState state view errorValue
              |Some aD -> (
                try(
                  clear();
                  let dir = directionTextWithPreview view "Direction voulue" c n aD in match dir with
                  |None -> errorState state view errorValue
                  |Some fD -> (
                    let play = makePullPlay c n aD fD in
                    let outcome = makePull (getPlayer view) play state in
                    match outcome with
                    |Error _ -> errorState state view errorValue
                    |Next s -> (
                      clear();
                      let newView = switchView s (getPlayer view) in
                      let newState = incrementScore s (getPlayer newView) in
                      botIsPlaying newState newView;
                    )
                    |Endgame p -> endGameMessage p
                  )
                )
                with
                |Failure _ -> cleanAndThrowBack state view
              )
            )
            with
            |Failure _ -> cleanAndThrowBack state view
          )
        )
        with
        |Failure _ -> cleanAndThrowBack state view
      )
    )
    with
    |Failure _ -> cleanAndThrowBack state view
  )
  else errorState state view errorValue
  
(**Fonction permettant de relancer le menu principal avec un message d'erreur et un affichage propre.
  @param state Etat actuel du jeu.
  @param view Vue du joueur actuel.
  @param message Message d'erreur.
  @return Affichage de l'erreur et l'affichage du menu principal.
*)
and errorState state view message =
  clear ();
  print_endline message;
  mainMenu state view

(**Fonction permettant de relancer le menu principal avec un affichage propre.
  @param state Etat actuel du jeu.
  @param view Vue du joueur actuel.
  @return Affichage de l'erreur et l'affichage du menu principal.
*)
and cleanAndThrowBack state view =
  clear ();
  mainMenu state view;

and botIsPlaying state view = 
  if getPlayerValue (getPlayer view) = 3 then 
    let play = bot view in 
    let outcome = makePush (getPlayer view) play state in
    match outcome with
    |Endgame p -> endGameMessage p 
    |Error _ -> failwith "Erreur code"
    |Next s -> (
      let newView = switchView s (getPlayer view) in
      let newState = incrementScore s (getPlayer newView) in
      mainMenu newState newView;
    )
else mainMenu state view;;

let () =
  clear ();

  let state = makeState () in
  let (a,_) = getPlayers state in
  let view = getView state a in

  cleanAndThrowBack state view;