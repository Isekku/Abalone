open Array

type box = Null | Box of int
type coordinate = { hx : int; hy : int }
type direction = UpLeft | UpRight | Left | Right | DownLeft | DownRight

let matrixToHexa x y = { hx = x; hy = y }
let hexaToMatrix coord = (coord.hx, coord.hy)

(**Fonction permettant de savoir si la coordonnée fourni est valide.
  @param c Coordonnée étudié.
  @param matrix Plateau de jeu.
  @return Booléen permettant de savoir si la coordonnée est valide.
*)
let isValid c matrix =
  try
    let content = matrix.(c.hx).(c.hy) in
    content != Null
  with _ -> false

(**Fonction permettant de savoir si la coordonnée fourni représente bien une coordonnée représentant une sortie de tableau (donc avec un décalage de 1 du plateau)
  @param c Coordonnée étudié.
  @matrix Plateau de jeu.
  @return Booléen permettant de savoir si la coordonnée fourni représente une sortie de tableau
*)
let isOutOfBoard c matrix =
  try matrix.(c.hx).(c.hy) = Null
  with _ ->
    c.hx = -1 && c.hy >= 0 || c.hy = -1 && c.hx >= 0 || c.hx = Array.length matrix || c.hy = Array.length matrix

(**Fonction permettant d'avoir une coordonnée en fonction d'un string.
  @param s String représentant une coordonnée.
  @return Coordonnées si le String représente bien des coordonnées et None sinon.
*)
let stringToCoordinate s =
  if s = "9" then failwith "Retour au menu principal"
  else if String.length s != 2 then None
  else
    let first = String.get s 0 in
    if not ((first >= 'A' && first <= 'I') || (first >= 'a' && first <= 'i')) then None
    else
      let second = Char.code (String.get s 1) in
      if second - Char.code '0' < 0 || second - Char.code '0' > 9 then None
      else
        let offset c =
          match c with 
          |'A' -> 4
          |'a' -> 4
          |'B' -> 3 
          |'b' -> 3
          |'C' -> 2 
          |'c' -> 2
          |'D' -> 1 
          |'d' -> 1
          | _ -> 0
        in
        let start = if (first >= 'A' && first <= 'I') then 'A' else 'a' in
        Some
          {
            hx = Char.code first - Char.code start;
            hy = second - Char.code '0' - 1 + offset first;
          }

(**Fonction permettant d'avoir une direction en fonction d'un string.
  @param s String représentant des coordonnées.
  @return Direction si le String représente bien une direction et None sinon.
*)
let stringToDirection s =
  match s with
  | "1" -> Some UpLeft
  | "2" -> Some UpRight
  | "3" -> Some Left
  | "4" -> Some Right
  | "5" -> Some DownLeft
  | "6" -> Some DownRight
  | "9" -> failwith "Retour au menu principal"
  | _ -> None
(*Fonction permettant d'ajouter les Null dans un tableau*)

(** Fonction permettant d'ajouter un certains nombre de nombre de Null dans une liste
    @param count Représente le nombre de Null à ajouter
    @param j Représentant la position de notre liste où le Null sera ajouté
    @param array Représente notre liste.
    @param f Une fonction, généralement + et -, qui va nous permettre d'avoir la prochaine position à changer.
*)
let rec addInLine count j array f =
  if count <= 0 then ()
  else (
    array.(j) <- Null;
    addInLine (count - 1) (f j 1) array f)

(** Fonction permettant d'ajouter des Null dans une matrice et de continuer chez ses successeurs.
  @param count Représente le nombre de Null à ajouter
  @param i Représentant la ligne de notre matrice où le changement sera appliqué.
  @param matrix Représente notre matrice.
*)
let rec addFirst count i matrix =
  if count <= 0 then ()
  else (
    addInLine count 0 matrix.(i) ( + );
    addFirst (count - 1) (i + 1) matrix)

(** Fonction permettant d'ajouter des Null dans une matrice et de continuer chez ses prédécesseur
  @param count Représente le nombre de Null à ajouter
  @param i Représentant la ligne de notre matrice où le changement sera appliqué.
  @param matrix Représente notre matrice.
*)
let rec addLast count i matrix =
  if count <= 0 then ()
  else (
    addInLine count 8 matrix.(i) ( - );
    addLast (count - 1) (i - 1) matrix)

(*Fonctions permettant d'ajouter les pions des 2 joueurs dans le plateau*)

(** Fonction permettant de mettre des 'box' dans toutes les positions de notre liste
  @param array Représente la liste
  @param j Représentant la position actuelle de notre liste.
  @param box La valeur à ajouter.
*)
let rec addAllPlayerBoxInLine array j box =
  if j > 8 then ()
  else
    match array.(j) with
    | Null -> addAllPlayerBoxInLine array (j + 1) box
    | Box _ ->
        array.(j) <- box;
        addAllPlayerBoxInLine array (j + 1) box

(** Fonction permettant de mettre des 'box' partiellement dans notre liste.
  @param array Représente la liste
  @param j Représentant la position actuelle de notre liste.
  @param box La valeur à ajouter.
  @param start La valeur où l'ajout commencera.
*)
let rec addPartialPlayerBoxInLine array j box start =
  if j < start then addPartialPlayerBoxInLine array (j + 1) box start
  else if j >= start + 3 then ()
  else (
    array.(j) <- box;
    addPartialPlayerBoxInLine array (j + 1) box start)

(** Fonction permettant de mettre des 'box' dans toutes les positions de notre liste
  @param count Le nombre de liste où l'application des fonction addAllPlayerBoxInLine et addPartialPlayerBoxInLine sera faite.
  @param matrix Le plateau de jeu.
  @param i La ligne actuelle dans notre plateau.
  @param box La valeur remplaçante
  @param f La fonction permettant d'avoir la nouvelle ligne à modifier.
  @param start La valeur où l'ajout commencera quand addPartialPlayerBoxInLine sera appelé.
*)
let rec initPlayerBox count matrix i box f start =
  match count with
  | 0 -> ()
  | 1 -> addPartialPlayerBoxInLine matrix.(i) 0 box start
  | _ -> (
      addAllPlayerBoxInLine matrix.(i) 0 box;
      initPlayerBox (count - 1) matrix (f i 1) box f start)

(*Fonctions permettant d'avoir les coordonnées suivants en fonction de la direction *)

(** Fonction permettant d'avoir la prochaine coordonnées en fonction d'une direction
  @param c Les coordonnées actuelle.
  @param direction La direction vers laquelle on souhaite se diriger.
  @return  Les nouvelles coordonnées (en avançant de 1) en appliquant la direction sur les anciennes coordonnées.
*)
let nextCoordinate c direction =
  match direction with
  | UpLeft -> { hx = c.hx - 1; hy = c.hy }
  | UpRight -> { hx = c.hx - 1; hy = c.hy + 1 }
  | Left -> { hx = c.hx; hy = c.hy - 1 }
  | Right -> { hx = c.hx; hy = c.hy + 1 }
  | DownLeft -> { hx = c.hx + 1; hy = c.hy - 1 }
  | DownRight -> { hx = c.hx + 1; hy = c.hy }

(*Autres*)

(** Fonction permettant d'initialiser le plateau de jeu
    @return Le plateau de jeu initialisé.
*)

let init value =
  let matrix = make_matrix 9 9 (Box 0) in
  addFirst 4 0 matrix;
  addLast 4 8 matrix;
  initPlayerBox 3 matrix 8 (Box 1) ( - ) 2;
  if value = "1" then initPlayerBox 3 matrix 0 (Box 2) ( + ) 4
  else initPlayerBox 3 matrix 0 (Box 3) ( + ) 4;
  matrix

let getBox board c = try Some board.(c.hx).(c.hy) with _ -> None
let getBoxValue box = match box with
  |Null -> -1
  |Box a -> a
let getX c = c.hx
let getY c = c.hy
let getCoordinate c = (c.hx, c.hy)
