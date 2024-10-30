open Array

type box = Null | Box of int 
type coordinate = {hx : int ; hy : int}
type direction = UpLeft | UpRight | Left | Right | DownLeft | DownRight 

let matrixToHexa x y = {hx = x ; hy = y}

let hexaToMatrix coord = (coord.hx,coord.hy)

let isValid c matrix =
  try
    let content = (matrix.(c.hx).(c.hy)) in if content = Null then false else true
  with
  |_ -> false

let isOutOfBoard c matrix =
  try
    if matrix.(c.hx).(c.hy) = Null then true else false
  with
  |_ -> if c.hx = -1 && c.hy >= 0 then true else
          if c.hy = -1 && c.hx >= 0 then true else
            false

(*Fonction permettant d'ajouteer les Null dans le tableaux*)
let rec addInLine count j array f =
  if count <= 0 then ()
  else (
    array.(j) <- Null;
    addInLine (count-1) (f j 1) array f
  )

let rec addFirst count i matrix =
  if count <= 0 then () 
  else (
    addInLine count 0 (matrix.(i)) (+);
    addFirst (count-1) (i+1) matrix;
  )

let rec addLast count i matrix = 
  if count <= 0 then () 
  else (
    addInLine count 8 (matrix.(i)) (-);
    addLast (count-1) (i-1) matrix;
  )

(*Fonctions permettant d'ajouter les pions des 2 joueurs dans le plateau*)
let rec addAllPlayerBoxInLine array j box =
  if j > 8 then ()
  else (
    match array.(j) with
    |Null -> addAllPlayerBoxInLine array (j+1) box
    |Box _ -> array.(j) <- box; addAllPlayerBoxInLine array (j+1) box
  )

let rec addPartialPlayerBoxInLine array j box start=
  if j < start then addPartialPlayerBoxInLine array (j+1) box start
  else if j >= start + 3 then ()
  else (
    array.(j) <- box;
    addPartialPlayerBoxInLine array (j+1) box start
  )

let rec initPlayerBox count matrix i box f start =
  if count <= 0 then ()
  else if count = 1 then addPartialPlayerBoxInLine (matrix.(i)) count box start
  else (
    addAllPlayerBoxInLine (matrix.(i)) 0 box;
    initPlayerBox (count - 1) matrix (f i 1) box f start
  )

(*Fonctions permettant d'avoir les coordonnées suivants en fonction de la direction *)
let nextCoordinate c direction =
  match direction with
  |UpLeft -> {hx = c.hx-1; hy = c.hy}
  |UpRight -> {hx = c.hx-1; hy = c.hy-1}
  |Left -> {hx = c.hx; hy = c.hy-1}
  |Right -> {hx = c.hx; hy = c.hy+1}
  |DownLeft -> {hx = c.hx+1; hy = c.hy+1}
  |DownRight -> {hx = c.hx+1; hy = c.hy}

(*Autres*)
let init = 
  let matrix = make_matrix 9 9 (Box 0) in
  addFirst 4 0 matrix;
  addLast 4 8 matrix;
  initPlayerBox 3 matrix 0 (Box 1) (+) 4;
  initPlayerBox 3 matrix 8 (Box 2) (-) 2;
  matrix