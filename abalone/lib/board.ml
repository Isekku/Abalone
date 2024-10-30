open Array

type box = Null | Box of int 
type coordinate = {hx : int ; hy : int}
let matrixToHexa x y = {hx = x ; hy = y}

let hexaToMatrix coord = (coord.hx,coord.hy)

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
    |Box a -> array.(j) <- box; addAllPlayerBoxInLine array (j+1) box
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
  
(*Autres*)
let init = 
  let matrix = make_matrix 9 9 (Box 0) in
  addFirst 4 0 matrix;
  addLast 4 8 matrix;
  initPlayerBox 3 matrix 0 (Box 1) (+) 4;
  initPlayerBox 3 matrix 8 (Box 2) (-) 2;
  matrix

let isValid c = if c.hx == 0 then true else false
