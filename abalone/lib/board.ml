open Array

type box = Null | Box of int 
type coordinate = {hx : int ; hy : int}
let matrixToHexa x y = {hx =x ; hy = y}

let hexaToMatrix coord = (coord.hx,coord.hy)


let rec addInLineFirst count j mat =
  if count <= 0 then ()
  else (
    mat.(j) <- Null;
    addInLineFirst (count-1) (j+1) mat
  )

let rec addInLineLast count j mat =
  if count <= 0 then ()
  else (
    mat.(j) <- Null;
    addInLineLast (count-1) (j-1) mat
  )

let rec addFirst count i mat =
  if count <= 0 then () 
  else (
    addInLineFirst count 0 (mat.(i));
    addFirst (count-1) (i+1) mat;
    ()
  )

let rec addLast count i mat = 
  if count <= 0 then () 
  else (
    addInLineLast count 8 (mat.(i));
    addLast (count-1) (i-1) mat;
    ()
  )

let init = 
  let matrix = make_matrix 9 9 (Box 0) in
  addFirst 4 0 matrix;
  addLast 4 8 matrix;
  matrix

let isValid c = if c.hx == 0 then true else false