type box = Null | Box of int 
type coordinate = {hx : int ; hy : int}

val matrixToHexa : int -> int -> coordinate
val hexaToMatrix : coordinate -> int * int 

val init : box array array

val isValid : coordinate -> bool

