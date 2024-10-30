type box = Null | Box of int 
type coordinate = {hx : int ; hy : int}
type direction = UpLeft | UpRight | Left | Right | DownLeft | DownRight 

val matrixToHexa : int -> int -> coordinate
val hexaToMatrix : coordinate -> int * int 

val init : box array array

val nextCoordinate : coordinate -> direction -> coordinate

val isValid : coordinate -> box array array -> bool
val isOutOfBoard : coordinate -> box array array -> bool

