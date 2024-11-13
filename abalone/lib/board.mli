type box = Null | Box of int
type coordinate
type direction = UpLeft | UpRight | Left | Right | DownLeft | DownRight 

val matrixToHexa : int -> int -> coordinate
val hexaToMatrix : coordinate -> int * int 

val stringToCoordinate : string -> coordinate option
val stringToDirection : string -> direction option

val init : string -> box array array

val nextCoordinate : coordinate -> direction -> coordinate

val isValid : coordinate -> box array array -> bool
val isOutOfBoard : coordinate -> box array array -> bool

val getBox : box array array -> coordinate -> box option
val getBoxValue : box -> int
val getX : coordinate -> int
val getY : coordinate -> int
val getCoordinate : coordinate -> int*int