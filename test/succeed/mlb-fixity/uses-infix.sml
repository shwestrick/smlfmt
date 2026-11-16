(* only parses if ::: is infix *)
datatype t = Nil | ::: of int * t
fun head (x ::: _) = x
  | head Nil = 0
