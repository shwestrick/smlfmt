(* only parses if ::: is NOT infix *)
fun ::: (x, y) = x + y
val z = ::: (1, 2)
