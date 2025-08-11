fun foo () =
  Assert.assert false
fun bar () =
  Assert.assert true

val a = Option.valOf (Assert.run foo)
val _ = print a
