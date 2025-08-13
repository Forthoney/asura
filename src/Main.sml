fun foo () =
  Assertion.assert false
fun bar () =
  Assertion.assert true

val (a, _) = Option.valOf (Runner.run foo)
val _ = print a
