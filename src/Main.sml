fun foo () =
  (Assertion.assert false; Runner.done ())

fun bar () =
  (Assertion.assert true; Runner.done ())

val res = Runner.all [foo, bar]
val _ = Runner.prettyPrint res
