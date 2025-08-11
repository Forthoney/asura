structure Assert =
struct
  fun assert true = true
    | assert false = (raise Fail "hello"; false)

  val extractLocation =
    let
      fun isSpace c = c = #" "
      fun loop [] = raise Fail "failed to locate cause"
        | loop (trace::rest) =
          case String.tokens isSpace trace of
            ["Assert.run", _, _] => (List.hd o String.tokens isSpace o List.hd) rest
          | ["<main>"] | [_, _, _] => loop rest
          | otherwise => raise Fail ("malformed trace: " ^ trace)
    in
      loop o rev
    end
  
  fun run f =
    (f (); NONE)
    handle e => (SOME o extractLocation o MLton.Exn.history) e
end
