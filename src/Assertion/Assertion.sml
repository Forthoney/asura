structure Assertion =
struct
  structure Typed = Typed
  open General

  fun run f =
    let
      fun extractLocation traces =
        let
          val rec loop =
            fn [] =>
              raise Fail
                ("failed to locate cause for the following traces:\n"
                 ^ String.concatWith "\n" traces)
             | ([fnName, file, loc] :: ["Assertion.run", _, _] :: rest) =>
              fnName
             | (_ :: rest) => loop rest
        in
          (loop o map (String.tokens (fn c => c = #" "))) traces
        end
    in
      (f (); NONE)
      handle
        (e as Assert msg) => SOME (msg, extractLocation (MLton.Exn.history e))
      | e =>
          SOME ("unexpected exception", extractLocation (MLton.Exn.history e))
    end
end
