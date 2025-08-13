structure Runner =
struct
  fun extractLocation traces =
    let
      val rec loop =
        fn [] =>
          raise Fail
            ("failed to locate cause for the following traces:\n"
             ^ String.concatWith "\n" traces)
         | ([fnName, file, loc] :: ["Assertion.run", _, _] :: rest) => fnName
         | (_ :: rest) => loop rest
    in
      (loop o map (String.tokens (fn c => c = #" "))) traces
    end

  fun run assertion =
    (assertion (); NONE)
    handle
      (e as Assertion.Assert msg) =>
        SOME (msg, extractLocation (MLton.Exn.history e))
    | e => SOME ("unexpected exception", extractLocation (MLton.Exn.history e))

  fun runAll tests = List.mapPartial run tests

  fun runAllFailFast [] = NONE
    | runAllFailFast (t :: tests) =
        case run t of
          SOME v => SOME v
        | NONE => runAllFailFast tests
end
