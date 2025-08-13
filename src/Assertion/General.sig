type 'a assertion = 'a -> unit
signature GENERAL =
sig
  exception Assert of string
  val assert': string -> bool assertion
  val assert: bool assertion
  val raises: (exn -> bool) -> (unit -> 'a) assertion
  val eq: (''a * ''a) assertion
  val eq': ('a * 'a -> bool) -> ('a * 'a) assertion
  val eqPretty: ('a -> string) -> ('a * 'a -> bool) -> ('a * 'a) assertion
end
