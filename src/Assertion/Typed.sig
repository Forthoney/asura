signature TYPED =
sig
  structure Int:
  sig
    val eq: (int * int) assertion
    val inRange: {hi: int, lo: int} -> int assertion
  end

  structure String:
  sig
    val eq: (string * string) assertion
    val isEmpty: string assertion
    val contains: string -> char assertion
    val notContains: string -> char assertion
  end

  structure Substring:
  sig
    val eq: (substring * substring) assertion
    val isEmpty: substring assertion
    val contains: substring -> char assertion
    val notContains: substring -> char assertion
    val sharesParent: (substring * substring) assertion
  end
end

