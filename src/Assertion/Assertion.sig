signature ASSERTION =
sig
  type 'a t = 'a assertion
  include GENERAL
  include TYPED
end
