module type S = sig
  (** Platform-agnostic float formatting interface. 
      Implementations should match JavaScript's float formatting behavior. *)
  
  val to_string : float -> string
  val to_string_fixed : int -> float -> string  
  val to_string_precision : int -> float -> string
  val to_string_exponential : float -> string
end