(** Interface needed to functorize Attr module *)

(** Platform-specific value type - represents JavaScript values on web, 
    native values elsewhere *)
module type Value = sig
  type t
  val of_string : string -> t
  val of_float : float -> t  
  val of_bool : bool -> t
end

(** Platform-specific string type for attribute/property names *)
module type Platform_string = sig
  type t
  val of_string : string -> t
end

(** Raw DOM attribute container - represents actual DOM attributes *)
module type Raw_attrs = sig
  type t
  type value_t
  type string_t
  
  val create : unit -> t
  val has_property : t -> string_t -> bool
  val has_attribute : t -> string_t -> bool
  val set_property : t -> string_t -> value_t -> unit
  val set_attribute : t -> string_t -> value_t -> unit
  val to_value : t -> value_t
end

(** Event handling abstraction *)
module type Event_handler = sig
  type t
  type value_t
  val get_function : t -> value_t
  val combine : t -> t -> t
end

(** Hook system interface *)
module type Hook_system = sig
  type t
  type value_t
  val pack : t -> value_t
end

(** Main functor signature for Attr *)
module type Attr_deps = sig
  module Value : Value
  module Platform_string : Platform_string  
  module Raw_attrs : Raw_attrs 
    with type value_t = Value.t 
     and type string_t = Platform_string.t
  module Event_handler : Event_handler 
    with type value_t = Value.t
  module Hook_system : Hook_system
    with type value_t = Value.t
  module Dom_float : Dom_float_intf.S
end