(** Interface needed to functorize Attr module *)
open! Core

(** Platform-specific value type - represents JavaScript values on web, native values
    elsewhere *)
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
  type value
  type string

  val create : unit -> t
  val has_property : t -> string -> bool
  val has_attribute : t -> string -> bool
  val set_property : t -> string -> value -> unit
  val set_attribute : t -> string -> value -> unit
  val to_value : t -> value
end

(** Event handling abstraction *)
module type Event_handler = sig
  type t
  type value
  type _ id
  type _ evt

  val create : type_id:'a id -> handler:('a evt -> unit Ui_effect.t) -> t
  val get_function : t -> value
  val combine : t -> t -> t
end

(** Hook system interface *)
module type Hook_system = sig
  type t
  type value

  val pack : t -> value
end

(** Abstract event types for different categories of DOM events *)
module type Event_types = sig
  (* Abstract event types - platforms will provide concrete types *)
  type base_event
  type focus_event
  type mouse_event
  type keyboard_event
  type submit_event
  type mousewheel_event
  type wheel_event
  type clipboard_event
  type drag_event
  type pointer_event
  type animation_event
  type _ id

  (* Type IDs for each event type *)
  val base_event_id : base_event id
  val focus_event_id : focus_event id
  val mouse_event_id : mouse_event id
  val keyboard_event_id : keyboard_event id
  val submit_event_id : submit_event id
  val mousewheel_event_id : mousewheel_event id
  val wheel_event_id : wheel_event id
  val clipboard_event_id : clipboard_event id
  val drag_event_id : drag_event id
  val pointer_event_id : pointer_event id
  val animation_event_id : animation_event id
end

(** Main functor signature for Attr *)
module type Attr_deps = sig
  module Value : Value
  module Platform_string : Platform_string

  module Raw_attrs :
    Raw_attrs with type value = Value.t and type string = Platform_string.t

  module Event_handler : Event_handler with type value = Value.t
  module Hook_system : Hook_system with type value = Value.t
  module Dom_float : Dom_float_intf.S
  module Event_types : Event_types with type 'a id := 'a Event_handler.id
end
