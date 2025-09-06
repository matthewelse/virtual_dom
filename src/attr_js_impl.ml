open! Core
open! Js_of_ocaml

(* JavaScript implementations of the Attr functor interfaces *)

module Value  = struct
  type t = Js.Unsafe.any
  
  let of_string s = Js.Unsafe.inject (Js.string s)
  let of_float f = Js.Unsafe.inject (Dom_float.to_js_string f)  
  let of_bool b = Js.Unsafe.inject (Js.bool b)
end

module Platform_string  = struct
  type t = Js.js_string Js.t
  let of_string s = Js.string s
end

module Raw_attrs = struct
  type t = Raw.Attrs.t
  type value_t = Value.t  
  type string_t = Platform_string.t
  
  let create = Raw.Attrs.create
  let has_property attrs str = Raw.Attrs.has_property attrs str
  let has_attribute attrs str = Raw.Attrs.has_attribute attrs str  
  let set_property attrs str value = Raw.Attrs.set_property attrs str value
  let set_attribute attrs str value = Raw.Attrs.set_attribute attrs str value
  let to_value (attrs : Raw.Attrs.t) = 
    (attrs :> Js.Unsafe.any)
end

module Event_handler = struct
  type event_t = Dom_html.event Js.t
  type listener_t = T : (_, Dom_html.event Js.t) Dom.event_listener -> listener_t
  type value_t = Value.t
  
  let create_listener handler =
    let dom_listener = Dom.handler (fun e ->
      Effect.Expert.handle e (handler e);
      Js._true) in
    T dom_listener
      
  let to_value (T listener) = Js.Unsafe.inject listener
  
  (* Use the original Event_handler implementation directly *)
  type t =
    | T :
        { type_id : 'a Type_equal.Id.t
        ; handler : (#Dom_html.event as 'a) Js.t -> unit Ui_effect.t
        ; lowered : (_, (#Dom_html.event as 'a) Js.t) Dom.event_listener Lazy.t
        }
        -> t

  let create ~handler ~type_id =
    let lowered =
      lazy
        (Dom.handler (fun e ->
           Effect.Expert.handle e (handler e);
           Js._true))
    in
    T { handler; lowered; type_id }
  ;;

  let get_function (T { lowered; _ }) = Js.Unsafe.inject (Lazy.force lowered)

  let combine
    (T { type_id = ltid; handler = lhandler; lowered = _ })
    (T { type_id = rtid; handler = rhandler; lowered = _ } as right)
    =
    match Type_equal.Id.same_witness ltid rtid with
    | Some T ->
      create ~type_id:ltid ~handler:(fun value ->
        Effect.sequence_as_sibling (lhandler value) ~unless_stopped:(fun () ->
          rhandler value))
    | None ->
      eprint_s
        [%message
          "BUG: combining handlers with different type ids"
            (ltid : _ Type_equal.Id.t)
            (rtid : _ Type_equal.Id.t)];
      right
  ;;
end

module Hook_system = struct
  type t = Hooks.t
  type value_t = Value.t
  
  let pack hook = Js.Unsafe.inject (Hooks.pack hook)
end

module Dom_float_impl = struct
  let to_string = Dom_float.to_string
  let to_string_fixed = Dom_float.to_string_fixed
  let to_string_precision = Dom_float.to_string_precision  
  let to_string_exponential = Dom_float.to_string_exponential
end

(* Bundle all implementations together *)
module Attr_deps = struct
  module Value = Value
  module Platform_string = Platform_string
  module Raw_attrs = Raw_attrs
  module Event_handler = Event_handler
  module Hook_system = Hook_system
  module Dom_float = Dom_float_impl
end
