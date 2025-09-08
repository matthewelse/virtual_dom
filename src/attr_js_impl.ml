open! Core
open! Js_of_ocaml

(* JavaScript implementations of the Attr functor interfaces *)

module Value = struct
  type t = Js.Unsafe.any

  let of_string s = Js.Unsafe.inject (Js.string s)
  let of_float f = Js.Unsafe.inject (Dom_float.to_js_string f)
  let of_bool b = Js.Unsafe.inject (Js.bool b)
end

module Platform_string = struct
  type t = Js.js_string Js.t

  let of_string s = Js.string s
end

module Raw_attrs = struct
  type t = Raw.Attrs.t
  type value = Value.t
  type string = Platform_string.t

  let create = Raw.Attrs.create
  let has_property attrs str = Raw.Attrs.has_property attrs (Js.string str)

  let has_attribute attrs name =
    let js_name = Js.string name in
    Raw.Attrs.has_attribute attrs js_name
  ;;

  let set_property attrs name value =
    match name with
    | "value" ->
      let softSetHook x : Js.Unsafe.any = Js.Unsafe.global ## SoftSetHook x in
      let value = softSetHook value in
      Raw.Attrs.set_property attrs (Js.string "value") value
    | _ -> Raw.Attrs.set_property attrs (Js.string name) value
  ;;

  let set_attribute attrs str value = Raw.Attrs.set_attribute attrs (Js.string str) value
  let to_value (attrs : Raw.Attrs.t) = (attrs :> Js.Unsafe.any)
end

module Id = struct
  module Kind = struct
    type _ t =
      | Base_event : Dom_html.event t
      | Focus_event : Dom_html.focusEvent t
      | Mouse_event : Dom_html.mouseEvent t
      | Keyboard_event : Dom_html.keyboardEvent t
      | Submit_event : Dom_html.submitEvent t
      | Mousewheel_event : Dom_html.mousewheelEvent t
      | Wheel_event : Dom_html.wheelEvent t
      | Clipboard_event : Dom_html.clipboardEvent t
      | Drag_event : Dom_html.dragEvent t
      | Pointer_event : Dom_html.pointerEvent t
      | Animation_event : Dom_html.animationEvent t
    [@@deriving sexp_of]

    let same_witness (type a b) (t : a t) (t' : b t) : (a, b) Type_equal.t option =
      match t, t' with
      | Base_event, Base_event -> Some T
      | Focus_event, Focus_event -> Some T
      | Mouse_event, Mouse_event -> Some T
      | Keyboard_event, Keyboard_event -> Some T
      | Submit_event, Submit_event -> Some T
      | Mousewheel_event, Mousewheel_event -> Some T
      | Wheel_event, Wheel_event -> Some T
      | Clipboard_event, Clipboard_event -> Some T
      | Drag_event, Drag_event -> Some T
      | Pointer_event, Pointer_event -> Some T
      | Animation_event, Animation_event -> Some T
      | _ -> None
    ;;

    type 'a handler =
      | T : ((#Dom_html.event as 'a) Js.t -> unit Ui_effect.t) -> 'a handler

    let coerce_handler (type a) (t : a t) (handler : a Js.t -> unit Ui_effect.t)
      : a handler
      =
      match t with
      | Base_event -> T (fun event -> handler event)
      | Focus_event -> T (fun event -> handler event)
      | Mouse_event -> T (fun event -> handler event)
      | Keyboard_event -> T (fun event -> handler event)
      | Submit_event -> T (fun event -> handler event)
      | Mousewheel_event -> T (fun event -> handler event)
      | Wheel_event -> T (fun event -> handler event)
      | Clipboard_event -> T (fun event -> handler event)
      | Drag_event -> T (fun event -> handler event)
      | Pointer_event -> T (fun event -> handler event)
      | Animation_event -> T (fun event -> handler event)
    ;;
  end

  type 'a t = 'a Kind.t * string [@@deriving sexp_of]

  let create kind ~name : _ t = kind, name

  let same_witness (type a b) ((t, name) : a t) ((t', name') : b t)
    : (a, b) Type_equal.t option
    =
    match Kind.same_witness t t' with
    | None -> None
    | Some T -> if String.equal name name' then Some Type_equal.T else None
  ;;

  let coerce_handler (type a) ((t, _) : a t) handler : a Kind.handler =
    Kind.coerce_handler t handler
  ;;
end

module Event_handler :
  Virtual_dom_kernel.Attr_intf.Event_handler
  with type value = Value.t
   and type 'a id = 'a Id.t
   and type 'a evt = 'a Js.t = struct
  type listener = T : (_, Dom_html.event Js.t) Dom.event_listener -> listener
  type value = Value.t
  type 'a id = 'a Id.t
  type 'a evt = 'a Js.t

  let _create_listener handler =
    let dom_listener =
      Dom.handler (fun e ->
        Effect.Expert.handle e (handler e);
        Js._true)
    in
    T dom_listener
  ;;

  let _to_value (T listener) = Js.Unsafe.inject listener

  (* Use the original Event_handler implementation directly *)
  type t =
    | T :
        { type_id : 'a Id.t
        ; handler : (#Dom_html.event as 'a) Js.t -> unit Ui_effect.t
        ; lowered : (_, (#Dom_html.event as 'a) Js.t) Dom.event_listener Lazy.t
        }
        -> t

  (* Internal create function with DOM-specific types *)
  let create (type a) ~(type_id : a id) ~(handler : a Js.t -> unit Ui_effect.t) =
    let (T handler) = Id.coerce_handler type_id handler in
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
    match Id.same_witness ltid rtid with
    | Some T ->
      create ~type_id:ltid ~handler:(fun value ->
        Effect.sequence_as_sibling (lhandler value) ~unless_stopped:(fun () ->
          rhandler value))
    | None ->
      eprint_s
        [%message
          "BUG: combining handlers with different type ids"
            (ltid : _ Id.t)
            (rtid : _ Id.t)];
      right
  ;;
end

module Hook_system = struct
  type t = Hooks.t
  type value = Value.t

  let pack hook = Js.Unsafe.inject (Hooks.pack hook)
  let combine = Hooks.combine
end

module Dom_float_impl = struct
  let to_string = Dom_float.to_string
  let to_string_fixed = Dom_float.to_string_fixed
  let to_string_precision = Dom_float.to_string_precision
  let to_string_exponential = Dom_float.to_string_exponential
end

(* JavaScript event types implementation *)
module Event_types = struct
  (* Concrete JavaScript event types *)
  type base_event = Dom_html.event
  type focus_event = Dom_html.focusEvent
  type mouse_event = Dom_html.mouseEvent
  type keyboard_event = Dom_html.keyboardEvent
  type submit_event = Dom_html.submitEvent
  type mousewheel_event = Dom_html.mousewheelEvent
  type wheel_event = Dom_html.wheelEvent
  type clipboard_event = Dom_html.clipboardEvent
  type drag_event = Dom_html.dragEvent
  type pointer_event = Dom_html.pointerEvent
  type animation_event = Dom_html.animationEvent

  (* Helper to create Type_equal.Id *)
  let create_id name kind = Id.create ~name kind

  (* Type IDs for each event type *)
  let base_event_id = create_id "event" Base_event
  let focus_event_id = create_id "focusEvent" Focus_event
  let mouse_event_id = create_id "mouseEvent" Mouse_event
  let keyboard_event_id = create_id "keyboardEvent" Keyboard_event
  let submit_event_id = create_id "submitEvent" Submit_event
  let mousewheel_event_id = create_id "mousewheelEvent" Mousewheel_event
  let wheel_event_id = create_id "wheelwheelEvent" Wheel_event
  let clipboard_event_id = create_id "clipboardEvent" Clipboard_event
  let drag_event_id = create_id "dragEvent" Drag_event
  let pointer_event_id = create_id "pointerEvent" Pointer_event
  let animation_event_id = create_id "animationEvent" Animation_event
end

(* Bundle all implementations together *)
module Attr_deps = struct
  module Value = Value
  module Platform_string = Platform_string
  module Raw_attrs = Raw_attrs
  module Event_handler = Event_handler
  module Hook_system = Hook_system
  module Dom_float = Dom_float_impl
  module Event_types = Event_types
end
