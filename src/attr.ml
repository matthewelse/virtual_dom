open! Core
open Js_of_ocaml
module Vdom_raw = Raw

(* Set up the CSS float formatting hook *)
let explicitly_print_locations = ref false

let () =
  (* use the native-javascript implementation of float -> string with a fixed number of
     numbers after the decimal place. *)
  Css_gen.Private.float_to_string_with_fixed := Dom_float.to_string_fixed
;;

(* Instantiate the kernel functor with JavaScript implementations *)
include Virtual_dom_kernel.Attr.Make(Attr_js_impl.Attr_deps)

(* Re-add the convenience functions with proper call_pos support *)
let create ~(here : [%call_pos]) name value = create ~here name value
let create_float ~(here : [%call_pos]) name value = create_float ~here name value
let property ~(here : [%call_pos]) name value = property ~here name value
let string_property ~(here : [%call_pos]) name value = string_property ~here name value
let bool_property ~(here : [%call_pos]) name value = bool_property ~here name value
let many_without_merge ~(here : [%call_pos]) attrs = many_without_merge ~here attrs

(* CSS and style convenience functions *)
let style css = Style css
let class_ classname = Class [ classname ]
let classes' classes = Class (Set.to_list classes)
let classes classnames = Class classnames
let id ~(here : [%call_pos]) s = create ~here "id" s
let name ~(here : [%call_pos]) s = create ~here "name" s
let href ~(here : [%call_pos]) r = create ~here "href" r
let rel ~(here : [%call_pos]) r = create ~here "rel" r
let label ~(here : [%call_pos]) r = create ~here "label" r

(* Common HTML attributes - copied from original *)
let autofocus ~(here : [%call_pos]) = function
  | true -> create ~here "autofocus" ""
  | false -> empty

let checked = create ~here:[%here] "checked" ""
let checked_prop ~(here : [%call_pos]) b = bool_property ~here "checked" b
let disabled = create ~here:[%here] "disabled" ""
let disabled' b = if b then disabled else empty
let hidden = create ~here:[%here] "hidden" ""
let selected = create ~here:[%here] "selected" ""
let readonly = create ~here:[%here] "readonly" ""

let type_ ~(here : [%call_pos]) s = create ~here "type" s
let value ~(here : [%call_pos]) s = create ~here "value" s
let placeholder ~(here : [%call_pos]) s = create ~here "placeholder" s
let alt ~(here : [%call_pos]) s = create ~here "alt" s
let title ~(here : [%call_pos]) s = create ~here "title" s
let src ~(here : [%call_pos]) s = create ~here "src" s
let target ~(here : [%call_pos]) s = create ~here "target" s
let role ~(here : [%call_pos]) r = create ~here "role" r
let inert = create ~here:[%here] "inert" ""
let allow ~(here : [%call_pos]) x = create ~here "allow" x
let for_ ~(here : [%call_pos]) x = create ~here "for" x
let value_prop ~(here : [%call_pos]) x = string_property ~here "value" x
let tabindex ~(here : [%call_pos]) x = create ~here "tabindex" (Int.to_string x)
let open_ = create ~here:[%here] "open" ""
let start ~(here : [%call_pos]) x = create ~here "start" (Int.to_string x)
let min ~(here : [%call_pos]) x = create_float ~here "min" x
let max ~(here : [%call_pos]) x = create_float ~here "max" x
let min_date ~(here : [%call_pos]) x = create ~here "min" (Date.to_string x)
let max_date ~(here : [%call_pos]) x = create ~here "max" (Date.to_string x)
let min_date_time ~(here : [%call_pos]) x = create ~here "min" (Date.to_string x ^ "T00:00")
let max_date_time ~(here : [%call_pos]) x = create ~here "max" (Date.to_string x ^ "T23:59")
let colspan ~(here : [%call_pos]) x = create ~here "colspan" (Int.to_string x)
let rowspan ~(here : [%call_pos]) x = create ~here "rowspan" (Int.to_string x)
let rows ~(here : [%call_pos]) x = create ~here "rows" (Int.to_string x)
let cols ~(here : [%call_pos]) x = create ~here "cols" (Int.to_string x)
let draggable ~(here : [%call_pos]) b = create ~here "draggable" (Bool.to_string b)

(* Type IDs and Event handlers from original *)
module Type_id = struct
  let create name = Type_equal.Id.create ~name (fun _ -> Sexplib.Sexp.List [])
  let (event : Dom_html.event Type_equal.Id.t) = create "event"
  let (focus : Dom_html.focusEvent Type_equal.Id.t) = create "focusEvent"
  let (mouse : Dom_html.mouseEvent Type_equal.Id.t) = create "mouseEvent"
  let (keyboard : Dom_html.keyboardEvent Type_equal.Id.t) = create "keyboardEvent"
  let (submit : Dom_html.submitEvent Type_equal.Id.t) = create "submitEvent"
  let (mousewheel : Dom_html.mousewheelEvent Type_equal.Id.t) = create "mousewheelEvent"
  let (wheel : Dom_html.wheelEvent Type_equal.Id.t) = create "wheelwheelEvent"
  let (clipboard : Dom_html.clipboardEvent Type_equal.Id.t) = create "clipboardEvent"
  let (drag : Dom_html.dragEvent Type_equal.Id.t) = create "dragEvent"
  let (pointer : Dom_html.pointerEvent Type_equal.Id.t) = create "pointerEvent"
  let (animation : Dom_html.animationEvent Type_equal.Id.t) = create "animationEvent"
end

let on type_id name (handler : #Dom_html.event Js.t -> unit Ui_effect.t) : t =
  let handler = Attr_js_impl.Event_handler.create ~handler ~type_id in
  Handler { name; handler }
;;

let on_focus = on Type_id.focus "focus"
let on_blur = on Type_id.focus "blur"
let on_cancel = on Type_id.event "cancel"
let on_click = on Type_id.mouse "click"
let on_close = on Type_id.event "close"
let on_contextmenu = on Type_id.mouse "contextmenu"
let on_double_click = on Type_id.mouse "dblclick"
let on_drag = on Type_id.drag "drag"
let on_dragstart = on Type_id.drag "dragstart"
let on_dragend = on Type_id.drag "dragend"
let on_dragenter = on Type_id.drag "dragenter"
let on_dragleave = on Type_id.drag "dragleave"
let on_dragover = on Type_id.drag "dragover"
let on_drop = on Type_id.drag "drop"
let on_mousemove = on Type_id.mouse "mousemove"
let on_mouseup = on Type_id.mouse "mouseup"
let on_mousedown = on Type_id.mouse "mousedown"
let on_mouseenter = on Type_id.mouse "mouseenter"
let on_mouseleave = on Type_id.mouse "mouseleave"
let on_mouseover = on Type_id.mouse "mouseover"
let on_mouseout = on Type_id.mouse "mouseout"
let on_keyup = on Type_id.keyboard "keyup"
let on_keypress = on Type_id.keyboard "keypress"
let on_keydown = on Type_id.keyboard "keydown"
let on_scroll = on Type_id.event "scroll"
let on_load = on Type_id.event "load"
let on_error = on Type_id.event "error"
let on_submit = on Type_id.submit "submit"
let on_toggle = on Type_id.event "toggle"
let on_pointerdown = on Type_id.pointer "pointerdown"
let on_pointerup = on Type_id.pointer "pointerup"
let on_pointermove = on Type_id.pointer "pointermove"
let on_pointerenter = on Type_id.pointer "pointerenter"
let on_pointerleave = on Type_id.pointer "pointerleave"
let on_mousewheel = on Type_id.mousewheel "mousewheel"
let on_wheel = on Type_id.wheel "wheel"
let on_copy = on Type_id.clipboard "copy"
let on_cut = on Type_id.clipboard "cut"
let on_paste = on Type_id.clipboard "paste"
let on_reset = on Type_id.event "reset"
let on_animationend = on Type_id.animation "animationend"

(* Helper for event processing *)
let const_ignore _ = Effect.Ignore

(* Value element coercion for input handlers *)
class type value_element = object
  inherit Dom_html.element
  method value : Js.js_string Js.t Js.prop
end

type value_coercion = Dom_html.element Js.t -> value_element Js.t Js.opt

let run_coercion coercion target prev =
  match prev with
  | Some _ -> prev
  | None -> Js.Opt.to_option (coercion target)
;;

let coerce_value_element target =
  let open Dom_html.CoerceTo in
  None
  |> run_coercion (input :> value_coercion) target
  |> run_coercion (select :> value_coercion) target
  |> run_coercion (textarea :> value_coercion) target
;;

(* Special input event handlers *)
let on_input_event type_id event handler =
  on type_id event (fun ev ->
    Js.Opt.case ev##.target const_ignore (fun target ->
      Option.value_map
        (coerce_value_element target)
        ~default:Effect.Ignore
        ~f:(fun target ->
          let text = Js.to_string target##.value in
          handler ev text)))
;;

let on_change = on_input_event Type_id.event "change"
let on_input = on_input_event Type_id.event "input"

let on_file_input handler =
  on Type_id.event "input" (fun ev ->
    Js.Opt.case ev##.target const_ignore (fun target ->
      Js.Opt.case (Dom_html.CoerceTo.input target) const_ignore (fun target ->
        handler ev target##.files)))

(* Hook creation *)
let create_hook name hook = Hook { name; hook }

(* Warning system from original *)
module Unmerged_warning_mode = struct
  type t =
    | No_warnings
    | All_warnings
    | Stop_after_quota of int

  let warning_count = ref 0
  let current = ref (Stop_after_quota 100)

  module For_testing = struct
    let reset_warning_count () = warning_count := 0
  end
end

(* Multi-attribute utilities *)
module Multi = struct
  type nonrec t = t list

  let map_style ~(here : [%call_pos]) t ~f =
    [ Many_only_merge_classes_and_styles
        { attrs = t; map_styles = f; map_classes = Fn.id; here }
    ]
  ;;

  let add_class ~(here : [%call_pos]) t c =
    [ Many_only_merge_classes_and_styles
        { attrs = t; map_styles = Fn.id; map_classes = (fun cs -> c :: cs); here }
    ]
  ;;

  let add_style t s = map_style t ~f:(fun ss -> Css_gen.combine ss s)

  let merge_classes_and_styles ~(here : [%call_pos]) t =
    [ Many_only_merge_classes_and_styles
        { attrs = t; map_styles = Fn.id; map_classes = Fn.id; here }
    ]
  ;;
end

(* CSS variable hook implementation *)
module Css_var_hook = Hooks.Make (struct
    open Js_of_ocaml
    module State = Unit

    module Input = struct
      type t = (string * string) list [@@deriving sexp_of]

      let combine = List.append
    end

    let init input (element : Dom_html.element Js.t) =
      List.iter input ~f:(fun (k, v) ->
        element##.style##setProperty (Js.string k) (Js.string v) Js.undefined
        |> (ignore : Js.js_string Js.t -> unit))
    ;;

    let destroy input () (element : Dom_html.element Js.t) =
      List.iter input ~f:(fun (k, _) ->
        element##.style##removeProperty (Js.string k)
        |> (ignore : Js.js_string Js.t -> unit))
    ;;

    let update ~old_input ~new_input () (element : Dom_html.element Js.t) =
      if phys_equal old_input new_input
         || [%equal: (string * string) list] old_input new_input
      then ()
      else (
        destroy old_input () element;
        init new_input element)
    ;;

    let on_mount = `Do_nothing
  end)

let __css_vars_no_kebabs alist = create_hook "custom-css-vars" (Css_var_hook.create alist)
let css_var ~name v = __css_vars_no_kebabs [ "--" ^ name, v ]

(* Hook modules *)
module Always_focus_hook = struct
  module T = struct
    module State = Unit

    module Input = struct
      include Unit
      let combine () () = ()
    end

    let init () _ = ()
    let on_mount () () element = element##focus
    let on_mount = `Schedule_animation_frame on_mount
    let update ~old_input:() ~new_input:() () _ = ()
    let destroy () () _ = ()
  end

  module Hook = Hooks.Make (T)

  let attr `Read_the_docs__this_hook_is_unpredictable =
    create_hook "always-focus-hook" (Hook.create ())
end

module Single_focus_hook () = struct
  module T = struct
    module State = Unit

    let has_been_used = ref false

    module Input = struct
      type t = (unit Ui_effect.t[@sexp.opaque]) [@@deriving sexp_of]
      let combine left right = Ui_effect.Many [ left; right ]
    end

    let init _ _ = ()

    let on_mount event () element =
      if not !has_been_used
      then (
        has_been_used := true;
        element##focus;
        Effect.Expert.handle_non_dom_event_exn event)

    let on_mount = `Schedule_animation_frame on_mount
    let update ~old_input:_ ~new_input:_ () _ = ()
    let destroy _ () _ = ()
  end

  module Hook = Hooks.Make (T)

  let attr `Read_the_docs__this_hook_is_unpredictable ~after =
    create_hook "single-focus-hook" (Hook.create after)
end

module No_op_hook (M : sig
  module Input : Hooks_intf.Input
  val name : string
end) = struct
  module Hook = Hooks.Make (struct
    module State = Unit
    module Input = M.Input

    let init _ _ = ()
    let on_mount = `Do_nothing
    let update ~old_input:_ ~new_input:_ () _ = ()
    let destroy _ () _ = ()
  end)

  let attr input = create_hook M.name (Hook.create input)
  let type_id = Hook.For_testing.type_id
end

(* Expert utilities *)
module Expert = struct
  let rec filter_by_kind t ~f =
    match t with
    | Property _ -> if f `Property then t else empty
    | Attribute _ -> if f `Attribute then t else empty
    | Hook _ -> if f `Hook then t else empty
    | Handler _ -> if f `Handler then t else empty
    | Style _ -> if f `Style then t else empty
    | Class _ -> if f `Class then t else empty
    | Lazy (lazy t) -> filter_by_kind t ~f
    | Many attrs -> Many (List.map attrs ~f:(filter_by_kind ~f))
    | Many_only_merge_classes_and_styles { attrs; map_styles; map_classes; here } ->
      let attrs = List.map attrs ~f:(filter_by_kind ~f) in
      Many_only_merge_classes_and_styles { attrs; map_styles; map_classes; here }
    | Many_without_merge { attrs; here } ->
      let attrs = List.map attrs ~f:(filter_by_kind ~f) in
      Many_without_merge { attrs; here }
  ;;

  let rec contains_name looking_for = function
    | Property { name; _ } | Attribute { name; _ } | Hook { name; _ } ->
      String.equal looking_for name
    | Handler { name; _ } -> String.equal ("on" ^ name) looking_for
    | Style _ -> String.equal looking_for "style"
    | Class _ -> String.equal looking_for "class"
    | Lazy (lazy t) -> contains_name looking_for t
    | Many attrs
    | Many_only_merge_classes_and_styles { attrs; _ }
    | Many_without_merge { attrs; here = _ } ->
      List.exists ~f:(contains_name looking_for) attrs
  ;;

  let set_explicitly_print_locations bool = explicitly_print_locations := bool
end