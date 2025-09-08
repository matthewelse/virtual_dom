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
include Virtual_dom_kernel.Attr.Make (Attr_js_impl.Attr_deps)

(* Re-add the convenience functions with proper call_pos support *)
let create ~(here : [%call_pos]) name value = create ~here name value
let create_float ~(here : [%call_pos]) name value = create_float ~here name value
let property ~(here : [%call_pos]) name value = property ~here name value
let string_property ~(here : [%call_pos]) name value = string_property ~here name value
let bool_property ~(here : [%call_pos]) name value = bool_property ~here name value
let many_without_merge ~(here : [%call_pos]) attrs = many_without_merge ~here attrs

(* CSS and style convenience functions that are not in kernel *)
let style css = Style css
let class_ classname = Class [ classname ]
let classes classnames = Class classnames

(* Platform-specific event handler creation for special cases *)
let on type_id name (handler : #Dom_html.event Js.t -> unit Ui_effect.t) : t =
  let handler = Attr_js_impl.Event_handler.create ~handler ~type_id in
  Handler { name; handler }
;;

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

let on_change = on_input_event Attr_js_impl.Event_types.base_event_id "change"
let on_input = on_input_event Attr_js_impl.Event_types.base_event_id "input"

let on_file_input handler =
  on Attr_js_impl.Event_types.base_event_id "input" (fun ev ->
    Js.Opt.case ev##.target const_ignore (fun target ->
      Js.Opt.case (Dom_html.CoerceTo.input target) const_ignore (fun target ->
        handler ev target##.files)))
;;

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
  ;;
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
    ;;

    let on_mount = `Schedule_animation_frame on_mount
    let update ~old_input:_ ~new_input:_ () _ = ()
    let destroy _ () _ = ()
  end

  module Hook = Hooks.Make (T)

  let attr `Read_the_docs__this_hook_is_unpredictable ~after =
    create_hook "single-focus-hook" (Hook.create after)
  ;;
end

module No_op_hook (M : sig
    module Input : Hooks_intf.Input

    val name : string
  end) =
struct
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
