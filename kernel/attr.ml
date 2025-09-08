open! Core

module Make (Deps : Attr_intf.Attr_deps) = struct
  module Event_handler = Deps.Event_handler

  module Raw = struct
    module Attrs = Deps.Raw_attrs
  end

  module Type_id = Deps.Event_types

  let explicitly_print_locations = ref false

  (** This has 3 kinds of constructors.
      {v
      - constructors for properties / attributes for which we
        have written first class ocaml representations (so far only Style,
        Class, and Handler)

      - Those which we immediately convert into Js called Raw, which
        in turn has two cases:
        - Property for properties on the DOM
        - Attribute for attributes on the DOM

      - Hooks, which register callbacks on property addition and removal.
      v}

      Generally speaking one should avoid creating a property or attribute for something
      for which we have a first class representation. *)

  type t =
    | Property of
        { suppress_merge_warnings : bool
        ; name : string
        ; value : Deps.Value.t
        ; here : Source_code_position.t
        }
    | Attribute of
        { suppress_merge_warnings : bool
        ; name : string
        ; value : Deps.Value.t
        ; here : Source_code_position.t
        }
    | Handler of
        { name : string
        ; handler : Event_handler.t
        }
    | Hook of
        { name : string
        ; hook : Deps.Hook_system.t
        }
    | Style of Css_gen.t
    | Class of string list
    | Many of t list
    | Lazy of t Lazy.t
    | Many_only_merge_classes_and_styles of
        { attrs : t list
        ; map_styles : Css_gen.t -> Css_gen.t
        ; map_classes : string list -> string list
        ; here : Source_code_position.t
        }
    | Many_without_merge of
        { attrs : t list
        ; here : Source_code_position.t
        }

  let create ~(here : [%call_pos]) name value =
    Attribute
      { suppress_merge_warnings = false; name; value = Deps.Value.of_string value; here }
  ;;

  let create_float ~(here : [%call_pos]) name value =
    Attribute
      { suppress_merge_warnings = false
      ; name
      ; value = Deps.Value.of_string (Deps.Dom_float.to_string value)
      ; here
      }
  ;;

  let property ~(here : [%call_pos]) name value =
    Property { suppress_merge_warnings = false; name; value; here }
  ;;

  let string_property ~(here : [%call_pos]) name value =
    Property
      { suppress_merge_warnings = false; name; value = Deps.Value.of_string value; here }
  ;;

  let bool_property ~(here : [%call_pos]) name value =
    Property
      { suppress_merge_warnings = false; name; value = Deps.Value.of_bool value; here }
  ;;

  let suppress_merge_warnings = function
    | Attribute attribute -> Attribute { attribute with suppress_merge_warnings = true }
    | Property property -> Property { property with suppress_merge_warnings = true }
    | t -> t
  ;;

  let create_hook name hook = Hook { name; hook }
  let many attrs = Many attrs
  let many_without_merge ~(here : [%call_pos]) attrs = Many_without_merge { attrs; here }
  let empty = Many []
  let lazy_ lazy_t = Lazy lazy_t
  let combine left right = Many [ left; right ]
  let ( @ ) = combine

  let of_opt = function
    | None -> empty
    | Some t -> t
  ;;

  module Unmerged_warning_mode = struct
    type t =
      | No_warnings
      | All_warnings
      | Stop_after_quota of int

    let warning_count = ref 0
    let current = ref (Stop_after_quota 100)

    let warn_s ~here s =
      incr warning_count;
      let add_location s =
        match s with
        | Sexp.List x ->
          Sexp.List (List.append x [ [%message (here : Source_code_position.t)] ])
        | Atom s -> List [ Atom s; [%message (here : Source_code_position.t)] ]
      in
      let s =
        (* NOTE: Similar to async, we sometimes intentionally hide the location to avoid
         introducing brittleness. We could revisit this at some point in the future. *)
        let location_might_be_noisy =
          Source_code_position.is_dummy here
          || Dynamic.get Backtrace.elide
          || (not (Backtrace.Exn.am_recording ()))
          || am_running_test
        in
        if !explicitly_print_locations
        then add_location s
        else if location_might_be_noisy
        then s
        else add_location s
      in
      match !current with
      | No_warnings -> ()
      | All_warnings -> eprint_s s
      | Stop_after_quota quota ->
        let warning_count = !warning_count in
        if warning_count <= quota
        then (
          eprint_s s;
          if warning_count = quota
          then
            eprint_s
              [%message
                "WARNING: reached warning message quota; no more messages will be printed"
                  (quota : int)])
    ;;

    module For_testing = struct
      let reset_warning_count () = warning_count := 0
    end
  end

  type merge =
    { styles : Css_gen.t
    ; classes : string list
    ; handlers : Event_handler.t Map.M(String).t
    ; hooks : Deps.Hook_system.t Map.M(String).t
    }

  let combining_map_add map key value ~combine =
    Map.update map key ~f:(function
      | Some existing_value -> combine ~key existing_value value
      | None -> value)
  ;;

  let empty_merge =
    { styles = Css_gen.empty
    ; classes = []
    ; handlers = Map.empty (module String)
    ; hooks = Map.empty (module String)
    }
  ;;

  let to_raw attr =
    let attrs = [ attr ] in
    (* TODO: this comment is a bit out of place given that this can be used for native
       code. *)
    (* When input elements have their value set to what it already is
     the cursor gets moved to the end of the field even when the user
     is editing in the middle. SoftSetHook (from ./soft-set-hook.js)
     compares before setting, avoiding the problem just like in
     https://github.com/Matt-Esch/virtual-dom/blob/947ecf92b67d25bb693a0f625fa8e90c099887d5/virtual-hyperscript/index.js#L43-L51

     note that Elm's virtual-dom includes a workaround for this so
     if we switch to that the workaround here will be unnecessary.
     https://github.com/elm-lang/virtual-dom/blob/17b30fb7de48672565d6227d33c0176f075786db/src/Native/VirtualDom.js#L434-L439
    *)
    let attrs_obj : Raw.Attrs.t = Raw.Attrs.create () in
    (* [take_second_*] is the trivial merge function (i.e. no merge at all); it
     takes two attributes of the same kind, ignores a first, and emits
     a warning if [warn_about_unmerged_attributes] is enabled. *)
    let take_second_styles ~here first second =
      if not (Css_gen.is_empty first)
      then
        Unmerged_warning_mode.warn_s
          ~here
          [%message
            "WARNING: not combining styles" (first : Css_gen.t) (second : Css_gen.t)];
      second
    in
    let take_second_classes ~here first second =
      if not (List.is_empty first)
      then (
        let first = List.sort ~compare:[%compare: string] first in
        let second = List.sort ~compare:[%compare: string] second in
        Unmerged_warning_mode.warn_s
          ~here
          [%message
            "WARNING: not combining classes" (first : string list) (second : string list)]);
      second
    in
    let take_second_handler ~here ~key:name _first second =
      Unmerged_warning_mode.warn_s
        ~here
        [%message "WARNING: not combining handlers" (name : string)];
      second
    in
    let take_second_hook ~here ~key:name _first second =
      Unmerged_warning_mode.warn_s
        ~here
        [%message "WARNING: not combining hooks" (name : string)];
      second
    in
    (* We merge attributes when they are written to the raw attribute object,
     rather than when the user-facing merge functions ([many], [combine], and
     [@]) are called. This strategy is better in both speed and memory usage,
     since it means we do not need to concatenate the list of "unmergeable"
     attributes (Property and Attribute); instead, we can iterate through the
     tree of attributes and eagerly write unmergeable attributes to the
     attribute object as we find them. If two unmergeable attributes have the
     same name, the second will simply overwrite the first, as desired.

     In order to preserve the existing behavior of the [Multi] module (that is,
     it must be possible to merge classes and styles, but not hooks and
     handlers), we introduce the workaround constructor
     [Many_only_merge_classes_and_styles].

     There are thus three cases that each have different merge behaviors:
     - Simple lists - no merging
     - Lists wrapped in a [Many] - merges classes, styles, hooks, and handlers
     - Lists wrapped in a [Many_only_merge_classes_and_styles] - merges classes and styles

     To avoid duplicating the match expression logic, we paremeterize it by the
     merging behavior, since "no merge" really means "merge by taking the
     second one". *)
    let rec merge ~combine_hook ~combine_handler ~combine_styles ~combine_classes acc =
      List.fold ~init:acc ~f:(fun acc attr ->
        match attr with
        | Property { suppress_merge_warnings; name; value; here } ->
          if Raw.Attrs.has_property attrs_obj name && not suppress_merge_warnings
          then
            Unmerged_warning_mode.warn_s
              ~here
              [%message "WARNING: not combining properties" (name : string)];
          Raw.Attrs.set_property attrs_obj name value;
          acc
        | Attribute { suppress_merge_warnings; name; value; here } ->
          if Raw.Attrs.has_attribute attrs_obj name && not suppress_merge_warnings
          then
            Unmerged_warning_mode.warn_s
              ~here
              [%message "WARNING: not combining attributes" (name : string)];
          Raw.Attrs.set_attribute attrs_obj name value;
          acc
        | Style new_styles -> { acc with styles = combine_styles acc.styles new_styles }
        | Class new_classes ->
          { acc with classes = combine_classes acc.classes new_classes }
        | Hook { name; hook } ->
          { acc with hooks = combining_map_add acc.hooks name hook ~combine:combine_hook }
        | Handler { name; handler } ->
          { acc with
            handlers =
              combining_map_add acc.handlers name handler ~combine:combine_handler
          }
        | Lazy (lazy t) ->
          merge ~combine_hook ~combine_handler ~combine_styles ~combine_classes acc [ t ]
        | Many attrs ->
          let sub_merge =
            merge
              ~combine_hook:(fun ~key:_ -> Deps.Hook_system.combine)
              ~combine_handler:(fun ~key:_ -> Event_handler.combine)
              ~combine_styles:Css_gen.combine
              ~combine_classes:Core.( @ )
              empty_merge
              attrs
          in
          { styles = combine_styles acc.styles sub_merge.styles
          ; classes = combine_classes acc.classes sub_merge.classes
          ; handlers =
              Map.merge_skewed acc.handlers sub_merge.handlers ~combine:combine_handler
          ; hooks = Map.merge_skewed acc.hooks sub_merge.hooks ~combine:combine_hook
          }
        | Many_only_merge_classes_and_styles { attrs; map_styles; map_classes; here } ->
          let sub_merge =
            merge
              ~combine_hook:(take_second_hook ~here)
              ~combine_handler:(take_second_handler ~here)
              ~combine_styles:Css_gen.combine
              ~combine_classes:Core.( @ )
              empty_merge
              attrs
          in
          { styles = map_styles (combine_styles acc.styles sub_merge.styles)
          ; classes = map_classes (combine_classes acc.classes sub_merge.classes)
          ; handlers =
              Map.merge_skewed acc.handlers sub_merge.handlers ~combine:combine_handler
          ; hooks = Map.merge_skewed acc.hooks sub_merge.hooks ~combine:combine_hook
          }
        | Many_without_merge { attrs; here } ->
          let sub_merge =
            merge
              ~combine_hook:(take_second_hook ~here)
              ~combine_handler:(take_second_handler ~here)
              ~combine_styles:(take_second_styles ~here)
              ~combine_classes:(take_second_classes ~here)
              empty_merge
              attrs
          in
          { styles = combine_styles acc.styles sub_merge.styles
          ; classes = combine_classes acc.classes sub_merge.classes
          ; handlers =
              Map.merge_skewed acc.handlers sub_merge.handlers ~combine:combine_handler
          ; hooks = Map.merge_skewed acc.hooks sub_merge.hooks ~combine:combine_hook
          })
    in
    let merge =
      merge
        ~combine_hook:(take_second_hook ~here:[%here])
        ~combine_handler:(take_second_handler ~here:[%here])
        ~combine_styles:(take_second_styles ~here:[%here])
        ~combine_classes:(take_second_classes ~here:[%here])
        empty_merge
        attrs
    in
    Map.iteri merge.hooks ~f:(fun ~key:name ~data:hook ->
      Raw.Attrs.set_property attrs_obj name (Deps.Hook_system.pack hook));
    Map.iteri merge.handlers ~f:(fun ~key:name ~data:handler ->
      let f = Event_handler.get_function handler in
      Raw.Attrs.set_property attrs_obj ("on" ^ name) f);
    let () =
      if not (Css_gen.is_empty merge.styles)
      then (
        let props = Css_gen.to_string_list merge.styles in
        let obj = Raw.Attrs.create () in
        List.iter props ~f:(fun (k, v) ->
          Raw.Attrs.set_property obj k (Deps.Value.of_string v));
        Raw.Attrs.set_property attrs_obj "style" (Raw.Attrs.to_value obj))
    in
    let () =
      if List.is_empty merge.classes
      then ()
      else
        Raw.Attrs.set_attribute
          attrs_obj
          "class"
          (Deps.Value.of_string (String.concat merge.classes ~sep:" "))
    in
    attrs_obj
  ;;

  let to_raw attr =
    match attr with
    | Many [] | Many_without_merge { attrs = []; here = _ } -> Raw.Attrs.create ()
    | attr -> to_raw attr
  ;;

  let style css = Style css
  let class_ classname = Class [ classname ]
  let classes' classes = Class (Set.to_list classes)
  let classes classnames = Class classnames
  let id ~(here : [%call_pos]) s = create ~here "id" s
  let name ~(here : [%call_pos]) s = create ~here "name" s
  let href ~(here : [%call_pos]) r = create ~here "href" r
  let rel ~(here : [%call_pos]) r = create ~here "rel" r
  let label ~(here : [%call_pos]) r = create ~here "label" r
  let target ~(here : [%call_pos]) s = create ~here "target" s
  let checked = create ~here:[%here] "checked" ""
  let checked_prop ~(here : [%call_pos]) b = bool_property ~here "checked" b
  let selected = create ~here:[%here] "selected" ""
  let hidden = create ~here:[%here] "hidden" ""
  let readonly = create ~here:[%here] "readonly" ""
  let disabled = create ~here:[%here] "disabled" ""
  let disabled' b = if b then disabled else empty
  let inert = create ~here:[%here] "inert" ""
  let placeholder ~(here : [%call_pos]) x = create ~here "placeholder" x
  let role ~(here : [%call_pos]) r = create ~here "role" r

  let autofocus ~(here : [%call_pos]) = function
    | true -> create ~here "autofocus" ""
    | false -> empty
  ;;

  let allow ~(here : [%call_pos]) x = create ~here "allow" x
  let for_ ~(here : [%call_pos]) x = create ~here "for" x
  let type_ ~(here : [%call_pos]) x = create ~here "type" x
  let value ~(here : [%call_pos]) x = create ~here "value" x
  let value_prop ~(here : [%call_pos]) x = string_property ~here "value" x
  let tabindex ~(here : [%call_pos]) x = create ~here "tabindex" (Int.to_string x)
  let title ~(here : [%call_pos]) x = create ~here "title" x
  let alt ~(here : [%call_pos]) x = create ~here "alt" x
  let src ~(here : [%call_pos]) x = create ~here "src" x
  let open_ = create ~here:[%here] "open" ""
  let start ~(here : [%call_pos]) x = create ~here "start" (Int.to_string x)
  let min ~(here : [%call_pos]) x = create_float ~here "min" x
  let max ~(here : [%call_pos]) x = create_float ~here "max" x
  let min_date ~(here : [%call_pos]) x = create ~here "min" (Date.to_string x)
  let max_date ~(here : [%call_pos]) x = create ~here "max" (Date.to_string x)

  let min_date_time ~(here : [%call_pos]) x =
    create ~here "min" (Date.to_string x ^ "T00:00")
  ;;

  let max_date_time ~(here : [%call_pos]) x =
    create ~here "max" (Date.to_string x ^ "T23:59")
  ;;

  let colspan ~(here : [%call_pos]) x = create ~here "colspan" (Int.to_string x)
  let rowspan ~(here : [%call_pos]) x = create ~here "rowspan" (Int.to_string x)
  let rows ~(here : [%call_pos]) x = create ~here "rows" (Int.to_string x)
  let cols ~(here : [%call_pos]) x = create ~here "cols" (Int.to_string x)
  let draggable ~(here : [%call_pos]) b = create ~here "draggable" (Bool.to_string b)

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

  let css_var ~name v = create ~here:[%here] ("--" ^ name) v

  let on type_id name (handler : 'a -> unit Ui_effect.t) : t =
    let event_handler = Deps.Event_handler.create ~type_id ~handler in
    Handler { name; handler = event_handler }
  ;;

  let on_focus = on Type_id.focus_event_id "focus"
  let on_blur = on Type_id.focus_event_id "blur"
  let on_cancel = on Type_id.base_event_id "cancel"
  let on_click = on Type_id.mouse_event_id "click"
  let on_close = on Type_id.base_event_id "close"
  let on_contextmenu = on Type_id.mouse_event_id "contextmenu"
  let on_double_click = on Type_id.mouse_event_id "dblclick"
  let on_drag = on Type_id.drag_event_id "drag"
  let on_dragstart = on Type_id.drag_event_id "dragstart"
  let on_dragend = on Type_id.drag_event_id "dragend"
  let on_dragenter = on Type_id.drag_event_id "dragenter"
  let on_dragleave = on Type_id.drag_event_id "dragleave"
  let on_dragover = on Type_id.drag_event_id "dragover"
  let on_drop = on Type_id.drag_event_id "drop"
  let on_mousemove = on Type_id.mouse_event_id "mousemove"
  let on_mouseup = on Type_id.mouse_event_id "mouseup"
  let on_mousedown = on Type_id.mouse_event_id "mousedown"
  let on_mouseenter = on Type_id.mouse_event_id "mouseenter"
  let on_mouseleave = on Type_id.mouse_event_id "mouseleave"
  let on_mouseover = on Type_id.mouse_event_id "mouseover"
  let on_mouseout = on Type_id.mouse_event_id "mouseout"
  let on_keyup = on Type_id.keyboard_event_id "keyup"
  let on_keypress = on Type_id.keyboard_event_id "keypress"
  let on_keydown = on Type_id.keyboard_event_id "keydown"
  let on_scroll = on Type_id.base_event_id "scroll"
  let on_load = on Type_id.base_event_id "load"
  let on_error = on Type_id.base_event_id "error"
  let on_submit = on Type_id.submit_event_id "submit"
  let on_toggle = on Type_id.base_event_id "toggle"
  let on_pointerdown = on Type_id.pointer_event_id "pointerdown"
  let on_pointerup = on Type_id.pointer_event_id "pointerup"
  let on_pointermove = on Type_id.pointer_event_id "pointermove"
  let on_pointerenter = on Type_id.pointer_event_id "pointerenter"
  let on_pointerleave = on Type_id.pointer_event_id "pointerleave"
  let on_mousewheel = on Type_id.mousewheel_event_id "mousewheel"
  let on_wheel = on Type_id.wheel_event_id "wheel"
  let on_copy = on Type_id.clipboard_event_id "copy"
  let on_cut = on Type_id.clipboard_event_id "cut"
  let on_paste = on Type_id.clipboard_event_id "paste"
  let on_reset = on Type_id.base_event_id "reset"
  let on_animationend = on Type_id.animation_event_id "animationend"

  module Expert = struct
    let set_explicitly_print_locations bool = explicitly_print_locations := bool
  end
end
