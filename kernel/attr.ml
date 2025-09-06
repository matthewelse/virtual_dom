open! Core

module Make (Deps : Attr_intf.Attr_deps) = struct
  (* Event_handler is now handled directly by the JavaScript implementation *)
  module Event_handler = Deps.Event_handler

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

  let create ~here name value =
    Attribute
      { suppress_merge_warnings = false
      ; name
      ; value = Deps.Value.of_string value
      ; here
      }

  let create_float ~here name value =
    Attribute
      { suppress_merge_warnings = false
      ; name
      ; value = Deps.Value.of_string (Deps.Dom_float.to_string value)
      ; here
      }

  let property ~here name value =
    Property { suppress_merge_warnings = false; name; value; here }

  let string_property ~here name value =
    Property
      { suppress_merge_warnings = false
      ; name
      ; value = Deps.Value.of_string value
      ; here
      }

  let bool_property ~here name value =
    Property
      { suppress_merge_warnings = false
      ; name
      ; value = Deps.Value.of_bool value
      ; here
      }

  let style s = Style s
  let class_ c = Class [c]
  let classes c = Class c
  let many attrs = Many attrs
  let empty = Many []

  let suppress_merge_warnings = function
    | Attribute attribute -> Attribute { attribute with suppress_merge_warnings = true }
    | Property property -> Property { property with suppress_merge_warnings = true }
    | t -> t

  let of_opt = function Some t -> t | None -> empty
  let many_without_merge ~here attrs = Many_without_merge { attrs; here }
  let lazy_ lazy_t = Lazy lazy_t
  let combine left right = Many [ left; right ]
  let ( @ ) = combine

  (* Merge accumulator for styles, classes, handlers, hooks *)
  type merge = {
    styles : Css_gen.t;
    classes : string list;
    handlers : Event_handler.t Map.M(String).t;
    hooks : Deps.Hook_system.t Map.M(String).t;
  }

  let empty_merge = {
    styles = Css_gen.empty;
    classes = [];
    handlers = Map.empty (module String);
    hooks = Map.empty (module String);
  }

  let combining_map_add map key value ~combine =
    Map.update map key ~f:(function
      | Some existing_value -> combine ~key existing_value value
      | None -> value)

  (* Core attribute merging logic - platform independent *)
  let rec merge ~combine_styles ~combine_classes acc attrs =
    List.fold attrs ~init:acc ~f:(fun acc attr ->
      match attr with
      | Property { name = _; value = _; suppress_merge_warnings = _; _ } ->
        (* Properties are handled directly, not accumulated *)
        acc
      | Attribute { name = _; value = _; suppress_merge_warnings = _; _ } ->
        (* Attributes are handled directly, not accumulated *)
        acc
      | Handler { name; handler } ->
        { acc with handlers = combining_map_add acc.handlers name handler 
            ~combine:(fun ~key:_ -> Event_handler.combine) }
      | Hook { name; hook } ->
        { acc with hooks = combining_map_add acc.hooks name hook 
            ~combine:(fun ~key:_ _h1 h2 -> h2) } (* TODO: implement proper hook combining *)
      | Style css ->
        { acc with styles = combine_styles acc.styles css }
      | Class classes ->
        { acc with classes = combine_classes acc.classes classes }
      | Many attrs ->
        let sub_merge = merge ~combine_styles ~combine_classes empty_merge attrs in
        { styles = combine_styles acc.styles sub_merge.styles;
          classes = combine_classes acc.classes sub_merge.classes;
          handlers = Map.fold sub_merge.handlers ~init:acc.handlers 
            ~f:(fun ~key ~data handlers -> 
              combining_map_add handlers key data ~combine:(fun ~key:_ -> Event_handler.combine));
          hooks = Map.fold sub_merge.hooks ~init:acc.hooks
            ~f:(fun ~key ~data hooks ->
              combining_map_add hooks key data ~combine:(fun ~key:_ _h1 h2 -> h2));
        }
      | Lazy lazy_attr ->
        merge ~combine_styles ~combine_classes acc [Lazy.force lazy_attr]
      | Many_only_merge_classes_and_styles { attrs; map_styles; map_classes; _ } ->
        let sub_merge = merge ~combine_styles ~combine_classes empty_merge attrs in
        { styles = map_styles (combine_styles acc.styles sub_merge.styles);
          classes = map_classes (combine_classes acc.classes sub_merge.classes);
          handlers = Map.fold sub_merge.handlers ~init:acc.handlers 
            ~f:(fun ~key ~data handlers -> 
              combining_map_add handlers key data ~combine:(fun ~key:_ -> Event_handler.combine));
          hooks = Map.fold sub_merge.hooks ~init:acc.hooks
            ~f:(fun ~key ~data hooks ->
              combining_map_add hooks key data ~combine:(fun ~key:_ _h1 h2 -> h2));
        }
      | Many_without_merge { attrs; _ } ->
        merge ~combine_styles ~combine_classes acc attrs)

  (* Process individual non-merged attributes directly *)
  let rec process_direct_attrs attrs_obj attrs =
    List.iter attrs ~f:(function
      | Property { name; value; suppress_merge_warnings; _ } ->
        let js_name = Deps.Platform_string.of_string name in
        if Deps.Raw_attrs.has_property attrs_obj js_name && not suppress_merge_warnings
        then (* warning logic would go here *) ();
        Deps.Raw_attrs.set_property attrs_obj js_name value
      | Attribute { name; value; suppress_merge_warnings; _ } ->
        let js_name = Deps.Platform_string.of_string name in
        if Deps.Raw_attrs.has_attribute attrs_obj js_name && not suppress_merge_warnings
        then (* warning logic would go here *) ();
        Deps.Raw_attrs.set_attribute attrs_obj js_name value
      | Many attrs -> process_direct_attrs attrs_obj attrs
      | Lazy lazy_attr -> process_direct_attrs attrs_obj [Lazy.force lazy_attr]
      | Many_only_merge_classes_and_styles { attrs; _ } -> process_direct_attrs attrs_obj attrs
      | Many_without_merge { attrs; _ } -> process_direct_attrs attrs_obj attrs
      | Handler _ | Hook _ | Style _ | Class _ -> 
        (* These are handled via merging, not direct processing *)
        ())

  let to_raw_list attrs =
    let attrs_obj = Deps.Raw_attrs.create () in
    
    (* First process direct attributes (Property, Attribute) *)
    process_direct_attrs attrs_obj attrs;
    
    (* Then merge and process accumulated attributes *)
    let merge_result = merge 
      ~combine_styles:Css_gen.combine 
      ~combine_classes:Core.( @ ) 
      empty_merge attrs in
    
    (* Set merged handlers *)
    Map.iteri merge_result.handlers ~f:(fun ~key:name ~data:handler ->
      let js_name = Deps.Platform_string.of_string ("on" ^ name) in
      let f = Event_handler.get_function handler in
      Deps.Raw_attrs.set_property attrs_obj js_name f);
    
    (* Set merged hooks *)
    Map.iteri merge_result.hooks ~f:(fun ~key:name ~data:hook ->
      let js_name = Deps.Platform_string.of_string name in
      let packed_hook = Deps.Hook_system.pack hook in
      Deps.Raw_attrs.set_property attrs_obj js_name packed_hook);
    
    (* Set merged styles *)
    if not (Css_gen.is_empty merge_result.styles) then (
      let style_props = Css_gen.to_string_list merge_result.styles in
      let style_obj = Deps.Raw_attrs.create () in
      List.iter style_props ~f:(fun (k, v) ->
        let key = Deps.Platform_string.of_string k in
        let value = Deps.Value.of_string v in
        Deps.Raw_attrs.set_property style_obj key value);
      let style_name = Deps.Platform_string.of_string "style" in
      let style_value = Deps.Raw_attrs.to_value style_obj in
      Deps.Raw_attrs.set_property attrs_obj style_name style_value
    );
    
    (* Set merged classes *)
    if not (List.is_empty merge_result.classes) then (
      let class_name = Deps.Platform_string.of_string "class" in
      let class_value = Deps.Value.of_string (String.concat merge_result.classes ~sep:" ") in
      Deps.Raw_attrs.set_attribute attrs_obj class_name class_value
    );
    
    attrs_obj

  let to_raw attr =
    match attr with
    | Many [] | Many_without_merge { attrs = []; _ } -> Deps.Raw_attrs.create ()
    | attr -> to_raw_list [attr]
end