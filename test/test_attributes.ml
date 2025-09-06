open! Core
open! Js_of_ocaml
open Virtual_dom

let%expect_test "basic attributes" =
  let open Vdom in
  (* Test individual attribute creation *)
  let class_attr = Attr.class_ "test-class" in
  let id_attr = Attr.id "test-id" in
  let style_attr = Attr.style (Css_gen.background_color (`Name "red")) in
  (* These are opaque so we can't inspect them directly, but we can check they compile *)
  ignore (class_attr, id_attr, style_attr);
  print_s [%sexp "attributes created successfully"];
  [%expect {| "attributes created successfully" |}]
;;

let%expect_test "attribute combinations" =
  let open Vdom in
  let combined = Attr.(class_ "class1" @ class_ "class2" @ id "my-id") in
  let many_attrs =
    Attr.many
      [ Attr.class_ "class1"; Attr.class_ "class2"; Attr.id "my-id"; Attr.disabled ]
  in
  ignore (combined, many_attrs);
  print_s [%sexp "combined attributes created"];
  [%expect {| "combined attributes created" |}]
;;

let%expect_test "empty and none attributes" =
  let open Vdom in
  let empty_attr = Attr.empty in
  let none_attr = Attr.of_opt None in
  let some_attr = Attr.of_opt (Some (Attr.class_ "test")) in
  ignore (empty_attr, none_attr, some_attr);
  print_s [%sexp "optional attributes handled"];
  [%expect {| "optional attributes handled" |}]
;;

let%expect_test "boolean attributes" =
  let open Vdom in
  let disabled = Attr.disabled in
  let checked = Attr.checked in
  let hidden = Attr.hidden in
  let readonly = Attr.readonly in
  let selected = Attr.selected in
  ignore (disabled, checked, hidden, readonly, selected);
  print_s [%sexp "boolean attributes created"];
  [%expect {| "boolean attributes created" |}]
;;

let%expect_test "string attributes" =
  let open Vdom in
  let href = Attr.href "https://example.com" in
  let placeholder = Attr.placeholder "Enter text..." in
  let name = Attr.name "username" in
  let role = Attr.role "button" in
  ignore (href, placeholder, name, role);
  print_s [%sexp "string attributes created"];
  [%expect {| "string attributes created" |}]
;;
