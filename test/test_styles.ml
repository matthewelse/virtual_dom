open! Core
open! Js_of_ocaml
open Virtual_dom

let%expect_test "css_gen integration" =
  let open Vdom in
  let open Css_gen in
  let style =
    background_color (`Name "blue")
    @> color (`Name "white")
    @> uniform_padding (`Px 10)
    @> uniform_margin (`Px 5)
  in
  let node = Node.div ~attrs:[ Attr.style style ] [ Node.text "styled content" ] in
  ignore (node : Node.t);
  print_s [%sexp "styled node created"];
  [%expect {| "styled node created" |}]
;;

let%expect_test "multiple style applications" =
  let open Vdom in
  let open Css_gen in
  let base_style = background_color (`Name "red") in
  let text_style = color (`Name "white") @> font_size (`Px 16) in
  let node =
    Node.div
      ~attrs:[ Attr.style base_style; Attr.style text_style ]
      [ Node.text "multi-styled content" ]
  in
  ignore (node : Node.t);
  print_s [%sexp "styled node created"];
  [%expect {| "styled node created" |}]
;;

let%expect_test "empty styles" =
  let open Vdom in
  let empty_style = Css_gen.empty in
  let node = Node.div ~attrs:[ Attr.style empty_style ] [ Node.text "no styles" ] in
  ignore (node : Node.t);
  print_s [%sexp "styled node created"];
  [%expect {| "styled node created" |}]
;;
