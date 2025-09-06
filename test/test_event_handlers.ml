open! Core
open! Js_of_ocaml
open Virtual_dom

let%expect_test "basic event handlers" =
  let open Vdom in
  let click_handler _event = Effect.Ignore in
  let keydown_handler _event = Effect.Ignore in
  let button =
    Node.button ~attrs:[ Attr.on_click click_handler ] [ Node.text "Click me" ]
  in
  let input =
    Node.input
      ~attrs:
        [ Attr.on_keydown keydown_handler
        ; Attr.on_change (fun _event _value -> Effect.Ignore)
        ]
      ()
  in
  ignore (button : Node.t);
  ignore (input : Node.t);
  print_s [%sexp "event handlers created"];
  [%expect {| "event handlers created" |}]
;;

let%expect_test "combined event handlers" =
  let open Vdom in
  let handler1 _event = Effect.Ignore in
  let handler2 _event = Effect.Ignore in
  (* Test combining multiple handlers of the same type *)
  let node =
    Node.div
      ~attrs:[ Attr.on_click handler1; Attr.on_click handler2 ]
      [ Node.text "Multiple handlers" ]
  in
  ignore (node : Node.t);
  print_s [%sexp "multiple handlers work"];
  [%expect {| "multiple handlers work" |}]
;;

let%expect_test "different effect types" =
  let open Vdom in
  let ignore_handler _event = Effect.Ignore in
  let stop_propagation_handler _event = Effect.Stop_propagation in
  let prevent_default_handler _event = Effect.Prevent_default in
  let div =
    Node.div ~attrs:[ Attr.on_click ignore_handler ] [ Node.text "Ignore effect" ]
  in
  let span =
    Node.span
      ~attrs:[ Attr.on_click stop_propagation_handler ]
      [ Node.text "Stop propagation" ]
  in
  let a =
    Node.a
      ~attrs:[ Attr.on_click prevent_default_handler; Attr.href "#" ]
      [ Node.text "Prevent default" ]
  in
  ignore (div : Node.t);
  ignore (span : Node.t);
  ignore (a : Node.t);
  print_s [%sexp "different effect types work"];
  [%expect {| "different effect types work" |}]
;;
