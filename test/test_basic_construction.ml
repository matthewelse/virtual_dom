open! Core
open! Js_of_ocaml
open Virtual_dom

let%expect_test "basic node construction" =
  let open Vdom in
  let node = Node.div ~attrs:[] [ Node.text "hello world" ] in
  ignore (node : Node.t);
  print_s [%sexp "node created successfully"];
  [%expect {| "node created successfully" |}]
;;

let%expect_test "node with attributes" =
  let open Vdom in
  let node =
    Node.div ~attrs:[ Attr.class_ "my-class"; Attr.id "my-id" ] [ Node.text "content" ]
  in
  ignore (node : Node.t);
  print_s [%sexp "node created successfully"];
  [%expect {| "node created successfully" |}]
;;

let%expect_test "nested nodes" =
  let open Vdom in
  let node =
    Node.div
      ~attrs:[]
      [ Node.h1 ~attrs:[] [ Node.text "Title" ]
      ; Node.p ~attrs:[] [ Node.text "Paragraph content" ]
      ; Node.ul
          ~attrs:[]
          [ Node.li ~attrs:[] [ Node.text "Item 1" ]
          ; Node.li ~attrs:[] [ Node.text "Item 2" ]
          ]
      ]
  in
  ignore (node : Node.t);
  print_s [%sexp "node created successfully"];
  [%expect {| "node created successfully" |}]
;;

let%expect_test "text node" =
  let open Vdom in
  let node = Node.text "just text" in
  ignore (node : Node.t);
  print_s [%sexp "text node created"];
  [%expect {| "text node created" |}]
;;

let%expect_test "none node" =
  let open Vdom in
  let node = Node.none in
  ignore (node : Node.t);
  print_s [%sexp "none node created"];
  [%expect {| "none node created" |}]
;;

let%expect_test "fragment node" =
  let open Vdom in
  let node = Node.fragment [ Node.text "first"; Node.text "second" ] in
  ignore (node : Node.t);
  print_s [%sexp "fragment node created"];
  [%expect {| "fragment node created" |}]
;;
