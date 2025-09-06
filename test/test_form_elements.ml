open! Core
open! Js_of_ocaml
open Virtual_dom

let%expect_test "input elements" =
  let open Vdom in
  let text_input =
    Node.input
      ~attrs:[ Attr.type_ "text"; Attr.placeholder "Enter text"; Attr.name "username" ]
      ()
  in
  let password_input =
    Node.input
      ~attrs:
        [ Attr.type_ "password"; Attr.placeholder "Password"; Attr.create "required" "" ]
      ()
  in
  let checkbox =
    Node.input ~attrs:[ Attr.type_ "checkbox"; Attr.checked; Attr.name "agree" ] ()
  in
  ignore (text_input : Node.t);
  ignore (password_input : Node.t);
  ignore (checkbox : Node.t);
  print_s [%sexp "input elements created"];
  [%expect {| "input elements created" |}]
;;

let%expect_test "select elements" =
  let open Vdom in
  let select =
    Node.select
      ~attrs:[ Attr.name "country" ]
      [ Node.option
          ~attrs:[ Attr.value "us"; Attr.selected ]
          [ Node.text "United States" ]
      ; Node.option ~attrs:[ Attr.value "ca" ] [ Node.text "Canada" ]
      ]
  in
  ignore (select : Node.t);
  print_s [%sexp "select element created"];
  [%expect {| "select element created" |}]
;;

let%expect_test "textarea element" =
  let open Vdom in
  let textarea =
    Node.textarea
      ~attrs:[ Attr.placeholder "Enter your message"; Attr.rows 5; Attr.cols 40 ]
      [ Node.text "Default content" ]
  in
  ignore (textarea : Node.t);
  print_s [%sexp "textarea element created"];
  [%expect {| "textarea element created" |}]
;;

let%expect_test "form with validation" =
  let open Vdom in
  let form =
    Node.form
      ~attrs:[ Attr.create "method" "post"; Attr.create "action" "/submit" ]
      [ Node.div
          ~attrs:[]
          [ Node.label ~attrs:[ Attr.for_ "email" ] [ Node.text "Email:" ]
          ; Node.input
              ~attrs:
                [ Attr.type_ "email"
                ; Attr.id "email"
                ; Attr.create "required" ""
                ; Attr.create "pattern" "[a-z0-9._%+-]+@[a-z0-9.-]+\\.[a-z]{2,}$"
                ]
              ()
          ]
      ; Node.button ~attrs:[ Attr.type_ "submit" ] [ Node.text "Submit" ]
      ]
  in
  ignore (form : Node.t);
  print_s [%sexp "form with validation created"];
  [%expect {| "form with validation created" |}]
;;
