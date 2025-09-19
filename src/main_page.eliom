let%shared page_head = Eliom_content.Html.F.(
          (head
             (title (txt "h42n42"))
             [ css_link
                 ~uri:
                   (make_uri
                      ~service:(Eliom_service.static_dir ())
                      ["css"; "h42n42.css"])
                 () ])
)


let%shared my_button = Eliom_content.Html.F.(
            button
              ~a:[a_onclick [%client (fun _ ->
                Js_of_ocaml.Dom_html.window##alert (Js_of_ocaml.Js.string "Button clicked!");
                ()
              )]]
              [txt "Click me"]
)

let%shared page_body = Eliom_content.Html.F.(
          (body [
            h1 [txt "Welcome to Eliom!"];
            my_button
          ])
)


let%shared html = Eliom_content.Html.F.(
        html
          page_head
          page_body
      )