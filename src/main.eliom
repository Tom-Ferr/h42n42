[%%shared
open Eliom_lib
open Eliom_content
open Html.D
]

module H2N42_app =
  Eliom_registration.App (
    struct
    let application_name = "h2n42"
    let global_data_path = None
  end)

(* Services *)
let main_service =
  Eliom_service.create
    ~path:(Eliom_service.Path [])
    ~meth:(Eliom_service.Get Eliom_parameter.unit)
    ()

let game_service =
  Eliom_service.create
    ~path:(Eliom_service.Path ["game"])
    ~meth:(Eliom_service.Get Eliom_parameter.unit)
    ()

(* Pages *)
let main_page =
  body 
  [
    h1 [txt "Welcome from Eliom's distillery!"];
    p [a ~service:game_service [txt "Start"] ()];
    button ~a:[a_id "click-save-btn"] [txt "Click & Save"];
  ]

let game_page =
  body 
  [
        h1 [txt "Here the Game starts!"];
    p [a ~service:main_service [txt "Home"] ()];
  ]

(* Register services *)
let () =
  H2N42_app.register
    ~service:main_service
    (fun () () ->
       Lwt.return
         (Eliom_tools.F.html
            ~title:"h2n42"
            ~css:[["css";"h2n42.css"]]
            main_page))

let () =
  H2N42_app.register
    ~service:game_service
    (fun () () ->
       Lwt.return
         (Eliom_tools.F.html
            ~title:"h2n42"
            ~css:[["css";"h2n42.css"]]
            game_page))

[%%client
open Js_of_ocaml
open Js_of_ocaml_lwt
open Js_of_ocaml_lwt.Lwt_js_events

let () =
  Lwt.async (fun () ->
    Lwt_js_events.onload () >>= fun _ ->
    match Dom_html.getElementById_opt "click-save-btn" with
    | Some btn ->
        clicks btn (fun _ _ ->
          Dom_html.window##alert (Js.string "Button clicked!");
          Lwt.return_unit
        ) |> ignore;
        Lwt.return_unit
    | None ->
        Dom_html.window##alert (Js.string "Button not found!");
        Lwt.return_unit
  )
]

