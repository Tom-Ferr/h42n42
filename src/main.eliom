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


let main_page = 
body 
[
  h1 [txt "Welcome from Eliom's distillery!"];
  p [a ~service:game_service [txt "Start"] ()];
]



let game_page = 
body 
[
  h1 [txt "Here the Game starts!"];
  p [a ~service:main_service [txt "Home"] ()];
]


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