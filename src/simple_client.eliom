[%%shared
open Eliom_lib
open Eliom_content
open Html.D
]

module Simple_client_app =
  Eliom_registration.App (
  struct
    let application_name = "simple_client"
    let global_data_path = None
  end)

let main_service =
  Eliom_service.create
    ~path:(Eliom_service.Path [])
    ~meth:(Eliom_service.Get Eliom_parameter.unit)
    ()

let () =
  Simple_client_app.register
    ~service:main_service
    (fun () () ->
       Lwt.return
         (Eliom_tools.F.html
            ~title:"simple_client"
            ~css:[["css";"simple_client.css"]]
            Html.F.(body [
              h1 [txt "Welcome from Eliom's distillery!"];
            ])))
