[%%shared
open Eliom_content.Html.F
  let page_head = 
            head
               (title (txt "h42n42"))
               [ css_link
                   ~uri:
                     (make_uri
                        ~service:(Eliom_service.static_dir ())
                        ["css"; "h42n42.css"])
                   () ]
  
let river =
  div
    ~a:[
      a_class ["river"];
      a_id "main-river";
      a_style "position:absolute;
                top:0px; left:0px;
                width:100%; height:80px;
                background-color:blue;
                opacity:0.6;"
                
    ]
    []

let hospital =
  Eliom_content.Html.F.div
    ~a:[
      a_class ["hospital"];
      a_id "main-hospital";
      a_style
        "position:absolute;
         bottom:0px; left:0px;
         width:100%; height:80px;
         background-color:grey;"
    ]
    []

  let my_button = 
              button
                ~a:[a_onclick [%client (fun _ ->
                  Js_of_ocaml.Dom_html.window##alert (Js_of_ocaml.Js.string "Button clicked!");
                  ()
                )]]
                [txt "Click me"]
  

  let page_body = 
            body [
              river;
              hospital;
            ]
  

  let html = 
          html
            page_head
            page_body
        
]

[%%client
open Js_of_ocaml
open Js_of_ocaml_lwt
open Lwt.Infix
open Creet

(* Collision helper: checks if vertical overlap occurs *)
let rects_overlap y size ry rh =
  y < ry +. rh && y +. float_of_int size > ry

let speed = 80.0 +. float_of_int (Random.int 120)
let size = 50

let infect (c: creet) =
  let prob = Random.int 100 in
  if prob < 10 then (
    c#elt##.style##.backgroundColor := Js.string "yellow";
    c#set_status Berserk
  ) else if prob >= 90 then (
    c#elt##.style##.backgroundColor := Js.string "red";
    let new_size = (float_of_int c#get_size) *. 0.85 in
    c#set_size (int_of_float new_size);
    c#elt##.style##.width := Js.string (string_of_int c#get_size ^ "px");
    c#elt##.style##.height := Js.string (string_of_int c#get_size ^ "px");
    c#set_status Mean
  ) else (
    c#elt##.style##.backgroundColor := Js.string "cyan";
    c#set_status Infected
  );
  let new_speed = c#get_speed *. 0.85 in
  c#set_speed new_speed



let heal (c: creet) = 
  c#set_status Healthy;
  c#elt##.style##.backgroundColor := Js.string "green";
  c#set_speed 80.0;
  c#set_size 50;
  c#elt##.style##.width := Js.string (string_of_int c#get_size ^ "px");
  c#elt##.style##.height := Js.string (string_of_int c#get_size ^ "px")

let () =
  Dom_html.window##.onload := Dom_html.handler (fun _ ->

    let river_height = 80. in
    let hospital_height = 80. in
    let window_height = float_of_int Dom_html.window##.innerHeight in

    (* Spawn creeets over time *)
    let rec spawn () =
      let new_creet = new creet ~size ~speed ~color:"green" in

      (* Each creeet checks collision with river or hospital *)
      let rec check_collision () =
        let y = new_creet#get_y in
        let size = new_creet#get_size in
        if rects_overlap y size 0. river_height && new_creet#get_status = Healthy then
          infect new_creet
        else if rects_overlap y size (window_height -. hospital_height) hospital_height && new_creet#is_dragged then
          heal new_creet ;

        Lwt_js.sleep (1.0 /. 60.0) >>= check_collision
      in
      Lwt.async check_collision;

      (* Wait a random time then spawn next creeet *)
      let wait_time = 0.5 +. Random.float 1.5 in
      Lwt_js.sleep wait_time >>= spawn
    in

    Lwt.async spawn;

    Js._true
  )
;;
]





