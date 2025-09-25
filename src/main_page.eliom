[%%shared
open Eliom_content.Html.F

type modes =
  | Running
  | Over
  | Set

let game_state = ref Running

let page_head =
  head
    (title (txt "h42n42"))
    [ css_link
        ~uri:(make_uri ~service:(Eliom_service.static_dir ()) ["css"; "h42n42.css"])
        ()
    ]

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
    ] []

let hospital =
  div
    ~a:[
      a_class ["hospital"];
      a_id "main-hospital";
      a_style "position:absolute;
         bottom:0px; left:0px;
         width:100%; height:80px;
         background-color:grey;"
    ] []

let page_body =
  body (
    if !game_state = Running then
      [ river; hospital ]
    else
      [ div [] ]
  )

let html = html page_head page_body
]

[%%client
open Js_of_ocaml
open Js_of_ocaml_lwt
open Lwt.Infix
open Creet
open Quadtree

(* Init randomness once *)
let () = Random.init (int_of_float (Js_of_ocaml.Js.date##now))

let speed = ref 120.
let size = 50
let infection_duration = 20.0  (* seconds before an infected creeet dies *)
let spawn_time = 2.0

let all_creets : creet list ref = ref []

(* Infect a creet *)
let infect (c: creet) =
  let prob = Random.int 100 in
  let start_size = float_of_int c#get_size in
  let start_time = Js_of_ocaml.Js.date##now in

  let size_factor elapsed =
    if c#get_status = Berserk then
      1. +. 3. *. (elapsed /. infection_duration)  (* linear 1× → 4× *)
    else 1.
  in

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
    c#elt##.style##.backgroundColor := Js.string "magenta";
    c#set_status Infected
  );

  (* Reduce speed *)
  let new_speed = c#get_speed *. 0.85 in
  c#set_speed new_speed;

  (* Infection + Berserk growth timer *)
  Lwt.async (fun () ->
    let rec loop () =
      let elapsed = (Js_of_ocaml.Js.date##now -. start_time) /. 1000.0 in
      if c#get_status = Berserk then (
        let factor = size_factor elapsed in
        let new_size = int_of_float (start_size *. factor) in
        c#set_size new_size;
        c#elt##.style##.width := Js.string (string_of_int new_size ^ "px");
        c#elt##.style##.height := Js.string (string_of_int new_size ^ "px");
      );
      if elapsed < infection_duration then
        Lwt_js.sleep (1.0 /. 60.0) >>= loop
      else (
        match c#get_status with
        | Healthy -> Lwt.return_unit
        | _ ->
          all_creets := List.filter (fun x -> x != c) !all_creets;
          Js_of_ocaml.Dom.removeChild Dom_html.document##.body (c#elt :> Dom.node Js.t);
          Lwt.return_unit
      )
    in
    loop ()
  )

(* Heal a creet *)
let heal (c: creet) =
  c#set_status Healthy;
  c#elt##.style##.backgroundColor := Js.string "green";
  c#set_speed !speed;
  c#set_size size;
  c#elt##.style##.width := Js.string (string_of_int c#get_size ^ "px");
  c#elt##.style##.height := Js.string (string_of_int c#get_size ^ "px")



let () =
  if !game_state = Running then begin
    Dom_html.window##.onload := Dom_html.handler (fun _ ->

      let game_over () =
        let text = Dom_html.createDiv Dom_html.document in
          text##.innerHTML := Js.string "GAME OVER";
          text##.style##.position := Js.string "absolute";
          text##.style##.top := Js.string "50%";
          text##.style##.left := Js.string "50%";
          text##.style##.transform := Js.string "translate(-50%, -50%)";
          text##.style##.fontSize := Js.string "48px";
          text##.style##.color := Js.string "red";
          text##.style##.textAlign := Js.string "center";
          Dom_html.document##.body##appendChild (text :> Dom.node Js.t) |> ignore in

      let river_height = 80. in
      let hospital_height = 80. in
      let window_width = float_of_int Dom_html.window##.innerWidth in
      let window_height = float_of_int Dom_html.window##.innerHeight in

      let collision_pairs : (int * int, unit) Hashtbl.t = Hashtbl.create 100 in

      (* Collision loop *)
      let rec check_collisions () =
        let boundary = { x=0.; y=0.; w=window_width; h=window_height } in
        let qt = new quadtree ~boundary ~capacity:4 in

        List.iter (fun c ->
          let r = { x=c#get_x; y=c#get_y; w=float_of_int c#get_size; h=float_of_int c#get_size } in
          ignore (qt#insert (r, c))
        ) !all_creets;

        List.iter (fun c ->
          let r = { x=c#get_x; y=c#get_y; w=float_of_int c#get_size; h=float_of_int c#get_size } in
          let found = ref [] in
          qt#query r found;

          List.iter (fun (_, other) ->
            if not (c == other) then
              let key = (min c#id other#id, max c#id other#id) in
              if not (Hashtbl.mem collision_pairs key) then (
                Hashtbl.add collision_pairs key ();
                if c#get_status = Healthy && other#get_status <> Healthy && not c#is_dragged then
                  let prob = Random.int 100 in
                  if prob < 2 then infect c
              ) else
                Hashtbl.remove collision_pairs key
          ) !found;

          if c#get_status = Mean then (
            let rec nearest radius =
              if radius > 2000. then None
              else
                let search_rect = { x = c#get_x -. radius;
                                    y = c#get_y -. radius;
                                    w = 2. *. radius;
                                    h = 2. *. radius } in
                let nearby = ref [] in
                qt#query search_rect nearby;
                let healthy = List.filter_map (fun (_, other) ->
                  if other#get_status = Healthy && other != c then Some other else None
                ) !nearby in
                match healthy with
                | [] -> nearest (radius *. 2.)
                | _ ->
                  Some (List.fold_left (fun closest other ->
                    let dx = c#get_x -. other#get_x in
                    let dy = c#get_y -. other#get_y in
                    let d2 = dx *. dx +. dy *. dy in
                    match closest with
                    | None -> Some (other, d2)
                    | Some (_, cd2) when d2 < cd2 -> Some (other, d2)
                    | Some _ -> closest
                  ) None healthy |> Option.get |> fst)
            in
            match nearest 100. with
            | Some target -> c#set_target target#get_x target#get_y
            | None -> ()
          )
        ) !all_creets;

        Lwt_js.sleep (1.0 /. 60.0) >>= check_collisions
      in
      Lwt.async check_collisions;

      (* Spawn creeets *)
      let spawn () =
        speed := !speed +. 1.;
        let new_creet = new creet ~size ~speed:!speed ~color:"green" in
        all_creets := new_creet :: !all_creets;

        let rec check_river_hospital () =
          let y = new_creet#get_y in
          let size = new_creet#get_size in
          if y < river_height && new_creet#get_status = Healthy && not new_creet#is_dragged then
            infect new_creet
          else if y +. float_of_int size > window_height -. hospital_height && new_creet#is_dragged then
            heal new_creet;
          Lwt_js.sleep (1.0 /. 60.0) >>= check_river_hospital
        in
        Lwt.async check_river_hospital;
      in
      let rec check_creets () =
      match !all_creets with
      | [] ->
          game_over ();
          Lwt.return_unit
      | _ ->
          if List.exists (fun c -> c#get_status = Healthy) !all_creets then
            spawn ()
          else
            ();
          Lwt_js.sleep spawn_time >>= check_creets
      in
      
      let start_game () =
        spawn ();
        Lwt_js.sleep spawn_time >>= check_creets
      in
      
      Lwt.async start_game;

      Js._true
    )
  end
]
