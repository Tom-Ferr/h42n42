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
  


  let my_button = 
              button
                ~a:[a_onclick [%client (fun _ ->
                  Js_of_ocaml.Dom_html.window##alert (Js_of_ocaml.Js.string "Button clicked!");
                  ()
                )]]
                [txt "Click me"]
  

  let page_body = 
            body [
              h1 [txt "Welcome to Eliom!"];
              my_button;
            ]
  

  let html = 
          html
            page_head
            page_body
        
]

[%%client
open Js_of_ocaml
open Lwt.Infix
open Js_of_ocaml_lwt

let () =
  Dom_html.window##.onload :=
    Dom_html.handler (fun _ ->

      let square_size = 50 in
      let square_count = ref 0 in  (* unique ID counter *)

      let create_square ~speed ~color () =
        let square = Dom_html.createDiv Dom_html.document in
        let id = "square_" ^ string_of_int !square_count in
        incr square_count;
        square##.id := Js.string id;

        square##.style##.width := Js.string (string_of_int square_size ^ "px");
        square##.style##.height := Js.string (string_of_int square_size ^ "px");
        square##.style##.backgroundColor := Js.string color;
        square##.style##.position := Js.string "absolute";
        Dom_html.document##.body##appendChild (square :> Dom.node Js.t) |> ignore;

        (* Position refs *)
        let x = ref (float_of_int (Random.int (Dom_html.window##.innerWidth - square_size))) in
        let y = ref (float_of_int (Random.int (Dom_html.window##.innerHeight - square_size))) in
        square##.style##.left := Js.string (string_of_int (int_of_float !x) ^ "px");
        square##.style##.top := Js.string (string_of_int (int_of_float !y) ^ "px");

        (* Drag state *)
        let dragging = ref false in
        let drag_offset_x = ref 0.0 in
        let drag_offset_y = ref 0.0 in

        (* Target for autonomous movement *)
        let target_x = ref !x in
        let target_y = ref !y in

        (* Mouse down on this square *)
        square##.onmousedown := (Dom_html.handler (fun e ->
            dragging := true;
            drag_offset_x := float_of_int e##.clientX -. !x;
            drag_offset_y := float_of_int e##.clientY -. !y;
            Js._true
          ));

        (* Mouse move for this square - attached to document *)
        ignore (Dom_html.addEventListener Dom_html.document Dom_html.Event.mousemove
                  (Dom_html.handler (fun e ->
                       if !dragging then (
                         x := float_of_int e##.clientX -. !drag_offset_x;
                         y := float_of_int e##.clientY -. !drag_offset_y;
                         (* clamp *)
                         x := max 0. (min !x (float_of_int (Dom_html.window##.innerWidth - square_size)));
                         y := max 0. (min !y (float_of_int (Dom_html.window##.innerHeight - square_size)));
                         square##.style##.left := Js.string (string_of_int (int_of_float !x) ^ "px");
                         square##.style##.top := Js.string (string_of_int (int_of_float !y) ^ "px")
                       );
                       Js._true
                     )) Js._false);

        (* Mouse up for this square - attached to document *)
        ignore (Dom_html.addEventListener Dom_html.document Dom_html.Event.mouseup
                  (Dom_html.handler (fun _ ->
                       if !dragging then (
                         dragging := false;
                         (* new target only for this square *)
                         target_x := float_of_int (Random.int (Dom_html.window##.innerWidth - square_size));
                         target_y := float_of_int (Random.int (Dom_html.window##.innerHeight - square_size))
                       );
                       Js._true
                     )) Js._false);

        (* Autonomous movement *)
        let rec loop () : unit Lwt.t =
          if not !dragging then (
            let dx = !target_x -. !x in
            let dy = !target_y -. !y in
            let distance = sqrt (dx *. dx +. dy *. dy) in

            if distance < 1.0 then (
              target_x := float_of_int (Random.int (Dom_html.window##.innerWidth - square_size));
              target_y := float_of_int (Random.int (Dom_html.window##.innerHeight - square_size))
            );

            let dx = !target_x -. !x in
            let dy = !target_y -. !y in
            let distance = sqrt (dx *. dx +. dy *. dy) in
            if distance > 0.0 then (
              let step = speed /. 60.0 in
              let step_ratio = min 1.0 (step /. distance) in
              x := !x +. dx *. step_ratio;
              y := !y +. dy *. step_ratio;
              square##.style##.left := Js.string (string_of_int (int_of_float !x) ^ "px");
              square##.style##.top := Js.string (string_of_int (int_of_float !y) ^ "px");
            );
          );
          Lwt_js.sleep (1.0 /. 60.0) >>= loop
        in
        Lwt.async loop
      in

      (* Spawn squares over time *)
      let rec spawn () =
        let colors = [|"red"; "blue"; "green"; "orange"; "purple"|] in
        let speed = 80.0 +. float_of_int (Random.int 120) in
        let color = colors.(Random.int (Array.length colors)) in
        create_square ~speed ~color ();
        let wait_time = 0.5 +. Random.float 1.5 in
        Lwt_js.sleep wait_time >>= spawn
      in

      Lwt.async spawn;

      Js._true
    )
;;
]




