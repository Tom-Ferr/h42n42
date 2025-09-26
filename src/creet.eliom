[%%client
open Js_of_ocaml
open Js_of_ocaml_lwt
open Lwt.Infix

(* counter to assign unique IDs *)
let square_counter = ref 0

type kind =
  | Healthy
  | Infected
  | Berserk
  | Mean

class creet ~size ~speed ~color =
  object (self)
    val id : int =
      let n = !square_counter in
      incr square_counter;
      n

    val elt : Dom_html.divElement Js.t = Dom_html.createDiv Dom_html.document
    val mutable speed = speed
    val mutable x = float_of_int (Random.int (Dom_html.window##.innerWidth - size))
    val mutable y = float_of_int (Random.int (Dom_html.window##.innerHeight - size))
    val mutable target_x = float_of_int (Random.int (Dom_html.window##.innerWidth - size))
    val mutable target_y = float_of_int (Random.int (Dom_html.window##.innerHeight - size))
    val mutable size = size
    val mutable dragging = false
    val mutable drag_offset_x = 0.0
    val mutable drag_offset_y = 0.0
    val mutable status : kind = Healthy

    initializer
      (* style the element *)
      elt##.style##.width := Js.string (string_of_int size ^ "px");
      elt##.style##.height := Js.string (string_of_int size ^ "px");
      elt##.style##.backgroundColor := Js.string color;
      elt##.style##.position := Js.string "absolute";

      (* unique ID and class *)
      elt##.id := Js.string ("creet-" ^ string_of_int id);
      elt##.className := Js.string "moving-creet";

      Dom_html.document##.body##appendChild (elt :> Dom.node Js.t) |> ignore;
      self#update_position ();

      (* setup drag handlers *)
      self#setup_drag ();

      (* start animation *)
      Lwt.async self#animate

    method private update_position () =
      elt##.style##.left := Js.string (string_of_int (int_of_float x) ^ "px");
      elt##.style##.top := Js.string (string_of_int (int_of_float y) ^ "px")

    method private clamp_to_window () =
      let max_x = float_of_int (Dom_html.window##.innerWidth - size) in
      let max_y = float_of_int (Dom_html.window##.innerHeight - size) in
      x <- max 0. (min x max_x);
      y <- max 0. (min y max_y)

    method private animate () : unit Lwt.t =
      let rec loop () =
        if not dragging then (
          let dx = target_x -. x in
          let dy = target_y -. y in
          let dist = sqrt (dx *. dx +. dy *. dy) in
          if dist < 1.0 then (
            target_x <- float_of_int (Random.int (Dom_html.window##.innerWidth - size));
            target_y <- float_of_int (Random.int (Dom_html.window##.innerHeight - size));
          );
          if dist > 0.0 then (
            let step = speed /. 60.0 in
            let step_ratio = min 1.0 (step /. dist) in
            x <- x +. dx *. step_ratio;
            y <- y +. dy *. step_ratio;
            self#update_position ();
          )
        );
        Lwt_js.sleep (1.0 /. 60.0) >>= loop
      in
      loop ()

    method private setup_drag () =
      let open Lwt_js_events in
      (* mousedown triggers drag *)
      let mousedown_handler ev _ =
        dragging <- true;
        drag_offset_x <- float_of_int ev##.clientX -. x;
        drag_offset_y <- float_of_int ev##.clientY -. y;

        (* mousemove while dragging *)
        let move_handler ev _ =
          if dragging then (
            x <- float_of_int ev##.clientX -. drag_offset_x;
            y <- float_of_int ev##.clientY -. drag_offset_y;
            self#clamp_to_window ();
            self#update_position ();
          );
          Lwt.return_unit
        in

        (* mouseup ends drag *)
        let up_handler _ _ =
          if dragging then (
            dragging <- false;
            target_x <- float_of_int (Random.int (Dom_html.window##.innerWidth - size));
            target_y <- float_of_int (Random.int (Dom_html.window##.innerHeight - size));
          );
          Lwt.return_unit
        in

        (* attach move and up handlers *)
        mousemoves Dom_html.document move_handler |> ignore;
        mouseups Dom_html.document up_handler |> ignore;

        Lwt.return_unit
      in
      mousedowns elt mousedown_handler |> ignore

    (* setters *)
    method set_speed s = speed <- s
    method set_size s = size <- s
    method set_status (s : kind) = status <- s
    method set_target tx ty =
      target_x <- tx;
      target_y <- ty

    (* getters *)
    method id = id
    method elt = elt
    method get_x = x
    method get_y = y
    method get_size = size
    method is_dragged = dragging
    method get_speed = speed
    method get_status = status
  end
]
