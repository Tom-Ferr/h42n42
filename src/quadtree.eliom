[%%client
type rect = { x: float; y: float; w: float; h: float }

let rects_overlap a b =
  a.x < b.x +. b.w && a.x +. a.w > b.x &&
  a.y < b.y +. b.h && a.y +. a.h > b.y

class ['a] quadtree ~(boundary: rect) ~(capacity: int) = object(self)
  val mutable points : (rect * 'a) list = []
  val mutable divided = false
  val mutable nw = None
  val mutable ne = None
  val mutable sw = None
  val mutable se = None

  method private subdivide () =
    let x, y, w, h = boundary.x, boundary.y, boundary.w, boundary.h in
    let hw, hh = w /. 2., h /. 2. in
    nw <- Some (new quadtree ~boundary:{x; y; w=hw; h=hh} ~capacity);
    ne <- Some (new quadtree ~boundary:{x=x+.hw; y; w=hw; h=hh} ~capacity);
    sw <- Some (new quadtree ~boundary:{x; y=y+.hh; w=hw; h=hh} ~capacity);
    se <- Some (new quadtree ~boundary:{x=x+.hw; y=y+.hh; w=hw; h=hh} ~capacity);
    divided <- true

  method insert (r, data) =
    if not (rects_overlap boundary r) then
      false
    else if List.length points < capacity then (
      points <- (r, data) :: points;
      true
    ) else (
      if not divided then self#subdivide ();
      match nw, ne, sw, se with
      | Some nw, Some ne, Some sw, Some se ->
          nw#insert (r, data) || ne#insert (r, data) ||
          sw#insert (r, data) || se#insert (r, data)
      | _ -> false
    )

  method query range (found: (rect * 'a) list ref) =
    if not (rects_overlap boundary range) then ()
    else (
      List.iter (fun (r, data) ->
        if rects_overlap r range then
          found := (r, data) :: !found
      ) points;
      if divided then
        match nw, ne, sw, se with
        | Some nw, Some ne, Some sw, Some se ->
            nw#query range found;
            ne#query range found;
            sw#query range found;
            se#query range found
        | _ -> ()
    )
end
]