module Point = struct
  type t = { x : int; y : int }

  let make x y = { x = x; y = y }

  let origin = make 0 0

  let distance p1 p2 =
    let dx = p1.x - p2.x in
    let dy = p1.y - p2.y in
    dx * dx + dy * dy
end

module type COMPARABLE = sig
  type t
  val compare : t -> t -> int
end

open Point

let p = make 1 2
