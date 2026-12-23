let faces = 6

let face (p : Sphere.t) =
  let x = Float.abs p.x and y = Float.abs p.y and z = Float.abs p.z in
  if x >= y && x >= z then if p.x > 0. then 0 else 1 else if y >= z then if p.y > 0. then 2 else 3 else if p.z > 0. then 4 else 5

let toward face (p : Sphere.t) : Sphere.t =
  match face with
  | 0 -> { x = p.y; y = p.z; z = p.x }
  | 1 -> { x = -.p.y; y = p.z; z = -.p.x }
  | 2 -> { x = -.p.x; y = p.z; z = p.y }
  | 3 -> { x = p.x; y = p.z; z = -.p.y }
  | 4 -> { x = p.x; y = p.y; z = p.z }
  | _ -> { x = -.p.x; y = p.y; z = -.p.z }

let from face (p : Sphere.t) : Sphere.t =
  match face with
  | 0 -> { x = p.z; y = p.x; z = p.y }
  | 1 -> { x = -.p.z; y = -.p.x; z = p.y }
  | 2 -> { x = -.p.x; y = p.z; z = p.y }
  | 3 -> { x = p.x; y = -.p.z; z = p.y }
  | 4 -> { x = p.x; y = p.y; z = p.z }
  | _ -> { x = -.p.x; y = p.y; z = -.p.z }
