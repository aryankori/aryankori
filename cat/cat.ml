(* The halftone cat on the profile README: a cat in white dots on blue, and the small pictures that go with it.
   Run from the repo root:  ocaml cat/cat.ml "<w1> <w2> ... <wn>" <last 7 days> "<MM-DD HH>" <folder>
     the first numbers are contributions per week over the last year, oldest first, this week last
     the date and hour are India time; they and the counts pick what the cat is doing (see "what the cat is doing")
   It writes halftone-cat.svg, pet-the-cat.svg and the three buttons into the folder.
   The cat is a small 3D shape made of formulas; each dot is one ray, and its size is the brightness there.
   It moves with CSS inside the SVG; with reduced motion it is the plain drawing.
   Plain OCaml 5, no packages. The font is embedded, so each SVG is one file.
   .github/workflows/lake.yml redraws it every few hours, together with the lake card; it compiles
   this file first, which is much faster than running it as a script. *)

let pf = Printf.sprintf

let read path =
  let ic = open_in_bin path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic; s

let base64 s =
  let t = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" in
  let n = String.length s in
  let b = Buffer.create ((n + 2) / 3 * 4) in
  let at i = if i < n then Char.code s.[i] else 0 in
  let rec go i =
    if i < n then begin
      let v = (at i lsl 16) lor (at (i + 1) lsl 8) lor at (i + 2) in
      let c k = Buffer.add_char b t.[(v lsr k) land 63] in
      c 18; c 12;
      if i + 1 < n then c 6 else Buffer.add_char b '=';
      if i + 2 < n then c 0 else Buffer.add_char b '=';
      go (i + 3)
    end in
  go 0; Buffer.contents b

let here = Filename.dirname Sys.argv.(0)
let font = "data:font/woff2;base64," ^ base64 (read (pf "%s/fonts/dotgothic16.woff2" here))
let blue = "#1f3df0"

(* ---- shapes: each function gives the distance from a point to a surface ---- *)
let sat x = Float.max 0. (Float.min 1. x)
let mix a b t = a +. ((b -. a) *. t)
let ( +| ) (a, b, c) (d, e, f) = (a +. d, b +. e, c +. f)
let ( -| ) (a, b, c) (d, e, f) = (a -. d, b -. e, c -. f)
let ( *| ) k (a, b, c) = (k *. a, k *. b, k *. c)
let dot (a, b, c) (d, e, f) = (a *. d) +. (b *. e) +. (c *. f)
let len v = sqrt (dot v v)
let unit v = (1. /. (len v +. 1e-12)) *| v

(* turn the pair u, v by an angle *)
let spin a (u, v) = ((u *. cos a) -. (v *. sin a), (u *. sin a) +. (v *. cos a))

(* the same turn, for an angle used many times: its cosine and sine are worked out once *)
let spinner a =
  let c = cos a and s = sin a in
  fun (u, v) -> ((u *. c) -. (v *. s), (u *. s) +. (v *. c))

let egg centre (a, b, d) p =
  let x, y, z = p -| centre in
  let k0 = len (x /. a, y /. b, z /. d) and k1 = len (x /. (a *. a), y /. (b *. b), z /. (d *. d)) in
  if k1 < 1e-9 then -.Float.min a (Float.min b d) else k0 *. (k0 -. 1.) /. k1

(* a rod from a to b whose radius goes from ra to rb *)
let limb a b ra rb p =
  let pa = p -| a and ba = b -| a in
  let t = sat (dot pa ba /. dot ba ba) in
  len (pa -| (t *| ba)) -. mix ra rb t

(* a flat box around the origin, given by half its size *)
let box (a, b, c) (x, y, z) =
  let x = Float.abs x -. a and y = Float.abs y -. b and z = Float.abs z -. c in
  len (Float.max 0. x, Float.max 0. y, Float.max 0. z) +. Float.min 0. (Float.max x (Float.max y z)) -. 0.012

(* join two shapes with a soft seam of width k *)
let blend k a b =
  let m = Float.max 0. (k -. Float.abs (a -. b)) /. k in
  Float.min a b -. (m *. m *. k *. 0.25)

(* rods through a list of points, each with its radius *)
let rope points =
  let rec pieces = function
    | (a, ra) :: ((b, rb) :: _ as rest) -> limb a b ra rb :: pieces rest
    | _ -> [] in
  let pieces = pieces points in
  fun p -> List.fold_left (fun d piece -> blend 0.05 d (piece p)) 9. pieces

(* ---- the cat ---- *)

type body = Sitting | Typing | Curled
type hat = Bare | Santa | Party
type pose = {
  body : body;
  hat : hat;
  yaw : float; (* the head turned to the right of the card *)
  nod : float; (* the chin down; below zero the cat looks up *)
  lids : float; (* 0 open, 1 shut *)
  happy : bool; (* shut eyes curve up *)
  wide : float; (* the size of the eyes *)
  gape : float; (* the mouth: 0 shut, 1 a full yawn *)
  flat : float; (* the ears: 0 up, 1 laid out to the sides *)
  paws : float * float; (* how far the two front paws are lifted *)
}

let sitting =
  { body = Sitting; hat = Bare; yaw = 0.; nod = 0.; lids = 0.; happy = false; wide = 1.; gape = 0.; flat = 0.; paws = (0., 0.) }

(* where the head sits, and how far it leans to one side *)
let perch pose = match pose.body with
  | Sitting | Typing -> ((0., 1.66, 0.24), 0.16)
  | Curled -> ((-0.40, 0.40, 0.52), 0.34)

(* the head nods around the top of the neck, not around its middle *)
let neck = (0., -0.25, -0.05)

(* a point in the head's own axes *)
let in_head pose =
  let centre, lean = perch pose in
  let yaw = spinner pose.yaw and lean = spinner (-.lean) and nod = spinner (-.pose.nod) in
  fun p ->
    let x, y, z = p -| centre in
    let x, z = yaw (x, z) in
    let x, y = lean (x, y) in
    let x, y, z = (x, y, z) -| neck in
    let y, z = nod (y, z) in
    (x, y, z) +| neck

(* and back *)
let from_head pose q =
  let centre, lean = perch pose in
  let x, y, z = q -| neck in
  let y, z = spin pose.nod (y, z) in
  let x, y, z = (x, y, z) +| neck in
  let x, y = spin lean (x, y) in
  let x, z = spin (-.pose.yaw) (x, z) in
  (x, y, z) +| centre

(* the head without its ears, and the ears, both in the head's own axes with x mirrored *)
let skull gape q =
  let s = blend 0.10 (egg (0., 0.02, 0.) (0.44, 0.37, 0.37) q) (egg (0.13, -0.13, 0.27) (0.17, 0.12, 0.14) q) in
  if gape > 0. then blend 0.08 s (egg (0., -0.20 -. (0.13 *. gape), 0.20) (0.15, 0.10, 0.15) q) else s
let ear flat q =
  let tip = (mix 0.335 0.50 flat, mix 0.50 0.36 flat, mix 0. (-0.08) flat) in
  blend 0.05 (limb (0.26, 0.20, -0.02) tip 0.15 0.03 q) (limb (0.15, 0.29, -0.02) tip 0.08 0.03 q)

(* each hat is its cloth and its trim; they sit between the ears *)
let cloth = function
  | Bare -> fun _ -> 9.
  | Santa -> rope [ ((0., 0.40, 0.03), 0.25); ((-0.05, 0.60, 0.02), 0.19); ((-0.20, 0.76, 0.03), 0.13); ((-0.38, 0.75, 0.07), 0.09); ((-0.50, 0.62, 0.10), 0.06) ]
  | Party -> limb (0., 0.36, 0.06) (0.02, 0.92, 0.) 0.225 0.02
let trim = function
  | Bare -> fun _ -> 9.
  | Santa -> fun q -> Float.min (egg (0., 0.345, 0.05) (0.33, 0.085, 0.31) q) (egg (-0.54, 0.50, 0.12) (0.11, 0.11, 0.11) q)
  | Party -> egg (0.02, 0.95, 0.) (0.085, 0.085, 0.085)

let tail = function
  | Sitting -> rope [ ((-0.35, 0.14, -0.35), 0.11); ((-0.78, 0.10, -0.12), 0.105); ((-0.90, 0.10, 0.30), 0.10); ((-0.66, 0.10, 0.70), 0.095); ((-0.28, 0.10, 0.84), 0.07) ]
  | Typing -> rope [ ((0.30, 0.16, -0.40), 0.11); ((0.62, 0.13, -0.42), 0.105); ((0.84, 0.22, -0.42), 0.10); ((0.96, 0.42, -0.42), 0.10); ((0.97, 0.64, -0.42), 0.095);
                     ((0.91, 0.84, -0.42), 0.09); ((0.87, 1.02, -0.42), 0.085); ((0.93, 1.18, -0.42), 0.08); ((1.05, 1.26, -0.42), 0.07) ]
  | Curled -> rope [ ((0.85, 0.16, 0.10), 0.13); ((0.72, 0.12, 0.56), 0.125); ((0.36, 0.11, 0.84), 0.115); ((-0.04, 0.10, 0.96), 0.08) ]

(* the keyboard in its own axes: tipped so that its keys face the card *)
let tilt = spinner (-0.62)
let in_keyboard p =
  let x, y, z = p -| (0.03, 0.12, 0.92) in
  let y, z = tilt (y, z) in
  (x, y, z)
let keyboard p = box (0.46, 0.012, 0.18) (in_keyboard p)

type shape = { surface : float * float * float -> float; torso : float * float * float -> float; head : float * float * float -> float * float * float; ear : float * float * float -> float; skull : float * float * float -> float }

let shape pose =
  let head = in_head pose and ear = ear pose.flat and skull = skull pose.gape and tail = tail pose.body in
  let cloth = cloth pose.hat and trim = trim pose.hat in
  let left, right = pose.paws in
  let torso = match pose.body with
    | Sitting | Typing -> fun ((x, y, z) as p) ->
      let m = (Float.abs x, y, z) in
      let body = blend 0.35 (egg (0., 0.62, -0.10) (0.50, 0.66, 0.52) p) (egg (0., 1.08, 0.12) (0.32, 0.46, 0.32) p) in
      let body = blend 0.18 body (egg (0.36, 0.32, 0.12) (0.27, 0.33, 0.44) m) in
      let up = if x > 0. then right else left in
      let legs =
        if pose.body = Typing then Float.min (limb (0.17, 0.80, 0.28) (0.17, 0.27 +. up, 0.72) 0.14 0.085 m) (egg (0.17, 0.25 +. up, 0.80) (0.115, 0.085, 0.15) m)
        else Float.min (limb (0.15, 0.86, 0.26) (0.15, 0.10, 0.46) 0.14 0.095 m) (egg (0.15, 0.07, 0.54) (0.12, 0.085, 0.17) m) in
      blend 0.10 body legs
    | Curled -> fun p ->
      let body = blend 0.30 (egg (0.14, 0.42, -0.10) (0.74, 0.48, 0.56) p) (egg (0.56, 0.34, 0.16) (0.40, 0.36, 0.42) p) in
      blend 0.10 body (egg (-0.32, 0.08, 0.84) (0.22, 0.085, 0.13) p) in
  let surface p =
    let hx, hy, hz = head p in
    let q = (Float.abs hx, hy, hz) in
    let hollow = limb (0.27, 0.28, 0.13) (mix 0.325 0.47 pose.flat, mix 0.45 0.34 pose.flat, 0.07) 0.08 0.015 q in
    let head = Float.max (blend 0.06 (skull q) (ear q)) (-.hollow) in
    let cat = Float.min (tail p) (blend 0.12 (torso p) head) in
    let cat = if pose.hat = Bare then cat else Float.min cat (Float.min (cloth (hx, hy, hz)) (trim (hx, hy, hz))) in
    if pose.body = Typing then Float.min cat (keyboard p) else cat in
  { surface; torso; head; ear; skull }

let normal surface p =
  let e = 0.002 in
  let d v = surface (p +| v) -. surface (p -| v) in
  unit (d (e, 0., 0.), d (0., e, 0.), d (0., 0., e))

(* walk along a ray until it touches the shape *)
let hit surface origin dir =
  let rec go t steps =
    if steps = 0 || t > 9. then None
    else
      let s = surface (origin +| (t *| dir)) in
      if s < 0.0015 then Some t else go (t +. (0.9 *. s)) (steps - 1) in
  go 3.5 110

(* ---- the camera ---- *)
let around = 0.42
let turn (x, y, z) =
  let z, x = spin around (z, x) in
  (x, y, z)
let eye = turn (0., 1.42, 6.2)
let light = turn (unit (-0.55, 0.75, 0.62))

(* a view is its scale, the column of the cat's middle and the row of the floor *)
type view = { scale : float; column : float; floor : float }
let slope = (164. /. 735.) +. 0.03
let ray view x y = turn (unit ((x -. view.column) /. view.scale, ((view.floor -. y) /. view.scale) -. slope, -1.))

(* where a point in space lands on the card *)
let project view (x, y, z) =
  let z, x = spin (-.around) (z, x) in
  let far = 6.2 -. z in
  (view.column +. (view.scale *. x /. far), view.floor -. (view.scale *. (((y -. 1.42) /. far) +. slope)))

(* ---- the dots ---- *)

(* the dots that move apart from the rest: one ear, the glints in the eyes, the tail of the typing cat,
   and the lids in rows from the top down *)
type part = Still | Ear | Glint | Tail | Lid of int
let lid_rows = 7

let shade surface p dir =
  let n = normal surface p in
  let lit = Float.max 0. (dot n light) in
  let rim = (1. -. Float.abs (dot n dir)) ** 3. in
  let crease = sat (0.35 +. (surface (p +| (0.16 *| n)) /. 0.16 *. 0.65)) in
  ((0.14 +. (0.86 *. lit)) *. crease) +. (0.25 *. rim)

(* the dots of the card at x, y, each with its part and its brightness: 0 is bare blue, 1 is a full dot.
   A cat that will blink keeps its lids and glints as parts; any other pose is drawn as it looks. *)
let cat_dots view ~blinks pose =
  let s = shape pose in
  let cloth = cloth pose.hat and trim = trim pose.hat and tail = tail pose.body in
  fun x y ->
    let dir = ray view x y in
    match hit s.surface eye dir with
    | None -> []
    | Some t ->
      let p = eye +| (t *| dir) in
      let v = shade s.surface p dir in
      let hx, hy, hz = s.head p in
      let ax = Float.abs hx and px, py, _ = p in
      let q = (ax, hy, hz) in
      let on d = d < 0.004 in
      if pose.body = Typing && on (keyboard p) then begin
        (* bright keys in three rows, on a bare board *)
        let kx, ky, kz = in_keyboard p in
        let key = Float.rem ((kx +. 0.46) *. 11.96) 1. > 0.36 && Float.rem ((kz +. 0.17) *. 8.8) 1. > 0.30 in
        (* and a line of bare blue around the paws *)
        if s.torso p < 0.035 then []
        else [ (Still, if ky > 0. && Float.abs kx < 0.455 && Float.abs kz < 0.17 then (if key then 1. else 0.) else 0.45) ]
      end
      else if pose.hat <> Bare && on (trim (hx, hy, hz)) then [ (Still, 0.55 +. (0.6 *. v)) ]
      else if pose.hat <> Bare && on (cloth (hx, hy, hz)) then
        [ (Still, match pose.hat with
           | Party -> if Float.rem ((hy *. 7.) +. (hx *. 5.) +. 20.) 1. < 0.5 then 0.6 +. (0.5 *. v) else 0.12
           | _ -> 0.10 +. (0.30 *. v)) ]
      (* a line of bare blue around a hat, or it would melt into the fur *)
      else if pose.hat <> Bare && Float.min (cloth (hx, hy, hz)) (trim (hx, hy, hz)) < 0.045 then []
      else
        let hy' = match pose.body with Curled -> if Float.min (s.skull q) (s.ear q) < 0.03 then hy else -1. | _ -> hy in
        (* soft tabby bands on the body and tail, then on the brow *)
        let band = match pose.body with
          | Curled -> (3.6 *. hypot (px -. 0.75) (1.3 *. (py -. 0.1))) +. (0.25 *. sin (9. *. py))
          | _ -> (py *. 5.5) +. (0.5 *. sin (6. *. ax)) in
        let v = if hy' < -0.42 && Float.rem (band +. 20.) 1. < 0.30 then v *. 0.62 else v in
        let v = if hy' > 0.14 && hz > 0. && ax < 0.17 && Float.rem ((ax *. 15.) +. 0.5) 1. < 0.40 then v *. 0.5 else v in
        let front = hz > 0.1 && hy' > -0.9 in
        let u = (ax -. 0.17) /. (0.088 *. pose.wide) and w = (hy -. 0.03) /. (0.098 *. pose.wide) in
        (* the glint slides in the eye as the head turns, so it always faces the light *)
        let slide = 0.025 *. Float.max (-1.) (1. -. (pose.yaw /. around)) in
        let glint =
          hypot (hx -. (if hx > 0. then 0.17 else -0.17) +. slide) (hy -. 0.072) < 0.036 *. pose.wide
          || (pose.wide > 1. && hypot (hx -. (if hx > 0. then 0.17 else -0.17) -. (1.6 *. slide)) (hy +. 0.025) < 0.021) in
        if front && hypot u w < 1. then begin
          (* an open eye is bare blue with a glint; a shut one is fur with a curved line of bare blue *)
          let line = if pose.happy then w -. 0.30 +. (0.85 *. u *. u) else w +. 0.42 -. (0.35 *. u *. u) in
          let shut = if Float.abs line < (if pose.happy then 0.24 else 0.14) then 0. else v in
          let row = int_of_float ((1. -. w) /. 2. *. float lid_rows) in
          if blinks then (Lid row, shut) :: (if glint then [ (Glint, 1.) ] else [])
          else if pose.lids >= 1. then [ (Still, shut) ]
          else if w > 1. -. (2. *. pose.lids) then [ (Still, v) ]
          else if glint then [ (Glint, 1.) ]
          else []
        end
        else if front && hypot (ax /. 0.045) ((hy +. 0.085) /. 0.028) < 1. then []
        else if front && pose.gape > 0. && hypot (ax /. (0.05 +. (0.05 *. pose.gape))) ((hy +. 0.13 +. (0.10 *. pose.gape)) /. (0.02 +. (0.09 *. pose.gape))) < 1. then
          (* the open mouth is bare blue, with the tongue at the bottom *)
          if hypot (ax /. 0.055) ((hy +. 0.15 +. (0.17 *. pose.gape)) /. 0.04) < 1. then [ (Still, 0.55) ] else []
        else if hx > 0. && hy' > 0.2 && s.ear q < s.skull q then [ (Ear, v) ]
        else if pose.body = Typing && px > 0.3 && on (tail p) then [ (Tail, v) ]
        else [ (Still, v) ]

(* a honeycomb of places for dots; each dot has one of 12 sizes *)
let pitch = 3.5
let row_h = pitch *. sqrt 3. /. 2.
let place (r, c) = ((float c +. (if r land 1 = 0 then 0. else 0.5)) *. pitch, float r *. row_h)
let size v = int_of_float (sat v *. 12.99)

(* [f 0], [f 1] ... [f (n - 1)], shared out among the cores; the list keeps that order.
   Each call must stand alone: it may read shared values but not change them. *)
let spread n f =
  let out = Array.make n [] and next = Atomic.make 0 in
  let rec work () =
    let i = Atomic.fetch_and_add next 1 in
    if i < n then (out.(i) <- f i; work ()) in
  (* four at most: the drawing allocates a lot, and on more cores they mostly wait for each other to collect *)
  let others = List.init (min 4 (Domain.recommended_domain_count ()) - 1) (fun _ -> Domain.spawn work) in
  work ();
  List.iter Domain.join others;
  Array.to_list out

(* every place between two columns and two rows, with the dots a picture has there *)
let scan (left, right) (top, bottom) picture =
  let first = int_of_float (top /. row_h) - 1 and last = int_of_float (bottom /. row_h) + 1 in
  let row i =
    let r = first + i and found = ref [] in
    for c = 0 to int_of_float (right /. pitch) + 1 do
      let x, y = place (r, c) in
      if x > left && x < right && y >= top && y <= bottom then
        match List.filter_map (fun (part, v) -> if size v > 0 then Some (part, size v) else None) (picture x y) with
        | [] -> ()
        | dots -> found := ((r, c), dots) :: !found
    done;
    List.rev !found in
  List.concat (spread (last - first + 1) row)

(* one path per size keeps the file small; steps along a row are written as moves from the dot before *)
let ink dots =
  let sizes = Array.init 13 (fun _ -> (Buffer.create 400, ref (min_int, 0))) in
  List.iter (fun ((r, c), k) ->
      let b, last = sizes.(k) in
      let x, y = place (r, c) in
      if fst !last = r then Buffer.add_string b (pf "m%g 0h0" (float (c - snd !last) *. pitch))
      else Buffer.add_string b (pf "M%.1f %.1fh0" x y);
      last := (r, c)) dots;
  String.concat "" (List.init 12 (fun i ->
      match Buffer.contents (fst sizes.(i + 1)) with
      | "" -> ""
      | d -> pf {|<path stroke-width="%.2f" d="%s"/>|} (pitch *. 1.12 *. sqrt (float (i + 1) /. 12.)) d))

(* ---- the motion ---- *)

(* Only transform and opacity change, and only on whole groups. Every part starts and ends at rest, so no loop has a seam. *)
let at loop seconds = pf "%.2f%%" (seconds /. loop *. 100.)

(* A reel is a set of extra drawings of one region and the seconds at which each is shown.
   Drawing 0 is the cat at rest. Only the dots that differ from it are kept. *)
type reel = { loop : float; rows : float * float; drawings : pose list; shown : (float * int) list }

let reels ~name ~group columns view rest_dots reel_list =
  (* returns the dots at rest that never change, and for each reel its markup and its css *)
  let keep = Hashtbl.create 4000 in
  List.iter (fun (key, dots) -> Hashtbl.replace keep key dots) rest_dots;
  let made = List.mapi (fun i reel ->
      let pictures = List.map (fun pose -> scan columns reel.rows (cat_dots view ~blinks:false pose)) reel.drawings in
      let flat = List.map (fun picture ->
          let t = Hashtbl.create 2000 in
          List.iter (fun (key, dots) -> Hashtbl.replace t key (List.fold_left (fun _ (_, k) -> k) 0 dots)) picture; t) pictures in
      let same key = match Hashtbl.find_opt keep key with
        | Some [ (Still, k) ] -> List.for_all (fun t -> Hashtbl.find_opt t key = Some k) flat
        | _ -> false in
      let inside (r, c) = let _, y = place (r, c) in y >= fst reel.rows && y <= snd reel.rows in
      let resting = List.filter (fun (key, _) -> inside key && not (same key)) rest_dots in
      List.iter (fun (key, _) -> Hashtbl.remove keep key) resting;
      let id j = pf "%s%d%d" name i j in
      (* a drawing is on from each of its moments to the next moment in the list *)
      let rule j =
        let rec steps on = function
          | [] -> []
          | (t, d) :: rest ->
            let now = d = j in
            if now <> on then pf "%s{opacity:%d}" (at reel.loop t) (if now then 1 else 0) :: steps now rest else steps on rest in
        let rest = j = 0 in
        pf "@keyframes %s{0%%{opacity:%d}%s}" (id j) (if rest then 1 else 0) (String.concat "" (steps rest reel.shown)) in
      let css = pf ".%s%d{animation:%gs step-end infinite}" name i reel.loop ^ String.concat "" (List.init (List.length reel.drawings + 1) rule) in
      let markup =
        pf {|<g class="%s%d" style="animation-name:%s">%s</g>|} name i (id 0) (group resting)
        ^ String.concat "" (List.mapi (fun j picture ->
            pf {|<g class="%s%d" opacity="0" style="animation-name:%s">%s</g>|} name i (id (j + 1))
              (ink (List.filter_map (fun (key, dots) -> if same key then None else Some (key, List.fold_left (fun _ (_, k) -> k) 0 dots)) picture))) pictures) in
      (markup, css)) reel_list in
  let always = List.filter (fun (key, _) -> Hashtbl.mem keep key) rest_dots in
  (always, made)

(* the resting dots of a region, with a group for each part that moves by itself *)
let group_parts dots =
  let only part = List.filter_map (fun (key, all) -> Option.map (fun k -> (key, k)) (List.assoc_opt part all)) dots in
  let wrap cls = function "" -> "" | s -> pf {|<g class="%s">%s</g>|} cls s in
  String.concat "" [
    ink (only Still); wrap "t" (ink (only Tail)); wrap "e" (ink (only Ear)); wrap "g" (ink (only Glint));
    String.concat "" (List.init lid_rows (fun row ->
        match ink (only (Lid row)) with "" -> "" | s -> pf {|<g class="l" style="animation-name:l%d">%s</g>|} row s)) ]

let breath seconds x floor =
  pf ".b{transform-origin:%.0fpx %.0fpx;animation:b %gs ease-in-out infinite}@keyframes b{0%%,100%%{transform:none}42%%{transform:scale(1.008,1.012)}}" x floor seconds

(* one slow blink every 12 seconds: the lid comes down row by row, then lifts from the bottom row up, a little slower *)
let blink pace =
  let name_rule name row rest away =
    let shut = 2.2 +. (0.10 *. pace *. float row) and lift = 2.2 +. (1.4 *. pace) +. (0.13 *. pace *. float (lid_rows - 1 - row)) in
    pf "@keyframes %s{0%%,%s,%s,100%%{opacity:%d}%s,%s{opacity:%d}}"
      name (at 12. shut) (at 12. (lift +. (0.4 *. pace))) rest (at 12. (shut +. (0.3 *. pace))) (at 12. lift) away in
  ".g,.l{animation:g 12s ease-in-out infinite}.l{opacity:0}" ^ name_rule "g" 2 1 0
  ^ String.concat "" (List.init lid_rows (fun row -> name_rule (pf "l%d" row) row 0 1))

(* the ear leans along its own base line, so its root stays on the head *)
let twitch view pose moments =
  let x, y = project view (from_head pose (0.255, 0.275, 0.)) in
  let x1, y1 = project view (from_head pose (0.15, 0.33, 0.)) and x2, y2 = project view (from_head pose (0.38, 0.20, 0.)) in
  let base = atan2 (y2 -. y1) (x2 -. x1) *. 57.2958 in
  let lean a = pf "{transform:rotate(%.0fdeg) skewX(%ddeg) rotate(%.0fdeg)}" base a (-.base) in
  let once t = String.concat "" [ at 12. t; lean 0; at 12. (t +. 0.13); lean (-19); at 12. (t +. 0.27); lean (-3); at 12. (t +. 0.4); lean (-12); at 12. (t +. 0.75); lean 0 ] in
  pf ".e{transform-origin:%.0fpx %.0fpx;animation:e 12s ease-in-out infinite}@keyframes e{0%%,100%%%s%s}" x y (lean 0) (String.concat "" (List.map once moments))

(* ---- the small things around the cat ---- *)

(* loose dots at given places, drawn like the cat *)
let speckle dots = String.concat "" (List.map (fun (x, y, r) -> pf {|<circle cx="%.1f" cy="%.1f" r="%.1f"/>|} x y r) dots)

let grid x0 x1 y0 y1 step f =
  let rows = int_of_float ((y1 -. y0) /. (step *. 0.866)) and cols = int_of_float ((x1 -. x0) /. step) in
  List.concat (List.init (rows + 1) (fun r ->
      List.filter_map (fun c ->
          let x = x0 +. ((float c +. if r land 1 = 0 then 0. else 0.5) *. step) and y = y0 +. (float r *. step *. 0.866) in
          let v = f x y in
          if v > 0.05 then Some (x, y, step *. 0.56 *. sqrt (sat v)) else None) (List.init (cols + 1) Fun.id)))

(* the butterfly: two wings that fold toward the body; a blue edge keeps it clear of the cat behind it *)
let butterfly =
  let lobe (cx, cy) (a, b) tilt x y =
    let x, y = spin tilt (x -. cx, y -. cy) in
    1. -. hypot (x /. a) (y /. b) in
  let wing = grid 2. 27. (-22.) 20. 2.8 (fun x y ->
      let d = Float.max (lobe (13., -9.) (13.5, 9.) 0.55 x y) (lobe (10., 8.) (9.5, 8.) (-0.5) x y) in
      let spot = hypot (x -. 17.) (y +. 11.5) < 2.6 || hypot (x -. 11.5) (y -. 9.) < 2.1 in
      if d < 0. || spot then 0. else if d < 0.28 then 1. else 0.42) in
  let halo = speckle (List.map (fun (x, y, _) -> (x, y, 3.4)) wing) and wing = speckle wing in
  let side flip =
    pf {|<g%s><g class="v"><g fill="%s">%s</g>%s</g></g>|} (if flip then {| transform="scale(-1 1)"|} else "") blue halo wing in
  let body = speckle [ (0., -7., 1.9); (0., -3.5, 1.9); (0., 0., 1.9); (0., 3.5, 1.7); (0., 7., 1.4); (0., 10., 1.); (-2.5, -11., 0.9); (2.5, -11., 0.9); (-4.5, -14., 1.1); (4.5, -14., 1.1) ] in
  side true ^ side false ^ body

let flap = ".v{animation:v .19s ease-in-out infinite alternate}@keyframes v{0%{transform:none}100%{transform:scaleX(.3)}}"

(* its way across the card: seconds, x, y and its slant *)
let flight loop stops =
  let first, _, _, _ = List.hd stops and last, _, _, _ = List.nth stops (List.length stops - 1) in
  let go (t, x, y, a) = pf "%s{transform:translate(%gpx,%gpx) rotate(%gdeg)}" (at loop t) x y a in
  pf ".w{opacity:0;animation:w %gs ease-in-out infinite,o %gs step-end infinite}@keyframes w{%s}@keyframes o{0%%{opacity:0}%s{opacity:1}%s{opacity:0}}"
    loop loop (String.concat "" (List.map go stops)) (at loop first) (at loop last)

let zs (x, y) =
  let z i (dx, dy, px) = pf {|<text class="z" style="font-size:%dpx;animation-delay:%gs" x="%.0f" y="%.0f">z</text>|} px (float i *. 1.6) (x +. dx) (y +. dy) in
  String.concat "" (List.mapi z [ (0., 0., 22); (17., -24., 28); (38., -52., 36) ])
let zs_css =
  "text.z{animation:z 4.8s ease-in-out infinite backwards}@keyframes z{0%{opacity:0;transform:translate(-6px,10px)}25%,60%{opacity:1}100%{opacity:0;transform:translate(6px,-12px)}}"

let moon =
  speckle (grid 700. 780. 26. 106. 3.5 (fun x y ->
      if hypot (x -. 738.) (y -. 66.) < 32. && hypot (x -. 752.) (y -. 58.) > 28. then 0.45 +. (0.55 *. sat ((752. -. x) /. 40.)) else 0.))
  ^ speckle [ (790., 40., 1.8); (772., 118., 1.4); (690., 34., 1.4); (806., 92., 1.2); (676., 84., 1.2) ]

(* ---- what the cat is doing ---- *)

type mood = Calm | Busy | Dozing | Asleep

let median counts =
  match List.sort compare (List.filter (fun n -> n > 0) counts) with
  | [] -> 0
  | some -> List.nth some (List.length some / 2)

(* The last 7 days against the usual active week of the year: a quarter of it or less is a quiet week, twice it or more a heavy one.
   Seven days, not the calendar week, or the cat would doze off every Sunday. At night it sleeps whatever the week was like. *)
let mood_of weeks last_7 hour =
  let usual = median weeks in
  if hour >= 22 || hour < 6 then Asleep
  else if last_7 * 4 <= usual then Dozing
  else if last_7 >= 2 * usual then Busy
  else Calm

let hat_of = function "12-25" -> Santa | "01-14" -> Party | _ -> Bare

(* the turns of the head that follow something from the left of the card to the right, looking up a little *)
let follow rest = List.map (fun yaw -> { rest with yaw; nod = rest.nod -. 0.13 }) [ -0.2; 0.; 0.18; 0.36; 0.54; 0.72; 0.90 ]

(* moments for a run of drawings, each on for the same time *)
let run start step drawings = List.mapi (fun i d -> (start +. (step *. float i), d)) drawings

type scene = { pose : pose; view : view; blinks : bool; reel_list : reel list; css : string; extra : string; words : string }

let scene mood hat =
  (* a hat needs room above the head, so the cat is drawn a little smaller under one *)
  let view scale floor = { scale = scale *. (match hat with Bare -> 1. | Santa -> 0.91 | Party -> 0.86); column = 590.; floor } in
  let yawn rest = [ { rest with nod = rest.nod -. 0.05; lids = Float.max rest.lids 0.6; gape = 0.35 };
                    { rest with nod = rest.nod -. 0.13; lids = 1.; gape = 0.7 };
                    { rest with nod = rest.nod -. 0.20; lids = 1.; gape = 1. } ] in
  match mood with
  | Calm ->
    let pose = { sitting with hat } and view = view 735. 314. in
    (* 48 seconds: a glance to the left, the butterfly, a yawn, a glance to the right *)
    let head = { loop = 48.; rows = (0., 175.); drawings = follow pose @ yawn pose;
                 shown = [ (4.9, 1); (6.3, 0) ]
                         @ [ (17.4, 1); (21.6, 2); (21.9, 3); (22.2, 4); (22.5, 5); (22.8, 6); (23.1, 7); (25.0, 6) ] @ run 25.12 0.12 [ 5; 4; 3; 0 ]
                         @ run 28.7 0.14 [ 8; 9; 10 ] @ run 30.4 0.16 [ 9; 8; 0 ]
                         @ run 40.8 0.12 [ 3; 4; 5 ] @ run 42.6 0.12 [ 4; 3; 0 ] } in
    { pose; view; blinks = true; reel_list = [ head ];
      css = breath 4. 575. view.floor ^ blink 1. ^ twitch view pose [ 7.8 ] ^ flap
            ^ flight 48. [ (16.6, 350., -30., 20.); (17.6, 420., 48., 28.); (18.3, 398., 74., -8.); (19.1, 446., 60., 18.); (19.9, 424., 92., -6.); (20.8, 462., 56., 22.); (21.6, 500., 26., 35.);
                           (22.4, 590., 20., 40.); (23.3, 700., 62., 30.); (24.0, 728., 92., 8.); (24.7, 764., 70., 30.); (25.8, 870., 20., 40.) ];
      extra = pf {|<g class="w">%s</g>|} butterfly;
      words = "A sitting cat" }
  | Busy ->
    let pose = { sitting with hat; body = Typing; wide = 1.24 } and view = view 690. 292. in
    let down = List.map (fun nod -> { pose with nod; yaw = 0.05 }) [ 0.10; 0.20 ] in
    (* 24 seconds: it types, looks down at the keys, glances about and loses a moment to the butterfly *)
    let head = { loop = 24.; rows = (0., 180.); drawings = follow pose @ down;
                 shown = run 3.4 0.10 [ 8; 9 ] @ run 6.4 0.10 [ 8; 0 ] @ run 9.0 0.08 [ 3; 4; 5 ] @ run 9.9 0.08 [ 4; 3; 0; 1 ] @ [ (10.9, 0) ]
                         @ run 13.4 0.10 [ 8; 9 ] @ run 15.2 0.10 [ 8; 0 ]
                         @ [ (16.3, 1); (18.4, 2); (18.6, 3); (18.8, 4); (19.0, 5); (19.2, 6); (19.4, 7); (20.8, 6) ] @ run 20.9 0.10 [ 5; 4; 3; 0 ] } in
    let lift l r = { pose with paws = (l, r) } in
    let tap t = run t 0.07 [ 1; 2; 1; 0; 3; 4; 3; 0 ] in
    let burst start n = List.concat (List.init n (fun i -> tap (start +. (0.6 *. float i)))) in
    let paws = { loop = 24.; rows = (190., 320.); drawings = [ lift 0. 0.05; lift 0. 0.12; lift 0.05 0.; lift 0.12 0. ];
                 shown = burst 0.3 3 @ burst 3.4 5 @ burst 7.2 2 @ burst 11.2 7 @ burst 21.4 4 } in
    let tx, ty = project view (0.72, 0.16, -0.42) in
    { pose; view; blinks = true; reel_list = [ head; paws ];
      css = breath 3. 575. view.floor ^ blink 0.45 ^ twitch view pose [ 5.6; 7.8; 8.7 ] ^ flap
            ^ pf ".t{transform-origin:%.0fpx %.0fpx;animation:t 2.4s ease-in-out infinite}@keyframes t{0%%,50%%,100%%{transform:none}25%%{transform:rotate(5deg)}75%%{transform:rotate(-3deg)}}" tx ty
            ^ flight 24. [ (15.7, 350., -30., 20.); (16.5, 424., 52., 28.); (17.1, 400., 78., -8.); (17.8, 452., 58., 20.); (18.4, 500., 28., 35.); (19.1, 592., 22., 40.); (19.8, 704., 62., 26.); (20.4, 748., 60., 20.); (21.3, 870., 16., 40.) ];
      extra = pf {|<g class="w">%s</g>|} butterfly;
      words = "A wide eyed cat typing on a small keyboard" }
  | Dozing ->
    let pose = { sitting with hat; lids = 1.; nod = 0.10 } and view = view 735. 314. in
    let nods = List.map (fun nod -> { pose with nod }) [ 0.18; 0.26; 0.34; 0.41 ] in
    let peek = { pose with nod = 0.02; lids = 0.55 } in
    (* 24 seconds: the head sinks, comes up with a start and one sleepy look, and later there is a yawn *)
    let head = { loop = 24.; rows = (0., 200.); drawings = nods @ [ peek ] @ yawn pose;
                 shown = run 3.0 0.32 [ 1; 2; 3; 4 ] @ run 7.4 0.07 [ 3; 2; 1; 0; 5 ] @ [ (9.4, 0) ]
                         @ run 15.6 0.16 [ 6; 7; 8 ] @ run 17.5 0.18 [ 7; 6; 0 ] } in
    let x, y = project view (from_head pose (0.42, 0.52, 0.)) in
    { pose; view; blinks = false; reel_list = [ head ];
      css = breath 6. 575. view.floor ^ twitch view pose [ 11.0 ] ^ zs_css; extra = zs (x +. 26., y +. 82.);
      words = "A sitting cat, dozing with its eyes shut," }
  | Asleep ->
    let pose = { sitting with hat; body = Curled; lids = 1.; nod = 0.12; yaw = 0.05 } in
    let view = { scale = 800.; column = 592.; floor = 296. } in
    let x, y = project view (from_head pose (0.42, 0.52, 0.)) in
    { pose; view; blinks = false; reel_list = [];
      css = breath 6. 575. 314. ^ twitch view pose [ 7.8 ] ^ zs_css; extra = zs (x +. 6., y -. 14.) ^ moon;
      words = "A cat curled up asleep under a small moon," }

(* ---- the card ---- *)

(* 1234 -> 1,234 *)
let rec commas n = if n < 1000 then string_of_int n else pf "%s,%03d" (commas (n / 1000)) (n mod 1000)
let plural n = if n = 1 then "" else "s"

(* one dot a week in rows of 18; the square root keeps small weeks visible next to the best one *)
let year weeks =
  let best = float (List.fold_left max 1 weeks) in
  String.concat "" (List.mapi (fun i n ->
      pf {|<circle cx="%d" cy="%d" r="%.1f"/>|} (44 + (i mod 18 * 15)) (222 + (i / 18 * 18)) (1.2 +. (5.2 *. sqrt (float n /. best)))) weeks)

let type_css = pf "@font-face{font-family:Dot;src:url(%s)}text{font-family:Dot,monospace;fill:#fff}" font

(* the last rule makes the words larger when the card is drawn at phone width *)
let words_css =
  {|.n{font-size:64px}.y{font-size:20px}.k{font-size:16px;fill:#c9d2ff}
@media(max-width:500px){.n{font-size:76px}.y{font-size:30px;transform:translateY(9px)}.k{font-size:26px;transform:translateY(4px)}}|}

let calm_css = "@media(prefers-reduced-motion:reduce){*{animation:none!important}}"

let sheet title css inside =
  String.concat "\n" [
    {|<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 832 320" width="832" height="320" role="img" aria-labelledby="t">|};
    pf {|<title id="t">%s</title>|} title;
    pf {|<style>%s%s
%s</style>|} type_css css calm_css;
    (* one pixel inside the edge, or browsers leave specks there when they scale the card *)
    {|<clipPath id="c"><rect id="r" x="1" y="1" width="830" height="318" rx="14"/></clipPath>|};
    pf {|<use href="#r" fill="%s"/><g clip-path="url(#c)">|} blue;
    inside;
    {|</g></svg>|} ]

let card weeks mood hat =
  let total = List.fold_left ( + ) 0 weeks and this_week = List.nth weeks (List.length weeks - 1) in
  let s = scene mood hat in
  let columns = (380., 740.) in
  let rest = scan columns (0., 320.) (cat_dots s.view ~blinks:s.blinks s.pose) in
  let always, made = reels ~name:"r" ~group:group_parts columns s.view rest s.reel_list in
  let wearing = match hat with Bare -> "" | Santa -> " It wears a Santa hat." | Party -> " It wears a party hat." in
  sheet
    (pf "%s drawn in white halftone dots on blue.%s %s contribution%s this year, %s this week." s.words wearing (commas total) (plural total) (commas this_week))
    (String.concat "\n" (words_css :: s.css :: List.map snd made))
    (String.concat "\n" [
        pf {|<g class="b" stroke="#fff" stroke-linecap="round" fill="none">%s%s</g>|} (group_parts always) (String.concat "" (List.map fst made));
        pf {|<g fill="#fff">%s</g>|} (year weeks);
        pf {|<text class="n" x="34" y="108">%s</text>|} (commas total);
        pf {|<text class="y" x="38" y="138">contribution%s this year</text>|} (plural total);
        pf {|<text class="k" x="38" y="196">%s this week</text>|} (commas this_week);
        pf {|<g fill="#fff">%s</g>|} s.extra ])

(* ---- the second scene: a hand strokes the cat ---- *)

(* the hand is set on the card's own axes, around the middle of the head: x to the right, y up, z toward the viewer *)
let sleeve = limb (1.75, 1.30, 0.) (1.02, 0.86, 0.) 0.25 0.225
let hand =
  let finger i =
    let z = 0.16 -. (0.105 *. float i) and up = 0.03 *. float i in
    let long = if i = 0 || i = 3 then 0. else 0.05 in
    rope [ ((0.30, 0.54 +. up, z), 0.066); ((0.02 -. long, 0.545 +. up, z), 0.060); ((-0.20 -. long, 0.44 +. up, z), 0.052) ] in
  let fingers = List.init 4 finger in
  let thumb = rope [ ((0.52, 0.52, 0.16), 0.08); ((0.28, 0.40, 0.29), 0.066); ((0.10, 0.36, 0.33), 0.054) ] in
  let palm = egg (0.46, 0.585, 0.) (0.27, 0.115, 0.23) and wrist = limb (1.10, 0.90, 0.) (0.62, 0.64, 0.) 0.135 0.125 in
  fun p -> List.fold_left (fun d finger -> Float.min d (blend 0.03 (finger p) (palm p))) (blend 0.12 (blend 0.08 (palm p) (wrist p)) (thumb p)) fingers

let hand_dots view centre =
  let own p =
    let x, y, z = p -| centre in
    let z, x = spin (-.around) (z, x) in
    (x, y, z) in
  let surface p = let q = own p in Float.min (hand q) (sleeve q) in
  fun x y ->
    let dir = ray view x y in
    match hit surface eye dir with
    | None -> []
    | Some t ->
      let p = eye +| (t *| dir) in
      let v = shade surface p dir in
      [ (Still, if sleeve (own p) < 0.004 then 0.08 +. (0.30 *. v) else Float.max 0.08 (1.05 *. v)) ]

let heart (x, y) size delay =
  let rows = [ ".##.##."; "#######"; "#######"; ".#####."; "..###.."; "...#..." ] in
  let dots = List.concat (List.mapi (fun r row ->
      List.filter_map (fun c -> if row.[c] = '#' then Some (4. *. float (c - 3), (4. *. float r) -. 10., 2.1) else None) (List.init 7 Fun.id)) rows) in
  pf {|<g transform="translate(%g %g) scale(%g)"><g class="h" style="animation-delay:%gs">%s</g></g>|} x y size delay (speckle dots)

let petting =
  let pose = { sitting with yaw = 0.16; nod = -0.04; lids = 1.; happy = true; flat = 0.2 } in
  let centre, _ = perch pose in
  let view = { scale = 1330.; column = 416.; floor = 0. } in
  let _, y = project view centre in
  let view = { view with floor = 214. -. y } in
  let cat = scan (200., 640.) (0., 320.) (cat_dots view ~blinks:false pose) in
  (* the hand is drawn past the edges of the card, so no cut shows when it moves *)
  let hand = scan (240., 900.) (-60., 320.) (hand_dots view centre) in
  let first = List.map (fun (key, dots) -> (key, snd (List.hd dots))) in
  let purr (x, y) px delay = pf {|<text class="p" style="font-size:%dpx;animation-delay:%gs" x="%g" y="%g">purr</text>|} px delay x y in
  sheet "A hand strokes the head of the halftone cat. Its eyes are shut, small hearts float up and it purrs."
    (String.concat "\n" [
        (* 4 seconds: the hand goes from the brow to the back of the head, lifts and comes back; the head gives way under it *)
        ".b{transform-origin:416px 330px;animation:b 4s ease-in-out infinite}@keyframes b{0%,100%{transform:none}30%{transform:scale(1.012,.978) rotate(.6deg)}55%{transform:scale(1.004,.99) rotate(1.2deg)}78%{transform:scale(.996,1.012)}}";
        ".s{transform-origin:416px 214px;animation:s 4s ease-in-out infinite}@keyframes s{0%,100%{transform:translate(-26px,4px) rotate(-5deg)}30%{transform:translate(14px,3px) rotate(1deg)}55%{transform:translate(62px,14px) rotate(8deg)}78%{transform:translate(24px,-30px) rotate(1deg)}}";
        ".h{animation:h 4.8s ease-in-out infinite backwards}@keyframes h{0%{opacity:0;transform:translateY(24px) scale(.6)}25%,60%{opacity:1}100%{opacity:0;transform:translateY(-34px)}}";
        ".p{animation:p 2.4s ease-in-out infinite backwards}@keyframes p{0%,100%{opacity:.15}30%,70%{opacity:1}40%,60%{transform:translateX(1.5px)}50%{transform:translateX(-1.5px)}}" ])
    (String.concat "\n" [
        pf {|<g class="b" stroke="#fff" stroke-linecap="round" fill="none">%s</g>|} (ink (first cat));
        (* a blue copy with wide dots under the hand hides the cat behind it *)
        pf {|<g class="s" stroke="#fff" stroke-linecap="round" fill="none"><g stroke="%s"><path stroke-width="9" d="%s"/></g>%s</g>|} blue
          (String.concat "" (List.map (fun (key, _) -> let x, y = place key in pf "M%.0f %.0fh0" x y) hand)) (ink (first hand));
        pf {|<g fill="#fff">%s</g>|} (String.concat "" [ heart (232., 92.) 1.15 0.; heart (268., 48.) 0.8 1.6; heart (196., 52.) 0.7 3.2; heart (604., 206.) 0.9 2.4 ]);
        purr (52., 150.) 52 0.; purr (112., 204.) 38 0.8; purr (60., 250.) 30 1.6; purr (640., 262.) 38 1.2 ])

(* ---- the buttons ---- *)

(* a blue key with a cat's ears; each is its own picture, because links inside an SVG do not work in a README *)
let button label =
  (* the left ear with its hollow in dots; the right one is its mirror image *)
  let hollow = grid 18. 40. 10. 25. 3.5 (fun x y -> if y -. 9. > (x -. 20.) *. 0.62 then 0.75 -. ((x -. 18.) /. 30.) else 0.) in
  let ear = pf {|<path d="M10 40L16 5q1 -4 5 -2L64 24z" fill="%s"/><g fill="#fff">%s</g>|} blue (speckle hollow) in
  let shine = grid 16. 256. 70. 78. 3.5 (fun _ y -> 0.12 +. (0.5 *. sat ((y -. 70.) /. 8.))) in
  String.concat "\n" [
    {|<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 272 84" width="272" height="84" role="img" aria-labelledby="t">|};
    pf {|<title id="t">%s</title>|} label;
    pf {|<style>%stext{font-size:32px;text-anchor:middle}@media(max-width:170px){text{font-size:44px;transform:translateY(3px)}}</style>|} type_css;
    pf {|<rect x="1" y="22" width="270" height="61" rx="14" fill="%s"/>|} blue;
    ear; pf {|<g transform="translate(272 0) scale(-1 1)">%s</g>|} ear;
    pf {|<g fill="#fff">%s</g>|} (speckle shine);
    pf {|<text x="136" y="59">%s</text>|} label;
    {|</svg>|} ]

let write folder name svg =
  let oc = open_out_bin (Filename.concat folder name) in
  output_string oc svg; close_out oc;
  Printf.printf "%s: %d KB\n" (Filename.concat folder name) (String.length svg / 1024)

let () =
  match Sys.argv with
  | [| _; weeks; last_7; clock; folder |] ->
    let weeks = String.split_on_char ' ' weeks |> List.filter (( <> ) "") |> List.map int_of_string and last_7 = int_of_string last_7 in
    if weeks = [] || List.length weeks > 54 then failwith "expected 1 to 54 weekly counts";
    if last_7 < 0 || List.exists (fun n -> n < 0) weeks then failwith "counts cannot be negative";
    let day, hour = Scanf.sscanf clock "%5s %d%!" (fun day hour -> (day, hour)) in
    if hour < 0 || hour > 23 then failwith "the hour goes from 0 to 23";
    write folder "halftone-cat.svg" (card weeks (mood_of weeks last_7 hour) (hat_of day));
    write folder "pet-the-cat.svg" petting;
    List.iter (fun (name, label) -> write folder (pf "button-%s.svg" name) (button label)) [ ("linkedin", "LinkedIn"); ("kaggle", "Kaggle"); ("projects", "Projects") ]
  | _ -> prerr_endline {|usage: ocaml cat/cat.ml "<w1> <w2> ... <wn>" <last 7 days> "<MM-DD HH>" <folder>|}; exit 2
