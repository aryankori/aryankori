(* The halftone cat card on the profile README: a sitting cat in white dots on blue.
   Run from the repo root:  ocaml cat/cat.ml "<w1> <w2> ... <wn>" <out.svg>
     the numbers are contributions per week over the last year, oldest first, this week last
   The cat is a small 3D shape made of formulas; each dot is one ray, and its size is the brightness there.
   It breathes, blinks slowly and twitches an ear, with CSS inside the SVG; at rest it is the plain drawing.
   Plain OCaml, no packages. The font is embedded, so the SVG is one file.
   .github/workflows/lake.yml redraws it every few hours, together with the lake card. *)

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

(* ---- shapes: each function gives the distance from a point to a surface ---- *)
let sat x = Float.max 0. (Float.min 1. x)
let mix a b t = a +. ((b -. a) *. t)
let ( +| ) (a, b, c) (d, e, f) = (a +. d, b +. e, c +. f)
let ( -| ) (a, b, c) (d, e, f) = (a -. d, b -. e, c -. f)
let ( *| ) k (a, b, c) = (k *. a, k *. b, k *. c)
let dot (a, b, c) (d, e, f) = (a *. d) +. (b *. e) +. (c *. f)
let len v = sqrt (dot v v)
let unit v = (1. /. (len v +. 1e-12)) *| v

let egg centre (a, b, d) p =
  let x, y, z = p -| centre in
  let k0 = len (x /. a, y /. b, z /. d) and k1 = len (x /. (a *. a), y /. (b *. b), z /. (d *. d)) in
  if k1 < 1e-9 then -.Float.min a (Float.min b d) else k0 *. (k0 -. 1.) /. k1

(* a rod from a to b whose radius goes from ra to rb *)
let limb a b ra rb p =
  let pa = p -| a and ba = b -| a in
  let t = sat (dot pa ba /. dot ba ba) in
  len (pa -| (t *| ba)) -. mix ra rb t

(* join two shapes with a soft seam of width k *)
let blend k a b =
  let m = Float.max 0. (k -. Float.abs (a -. b)) /. k in
  Float.min a b -. (m *. m *. k *. 0.25)

(* ---- the cat ---- *)

(* a point in the head's own axes, which are tilted a little; first the mirrored x *)
let in_head p =
  let x, y, z = p -| (0., 1.66, 0.24) in
  let a = 0.16 in
  let x, y = ((x *. cos a) +. (y *. sin a), (y *. cos a) -. (x *. sin a)) in
  (Float.abs x, x, y, z)

let tail =
  let bends = [ (-0.35, 0.14, -0.35); (-0.78, 0.10, -0.12); (-0.90, 0.10, 0.30); (-0.66, 0.10, 0.70); (-0.28, 0.10, 0.84) ]
  and radii = [ 0.11; 0.105; 0.10; 0.095; 0.07 ] in
  let rec pieces = function
    | (a, ra) :: ((b, rb) :: _ as rest) -> limb a b ra rb :: pieces rest
    | _ -> [] in
  let pieces = pieces (List.combine bends radii) in
  fun p -> List.fold_left (fun d piece -> blend 0.05 d (piece p)) 9. pieces

(* the head without its ears, and the ears, both in the head's own axes *)
let skull q = blend 0.10 (egg (0., 0.02, 0.) (0.44, 0.37, 0.37) q) (egg (0.13, -0.13, 0.27) (0.17, 0.12, 0.14) q)
let ear q = blend 0.05 (limb (0.26, 0.20, -0.02) (0.335, 0.50, 0.0) 0.15 0.03 q) (limb (0.15, 0.29, -0.02) (0.335, 0.50, 0.0) 0.08 0.03 q)

let surface p =
  let x, y, z = p in
  let m = (Float.abs x, y, z) in
  let body = blend 0.35 (egg (0., 0.62, -0.10) (0.50, 0.66, 0.52) p) (egg (0., 1.08, 0.12) (0.32, 0.46, 0.32) p) in
  let body = blend 0.18 body (egg (0.36, 0.32, 0.12) (0.27, 0.33, 0.44) m) in
  let legs = Float.min (limb (0.15, 0.86, 0.26) (0.15, 0.10, 0.46) 0.14 0.095 m) (egg (0.15, 0.07, 0.54) (0.12, 0.085, 0.17) m) in
  let body = blend 0.10 body legs in
  let ax, _, hy, hz = in_head p in
  let q = (ax, hy, hz) in
  let hollow = limb (0.27, 0.28, 0.13) (0.325, 0.45, 0.07) 0.08 0.015 q in
  let head = Float.max (blend 0.06 (skull q) (ear q)) (-.hollow) in
  Float.min (tail p) (blend 0.12 body head)

let normal p =
  let e = 0.002 in
  let d v = surface (p +| v) -. surface (p -| v) in
  unit (d (e, 0., 0.), d (0., e, 0.), d (0., 0., e))

(* walk along a ray until it touches the cat *)
let hit origin dir =
  let rec go t steps =
    if steps = 0 || t > 12. then None
    else
      let s = surface (origin +| (t *| dir)) in
      if s < 0.0015 then Some t else go (t +. (0.9 *. s)) (steps - 1) in
  go 2. 110

let turn (x, y, z) =
  let a = 0.42 in
  ((x *. cos a) +. (z *. sin a), y, (z *. cos a) -. (x *. sin a))
let eye = turn (0., 1.42, 6.2)
let light = turn (unit (-0.55, 0.75, 0.62))

(* the dots that move apart from the rest: one ear, the glints in the eyes, and the lids in rows from the top down *)
type part = Still | Ear | Glint | Lid of int
let lid_rows = 7

(* the dots of the card at x, y, each with its part and its brightness: 0 is bare blue, 1 is a full dot *)
let dots x y =
  let dir = turn (unit ((x -. 590.) /. 735., (150. -. y) /. 735. -. 0.03, -1.)) in
  match hit eye dir with
  | None -> []
  | Some t ->
    let p = eye +| (t *| dir) in
    let n = normal p in
    let lit = Float.max 0. (dot n light) in
    let rim = (1. -. Float.abs (dot n dir)) ** 3. in
    let crease = sat (0.35 +. (surface (p +| (0.16 *| n)) /. 0.16 *. 0.65)) in
    let v = ((0.14 +. (0.86 *. lit)) *. crease) +. (0.25 *. rim) in
    let ax, hx, hy, hz = in_head p in
    let _, py, _ = p in
    (* soft tabby bands on the body and tail, then on the brow *)
    let v = if hy < -0.42 && Float.rem ((py *. 5.5) +. (0.5 *. sin (6. *. ax)) +. 20.) 1. < 0.30 then v *. 0.62 else v in
    let v = if hy > 0.14 && hz > 0. && ax < 0.17 && Float.rem ((ax *. 15.) +. 0.5) 1. < 0.40 then v *. 0.5 else v in
    let front = hz > 0.1 in
    let u = (ax -. 0.17) /. 0.088 and w = (hy -. 0.03) /. 0.098 in
    let glint = hypot (hx -. (if hx > 0. then 0.145 else -0.195)) (hy -. 0.072) < 0.036 in
    if front && hypot u w < 1. then
      (* an open eye is bare blue with a glint; a shut one is fur with a curved line of bare blue *)
      let shut = if Float.abs (w +. 0.42 -. (0.35 *. u *. u)) < 0.14 then 0. else v in
      let row = int_of_float ((1. -. w) /. 2. *. float lid_rows) in
      (Lid row, shut) :: (if glint then [ (Glint, 1.) ] else [])
    else if front && hypot (ax /. 0.045) ((hy +. 0.085) /. 0.028) < 1. then []
    else if hx > 0. && hy > 0.2 && ear (ax, hy, hz) < skull (ax, hy, hz) then [ (Ear, v) ]
    else [ (Still, v) ]

(* the cat sits between these columns, so the rest of the card needs no rays *)
let left = 440. and right = 690.

(* a honeycomb of dots in 12 sizes; one path per size in each part keeps the file small *)
let halftone =
  let pitch = 3.5 in
  let row_h = pitch *. sqrt 3. /. 2. in
  let parts = Hashtbl.create 16 in
  let sizes part =
    if not (Hashtbl.mem parts part) then Hashtbl.add parts part (Array.init 13 (fun _ -> Buffer.create 400));
    Hashtbl.find parts part in
  for r = 0 to int_of_float (320. /. row_h) + 1 do
    for c = 0 to int_of_float (832. /. pitch) + 1 do
      let x = (float c +. (if r land 1 = 0 then 0. else 0.5)) *. pitch and y = float r *. row_h in
      if x > left && x < right then
        List.iter (fun (part, v) ->
            let k = int_of_float (sat v *. 12.99) in
            if k > 0 then Buffer.add_string (sizes part).(k) (pf "M%.1f %.1fh0" x y)) (dots x y)
    done
  done;
  fun part ->
    String.concat "" (List.init 12 (fun i ->
        let k = i + 1 in
        match Buffer.contents (sizes part).(k) with
        | "" -> ""
        | d -> pf {|<path stroke-width="%.2f" d="%s"/>|} (pitch *. 1.12 *. sqrt (float k /. 12.)) d))

(* ---- the motion ---- *)

(* One loop is 12 seconds: three breaths, one slow blink, one ear twitch. Every part starts and ends at rest,
   so the loop has no seam. Only transform and opacity change, and only on whole groups. *)
let at seconds = pf "%.2f%%" (seconds /. 12. *. 100.)

(* the lid comes down row by row, then lifts from the bottom row up, a little slower *)
let blink name row rest away =
  let shut = 2.2 +. (0.10 *. float row) and lift = 3.6 +. (0.13 *. float (lid_rows - 1 - row)) in
  pf "@keyframes %s{0%%,%s,%s,100%%{opacity:%d}%s,%s{opacity:%d}}"
    name (at shut) (at (lift +. 0.4)) rest (at (shut +. 0.3)) (at lift) away

let motion =
  String.concat "\n" [
    "";
    ".b{transform-origin:575px 314px;animation:b 4s ease-in-out infinite}@keyframes b{0%,100%{transform:none}42%{transform:scale(1.008,1.012)}}";
    (* the ear leans along its own base line, 25 degrees down, so its root stays on the head *)
    (let lean a = pf "{transform:rotate(25deg) skewX(%ddeg) rotate(-25deg)}" a in
     pf ".e{transform-origin:604px 57px;animation:e 12s ease-in-out infinite}@keyframes e{0%%,%s,%s,100%%%s%s%s%s%s%s%s}"
       (at 7.8) (at 8.55) (lean 0) (at 7.93) (lean (-19)) (at 8.07) (lean (-3)) (at 8.2) (lean (-12)));
    ".g,.l{animation:g 12s ease-in-out infinite}.l{opacity:0}" ^ blink "g" 2 1 0;
    String.concat "" (List.init lid_rows (fun row -> blink (pf "l%d" row) row 0 1));
    "@media(prefers-reduced-motion:reduce){.b,.e,.g,.l{animation:none!important}}" ]

let cat =
  String.concat "" [
    halftone Still;
    pf {|<g class="e">%s</g>|} (halftone Ear);
    pf {|<g class="g">%s</g>|} (halftone Glint);
    String.concat "" (List.init lid_rows (fun row -> pf {|<g class="l" style="animation-name:l%d">%s</g>|} row (halftone (Lid row)))) ]

(* ---- the numbers ---- *)

(* 1234 -> 1,234 *)
let rec commas n = if n < 1000 then string_of_int n else pf "%s,%03d" (commas (n / 1000)) (n mod 1000)
let plural n = if n = 1 then "" else "s"

(* one dot a week in rows of 18; the square root keeps small weeks visible next to the best one *)
let year weeks =
  let best = float (List.fold_left max 1 weeks) in
  String.concat "" (List.mapi (fun i n ->
      pf {|<circle cx="%d" cy="%d" r="%.1f"/>|} (44 + (i mod 18 * 15)) (222 + (i / 18 * 18)) (1.2 +. (5.2 *. sqrt (float n /. best)))) weeks)

(* the last rule makes the words larger when the card is drawn at phone width *)
let css =
  pf {|@font-face{font-family:Dot;src:url(%s)}text{font-family:Dot,monospace;fill:#fff}.n{font-size:64px}.y{font-size:20px}.k{font-size:16px;fill:#c9d2ff}
@media(max-width:500px){.n{font-size:76px}.y{font-size:30px;transform:translateY(9px)}.k{font-size:26px;transform:translateY(4px)}}|} font

let card weeks =
  let total = List.fold_left ( + ) 0 weeks and this_week = List.nth weeks (List.length weeks - 1) in
  String.concat "\n" [
    {|<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 832 320" width="832" height="320" role="img" aria-labelledby="t">|};
    pf {|<title id="t">A sitting cat drawn in white halftone dots on blue. %s contribution%s this year, %s this week.</title>|} (commas total) (plural total) (commas this_week);
    pf {|<style>%s%s</style>|} css motion;
    (* one pixel inside the edge, or browsers leave specks there when they scale the card *)
    {|<rect x="1" y="1" width="830" height="318" rx="14" fill="#1f3df0"/>|};
    pf {|<g class="b" stroke="#fff" stroke-linecap="round" fill="none">%s</g>|} cat;
    pf {|<g fill="#fff">%s</g>|} (year weeks);
    pf {|<text class="n" x="34" y="108">%s</text>|} (commas total);
    pf {|<text class="y" x="38" y="138">contribution%s this year</text>|} (plural total);
    pf {|<text class="k" x="38" y="196">%s this week</text>|} (commas this_week);
    {|</svg>|} ]

let () =
  match Sys.argv with
  | [| _; weeks; out |] ->
    let weeks = String.split_on_char ' ' weeks |> List.filter (( <> ) "") |> List.map int_of_string in
    if weeks = [] || List.length weeks > 54 then failwith "expected 1 to 54 weekly counts";
    if List.exists (fun n -> n < 0) weeks then failwith "counts cannot be negative";
    let svg = card weeks in
    let oc = open_out_bin out in
    output_string oc svg; close_out oc;
    Printf.printf "%s: %d weeks, %d this year, %d KB\n" out (List.length weeks) (List.fold_left ( + ) 0 weeks) (String.length svg / 1024)
  | _ -> prerr_endline {|usage: ocaml cat/cat.ml "<w1> <w2> ... <wn>" <out.svg>|}; exit 2
