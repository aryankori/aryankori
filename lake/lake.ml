(* The Upper Lake card on the profile README: painted layers, animated with CSS inside one SVG.
   Run from the repo root:  ocaml lake/lake.ml <today> <usual> <out.svg>
     today = contributions today, usual = median of the active days in the last year
   At least one contribution today: the boat sails at sunset. None: it rests at anchor at night.
   Plain OCaml, no packages. Fonts and layers are embedded, so the SVG is one file.
   .github/workflows/lake.yml redraws it every few hours. *)

let pf = Printf.sprintf
let cat = String.concat "\n"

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
let layer name = "data:image/webp;base64," ^ base64 (read (pf "%s/layers/%s.webp" here name))
let font name = "data:font/woff2;base64," ^ base64 (read (pf "%s/fonts/%s.woff2" here name))

(* small fixed-seed generator, so every run draws the same scene *)
let seed = ref 20261223
let rnd () =
  seed := !seed * 16807 mod 2147483647;
  float !seed /. 2147483647.
let between a b = a +. (rnd () *. (b -. a))
let many n f = String.concat "" (List.init n f)

type day = Sailing | Resting

type look = {
  sky : string; water : string; statue : string; boat : string; branch : string;
  boat_box : float * float * float * float;
  glow : string; glint : string; streak : string; haze : string;
  ink : string; ink_soft : string; bird : string;
}

let look = function
  | Sailing ->
    { sky = "sky-day"; water = "water-day"; statue = "statue-day"; boat = "boat-day"; branch = "branch-day";
      boat_box = (221.7, 92.1, 171.5, 205.8);
      glow = "#fff4c9"; glint = "#fffbe6"; streak = "#fff3df"; haze = "#f8c9a0";
      ink = "#5b2333"; ink_soft = "#6d3040"; bird = "#6b4652" }
  | Resting ->
    { sky = "sky-night"; water = "water-night"; statue = "statue-night"; boat = "boat-night"; branch = "branch-night";
      boat_box = (211.9, 94.6, 183.8, 203.4);
      glow = "#dfe8ff"; glint = "#e9f0ff"; streak = "#b9c9ee"; haze = "#3a4f86";
      ink = "#fdf3dc"; ink_soft = "#dfe4f5"; bird = "#c5cfe8" }

let horizon = 243.
let waterline = 293.

(* ---- water: thin strips, each sliding on its own phase, so the painting ripples ---- *)
let strips = 24
let strip_y i = horizon +. (77. *. ((float i /. float strips) ** 1.25))

let water_defs =
  many strips (fun i ->
      let y = strip_y i in
      pf {|<clipPath id="s%d"><rect x="2" y="%.2f" width="828" height="%.2f"/></clipPath>|}
        i y (strip_y (i + 1) -. y +. 0.7))

(* a still copy sits underneath, since the strips stop 2px short of the card edge *)
let water =
  {|<use href="#wtr"/>|} ^
  many strips (fun i ->
      let depth = float i /. float strips in
      pf {|<g clip-path="url(#s%d)"><g class="w" style="--a:%.2fpx;animation-delay:%.2fs"><use href="#lake"/></g></g>|}
        i (0.35 +. (2.3 *. depth)) (-. (float i *. 0.21)))

(* a brush stroke: pointed at both ends, slightly bowed *)
let stroke x y w h = pf "M%.1f %.1fq%.1f %.1f %.1f 0q%.1f %.1f %.1f 0Z" x y (w /. 2.) (-. h) w (-. w /. 2.) h (-. w)

let glints =
  many 54 (fun i ->
      let on_path = i < 38 in
      let d = rnd () ** 0.8 in
      let y = horizon +. 3. +. (d *. 71.) in
      let x =
        if on_path then 462. +. ((rnd () +. rnd () -. 1.) *. (10. +. (52. *. d)))
        else between 10. 820. in
      let w = (4. +. (17. *. d)) *. between 0.6 1.2 in
      pf {|<path class="g" style="--o:%.2f;animation-duration:%.2fs;animation-delay:-%.2fs" d="%s"/>|}
        (if on_path then between 0.65 1. else between 0.25 0.5)
        (between 1.8 4.2) (between 0. 4.) (stroke (x -. (w /. 2.)) y w (0.7 +. (1.3 *. d))))

let streaks day =
  many 18 (fun _ ->
      let d = rnd () in
      let y = horizon +. 9. +. (d *. 66.) in
      let w = 26. +. (95. *. d *. between 0.5 1.) in
      let base = match day with Sailing -> 30. -. (19. *. d) | Resting -> 150. -. (60. *. d) in
      pf {|<path class="st" style="--o:%.2f;animation-duration:%.1fs;animation-delay:-%.1fs" d="%s"/>|}
        (between 0.18 0.42) base (between 0. base) (stroke 0. y w (0.8 +. (1.5 *. d))))

let petals =
  many 9 (fun i ->
      let x = between 430. 850. and dur = between 11. 19. and size = between 8. 13. in
      pf {|<g class="fall" style="--dx:%.0fpx;animation-duration:%.1fs;animation-delay:-%.1fs"><g class="sway" style="animation-duration:%.1fs;animation-delay:-%.1fs"><use href="#p%d" width="%.1f" height="%.1f" x="%.1f" y="-20"/></g></g>|}
        (between (-330.) (-170.)) dur (between 0. dur) (between 2.4 4.) (between 0. 3.) (i mod 2) size size x)

let dust =
  many 22 (fun _ ->
      let dur = between 7. 13. in
      pf {|<circle class="du" style="--dx:%.0fpx;--o:%.2f;animation-duration:%.1fs;animation-delay:-%.1fs" cx="%.0f" cy="%.0f" r="%.1f"/>|}
        (between (-40.) 40.) (between 0.35 0.85) dur (between 0. dur) (between 20. 820.) (between 150. 330.) (between 0.7 1.7))

let stars =
  many 40 (fun _ ->
      let y = 6. +. (120. *. (rnd () ** 1.4)) in
      pf {|<circle class="g" style="--o:%.2f;animation-duration:%.1fs;animation-delay:-%.1fs" cx="%.0f" cy="%.0f" r="%.1f"/>|}
        (between 0.35 0.95) (between 3. 7.) (between 0. 7.) (between 100. 825.) y (between 0.5 1.1))

let birds =
  many 6 (fun i ->
      let x = float (i * 15) +. between 0. 7. and y = (if i mod 2 = 0 then 0. else 8.) +. between 0. 7. in
      let s = between 0.62 1. in
      pf {|<g transform="translate(%.1f %.1f) scale(%.2f)"><path class="flap" style="animation-duration:%.2fs;animation-delay:-%.2fs" d="M-8-3.500C-5.500-5-2.500-3.500 0 0C2.500-3.500 5.500-5 8-3.500C5.500-3.600 2.500-1.500 0 1.700C-2.500-1.500-5.500-3.600-8-3.500Z"/></g>|}
        x y s (between 0.85 1.25) (between 0. 1.))

let drops =
  many 11 (fun _ ->
      let dur = between 0.9 1.6 in
      pf {|<circle class="dr" style="--dx:%.0fpx;--dy:%.0fpx;animation-duration:%.2fs;animation-delay:-%.2fs" cx="%.1f" cy="%.1f" r="%.1f"/>|}
        (between (-26.) 10.) (between (-17.) (-6.)) dur (between 0. dur) (between 366. 384.) (between 287. 292.) (between 0.7 1.7))

let css day =
  let sailing = day = Sailing in
  let p a b = if sailing then a else b in
  pf {|
@font-face{font-family:Yatra;src:url(%s)}
@font-face{font-family:Mukta;src:url(%s)}
.name{font:400 37px Yatra,Georgia,serif}.line{font:600 15.5px Mukta,'Segoe UI',sans-serif}.place{font:600 13px Mukta,'Nirmala UI',sans-serif}
.sail{font:400 46px Yatra,Georgia,serif}
.w{animation:w %s ease-in-out infinite alternate}@keyframes w{from{transform:translateX(calc(var(--a)*-1))}to{transform:translateX(var(--a))}}
.g{opacity:var(--o);animation:g ease-in-out infinite}@keyframes g{0%%,100%%{opacity:0}50%%{opacity:var(--o)}}
.st{opacity:0;animation:st linear infinite}@keyframes st{0%%{transform:translateX(850px);opacity:0}12%%,85%%{opacity:var(--o)}100%%{transform:translateX(-130px);opacity:0}}
.cloud{opacity:0;transform-origin:462px 172px;animation:cloud 44s linear infinite}.cloud.b{animation-delay:-22s}
@keyframes cloud{0%%{opacity:0;transform:scale(1)}50%%{opacity:1}100%%{opacity:0;transform:scale(1.13)}}
.sun{transform-origin:462px 172px;animation:sun 7s ease-in-out infinite alternate}@keyframes sun{from{opacity:.62;transform:scale(.94)}to{opacity:1;transform:scale(1.08)}}
.mid{animation:mid 23s ease-in-out infinite alternate}@keyframes mid{from{transform:translateX(-2px)}to{transform:translateX(2.500px)}}
.drift{animation:drift %s ease-in-out infinite alternate}@keyframes drift{from{transform:translateX(-%spx)}to{transform:translateX(%spx)}}
.heave{animation:heave %s ease-in-out infinite alternate}@keyframes heave{from{transform:translateY(%spx)}to{transform:translateY(-%spx)}}
.roll{transform-origin:305px 291px;animation:roll %s ease-in-out infinite alternate}@keyframes roll{from{transform:rotate(-%sdeg)}to{transform:rotate(%sdeg)}}
.arrive{animation:arrive 4.500s cubic-bezier(.16,.72,.24,1) both}@keyframes arrive{from{transform:translateX(-%spx);opacity:0}30%%{opacity:1}}
.wake{opacity:0;animation:wake 5s linear infinite}.wake.b{animation-delay:-2.500s}@keyframes wake{0%%{opacity:0;transform:translateX(16px)}50%%{opacity:.8}100%%{opacity:0;transform:translateX(-34px)}}
.foam{animation:foam 2.300s ease-in-out infinite alternate}@keyframes foam{from{opacity:.65;transform:translateX(3px)}to{opacity:.95;transform:translateX(-4px)}}
.dr{opacity:0;animation:dr cubic-bezier(.2,.6,.5,1) infinite}@keyframes dr{0%%{opacity:0;transform:none}15%%{opacity:.95}55%%{transform:translate(calc(var(--dx)*.6),var(--dy))}100%%{opacity:0;transform:translate(var(--dx),3px)}}
.branch{transform-origin:838px -8px;animation:branch 6.500s ease-in-out infinite alternate}@keyframes branch{from{transform:rotate(-1.300deg)}to{transform:rotate(1.700deg)}}
.enter{animation:enter 2.400s cubic-bezier(.2,.7,.2,1) .3s both}@keyframes enter{from{transform:translate(50px,-46px);opacity:0}}
.fall{opacity:0;animation:fall linear infinite}@keyframes fall{0%%{transform:none;opacity:0}8%%,88%%{opacity:1}100%%{transform:translate(var(--dx),350px);opacity:0}}
.sway{transform-box:fill-box;transform-origin:50%% -60%%;animation:sway ease-in-out infinite alternate}@keyframes sway{from{transform:rotate(-55deg) scaleX(.55)}to{transform:rotate(70deg) scaleX(1)}}
.du{opacity:0;animation:du ease-in-out infinite}@keyframes du{0%%{opacity:0;transform:none}35%%,65%%{opacity:var(--o)}100%%{opacity:0;transform:translate(var(--dx),-95px)}}
.flock{opacity:0;animation:flock 38s linear 1s infinite}@keyframes flock{0%%{opacity:0;transform:translate(610px,96px) scale(.75)}10%%,80%%{opacity:.85}100%%{opacity:0;transform:translate(330px,44px) scale(1.050)}}
.flap{animation:flap ease-in-out infinite alternate}@keyframes flap{from{transform:scaleY(1.150)}to{transform:scaleY(-.45)}}
.lamp{animation:lamp 2.600s ease-in-out infinite alternate}@keyframes lamp{from{opacity:.15}to{opacity:1}}
.lantern{transform-box:fill-box;transform-origin:center;animation:lantern 3.400s ease-in-out infinite alternate}@keyframes lantern{from{opacity:.7;transform:scale(.92)}to{opacity:1;transform:scale(1.080)}}
.write{animation:write 1.700s cubic-bezier(.45,.05,.35,1) .7s both}@keyframes write{from{clip-path:inset(-30%% 100%% -30%% -2%%);opacity:.3}to{clip-path:inset(-30%% -4%% -30%% -2%%);opacity:1}}
.up{animation:up 1.200s ease-out 1.900s both}.up.c{animation-delay:2.300s}@keyframes up{from{opacity:0;transform:translateY(9px)}}
@media (prefers-reduced-motion:reduce){*{animation:none!important}.wake:not(.b){opacity:.75}}|}
    (font "yatra") (font "mukta")
    (p "2.7s" "4.6s")
    (p "17s" "26s") (p "9" "3") (p "11" "3")
    (p "2.3s" "4.4s") (p "1.7" ".8") (p "2.2" ".9")
    (p "3.1s" "5.6s") (p "1.9" ".7") (p "1.5" ".8")
    (p "170" "24")

let scene day ~count ~line =
  let l = look day in
  let bx, by, bw, bh = l.boat_box in
  let flip y k = pf {|translate(0 %.1f) scale(1 -%.2f) translate(0 -%.1f)|} y k y in
  let boat_img = pf {|<use href="#boat"/>|} in
  let boat_extra =
    match day with
    | Sailing ->
      pf {|<text class="sail" style="font-size:%dpx" x="287" y="233" text-anchor="middle" transform="rotate(-2 287 233)" fill="#8f3529" fill-opacity=".86">%d</text>|}
        (if count > 99 then 32 else 46) count
    | Resting ->
      {|<circle class="lantern" cx="292" cy="163" r="46" fill="url(#lan)"/><circle class="lantern" cx="292" cy="163" r="13" fill="url(#lan)"/>|} in
  let motion inner =
    pf {|<g class="arrive"><g class="drift"><g class="heave"><g class="roll">%s</g></g></g></g>|} inner in
  cat [
    pf {|<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 832 320" width="832" height="320" role="img" aria-labelledby="t d">|};
    pf {|<title id="t">Aryan Kori, on Upper Lake, Bhopal</title><desc id="d">%s. A painted scene of a small sailing boat on Bhopal's Upper Lake, with the Raja Bhoj statue behind it.</desc>|} line;
    pf {|<style>%s</style>|} (css day);
    {|<defs>|};
    (* one pixel inside the edge, or browsers leave specks there when they scale the card *)
    pf {|<clipPath id="card"><rect x="1" y="1" width="830" height="318" rx="16"/></clipPath>|};
    (* drawn slightly oversize, so the pale paper edge of the painting stays outside the card *)
    pf {|<image id="sky" href="%s" x="-13" y="-7.600" width="858" height="257.800"/>|} (layer l.sky);
    pf {|<image id="wtr" href="%s" x="-22" y="243" width="876" height="80" preserveAspectRatio="none"/>|} (layer l.water);
    pf {|<image id="statue" href="%s" x="569" y="8" width="119" height="276.700"/>|} (layer l.statue);
    pf {|<image id="boat" href="%s" x="%.1f" y="%.1f" width="%.1f" height="%.1f"/>|} (layer l.boat) bx by bw bh;
    (match day with
     | Sailing ->
       pf {|<image id="wk" href="%s" x="-14" y="276" width="286" height="37" preserveAspectRatio="none"/><image id="fm" href="%s" x="214" y="287" width="192" height="13" preserveAspectRatio="none"/>|}
         (layer "wake") (layer "foam")
     | Resting -> "");
    pf {|<radialGradient id="glow"><stop offset="0" stop-color="%s" stop-opacity=".95"/><stop offset=".22" stop-color="%s" stop-opacity=".5"/><stop offset="1" stop-color="%s" stop-opacity="0"/></radialGradient>|} l.glow l.glow l.glow;
    {|<radialGradient id="hull"><stop offset=".2" stop-color="#1c3b4a" stop-opacity=".6"/><stop offset="1" stop-color="#1c3b4a" stop-opacity="0"/></radialGradient>|};
    {|<radialGradient id="lan"><stop offset="0" stop-color="#fff1b8" stop-opacity=".95"/><stop offset=".3" stop-color="#ffc861" stop-opacity=".45"/><stop offset="1" stop-color="#ffb347" stop-opacity="0"/></radialGradient>|};
    pf {|<linearGradient id="haze" x2="0" y2="1"><stop offset="0" stop-color="%s" stop-opacity="0"/><stop offset=".8" stop-color="%s" stop-opacity=".42"/><stop offset="1" stop-color="%s" stop-opacity=".1"/></linearGradient>|} l.haze l.haze l.haze;
    {|<linearGradient id="mv" x2="0" y2="1"><stop offset=".38" stop-color="#fff"/><stop offset=".68" stop-color="#000"/></linearGradient><linearGradient id="mh"><stop offset=".5" stop-color="#000"/><stop offset="1" stop-color="#000" stop-opacity="0"/></linearGradient><mask id="open" maskUnits="userSpaceOnUse" x="0" y="0" width="832" height="250"><rect width="832" height="250" fill="url(#mv)"/><rect width="180" height="250" fill="url(#mh)"/></mask>|};
    water_defs;
    (* everything that lives in the water, drawn once and then rippled strip by strip *)
    pf {|<g id="lake"><use href="#wtr"/><g class="mid" opacity=".42"><use href="#statue" transform="%s"/></g><g opacity=".38">%s</g></g>|}
      (flip 284. 0.36) (motion (pf {|<g transform="%s">%s</g>|} (flip waterline 0.42) boat_img));
    {|</defs>|};
    {|<g clip-path="url(#card)">|};
    {|<use href="#sky"/>|};
    {|<g mask="url(#open)"><use href="#sky" class="cloud"/><use href="#sky" class="cloud b"/></g>|};
    {|<circle class="sun" cx="462" cy="172" r="150" fill="url(#glow)"/>|};
    (match day with
     | Resting -> {|<circle cx="462" cy="168" r="15" fill="#fbf5df"/><path d="M455 162q4-3 7 0t-2 6-6-1ZM466 172q4-2 5 1t-4 3-1-4Z" fill="#dcd7c6"/>|}
     | Sailing -> "");
    {|<rect y="175" width="832" height="70" fill="url(#haze)"/>|};
    {|<circle class="lamp" cx="75.700" cy="12" r="4" fill="#ff5a3c" fill-opacity=".35"/><circle class="lamp" cx="75.700" cy="12" r="1.700" fill="#ff5a3c"/>|};
    (match day with
     | Resting -> pf {|<g fill="#f4f7ff">%s</g>|} stars ^ {|<g transform="translate(-13 -7.600) scale(1.031)"><g class="lantern" fill="#ffd27a"><circle cx="106" cy="231" r="1.500"/><circle cx="117" cy="228" r="1.700"/><circle cx="131" cy="221" r="1.600"/><circle cx="147" cy="226" r="1.500"/><circle cx="164" cy="230" r="1.500"/><circle cx="179" cy="234" r="1.300"/><circle cx="131" cy="221" r="12" fill="url(#lan)"/></g></g>|}
     | Sailing -> pf {|<g class="flock" fill="%s">%s</g>|} l.bird birds);
    water;
    pf {|<g fill="%s">%s</g>|} l.streak (streaks day);
    pf {|<g fill="%s">%s</g>|} l.glint glints;
    {|<g class="mid"><use href="#statue"/><path d="M570 285q29-3.500 58-3t60 3q-30 4.500-60 4t-58-4Z" fill="#fff" fill-opacity=".34"/></g>|};
    (match day with
     | Sailing ->
       cat [
         {|<g class="arrive"><g class="drift"><use href="#wk" class="wake"/><use href="#wk" class="wake b"/></g></g>|};
         {|<g class="arrive"><g class="drift"><ellipse cx="308" cy="294" rx="88" ry="6.500" fill="url(#hull)"/></g></g>|};
         motion (boat_img ^ boat_extra);
         pf {|<g class="arrive"><g class="drift"><use href="#fm" class="foam"/><g fill="#fffaf0">%s</g></g></g>|} drops ]
     | Resting ->
       cat [
         motion (boat_img ^ boat_extra);
         {|<g class="drift"><path class="foam" d="M236 296q34-4 72-2.500t70 1.500q-30 5-70 4.500t-72-3.500Z" fill="#c9d6f5" fill-opacity=".4"/></g>|} ]);
    pf {|<g fill="%s">%s</g>|} l.glow dust;
    pf {|<g class="enter"><image class="branch" href="%s" x="690" y="-9" width="148" height="119"/></g>|} (layer l.branch);
    (let tone = match day with Sailing -> "day" | Resting -> "night" in
     pf {|<defs><symbol id="p0" viewBox="0 0 46 50"><image href="%s" width="46" height="50"/></symbol><symbol id="p1" viewBox="0 0 50 43"><image href="%s" width="50" height="43"/></symbol></defs>%s|}
       (layer ("petal-a-" ^ tone)) (layer ("petal-b-" ^ tone)) petals);
    pf {|<text class="name write" x="106" y="56" fill="%s">Aryan Kori</text>|} l.ink;
    pf {|<text class="line up" x="107" y="80" fill="%s">%s</text>|} l.ink_soft line;
    pf {|<text class="place up c" x="107" y="100" fill="%s" fill-opacity=".85">बड़ा तालाब, भोपाल</text>|} l.ink_soft;
    {|</g></svg>|} ]

let line ~today ~usual =
  let s = if today = 1 then "" else "s" in
  if today = 0 then "No contributions today, resting at anchor"
  else if usual > 0 && today >= 2 * usual then
    pf "%d contribution%s today, %gx my usual day" today s (Float.round (10. *. float today /. float usual) /. 10.)
  else if usual > 0 then pf "%d contribution%s today, my usual is %d" today s usual
  else pf "%d contribution%s today" today s

let () =
  match Sys.argv with
  | [| _; today; usual; out |] ->
    let today = int_of_string today and usual = int_of_string usual in
    if today < 0 || usual < 0 then failwith "counts cannot be negative";
    let day = if today = 0 then Resting else Sailing in
    let svg = scene day ~count:today ~line:(line ~today ~usual) in
    let oc = open_out_bin out in
    output_string oc svg; close_out oc;
    Printf.printf "%s: %d today, usual %d, %d KB\n" out today usual (String.length svg / 1024)
  | _ -> prerr_endline "usage: ocaml lake/lake.ml <today> <usual> <out.svg>"; exit 2
