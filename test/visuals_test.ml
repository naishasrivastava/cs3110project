(* Tests for Visuals' pure logic: shapes, palettes, controls and frame lookup.
   No window is opened. Expected answers come from the spec in visuals.mli
   (resting size when silent, shapes stay on screen, a band only moves its own
   shape), not from the code under test. Whether the animation *looks* right and
   stays in sync with the song is checked by hand (see the report). *)

let failures = ref 0
let checks = ref 0

let check name condition =
  incr checks;
  if condition then Printf.printf "PASS %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

let close a b = abs_float (a -. b) < 1e-9

let rejects f =
  try
    ignore (f ());
    false
  with Invalid_argument _ -> true

let levels bass mid treble : Analysis.band_levels = { bass; mid; treble }

let frame time bass mid treble : Analysis.frame =
  { time; bass; mid; treble; peak_hz = None }

let palettes = [ Visuals.Ocean; Visuals.Sunset; Visuals.Neon ]
let styles = [ Visuals.Circles; Visuals.Bars ]
let bands = [ Visuals.Bass; Visuals.Mid; Visuals.Treble ]

let settings ?(intensity = 1.0) palette style =
  { Visuals.palette; style; intensity }

(* What a shape's size is, whatever its kind: radius for circles, height for
   bars. *)
let size = function
  | Visuals.Circle { r; _ } -> r
  | Visuals.Rect { h; _ } -> h

let sizes s l = List.map size (Visuals.shapes_of_levels s l)

let colors s l =
  List.map
    (function
      | Visuals.Circle { color; _ } | Visuals.Rect { color; _ } -> color)
    (Visuals.shapes_of_levels s l)

let inside = function
  | Visuals.Circle { x; y; r; _ } ->
      r >= 0.
      && x -. r >= 0.
      && x +. r <= float_of_int Visuals.width
      && y -. r >= 0.
      && y +. r <= float_of_int Visuals.height
  | Visuals.Rect { x; y; w; h; _ } ->
      w >= 0. && h >= 0. && x >= 0. && y >= 0.
      && x +. w <= float_of_int Visuals.width
      && y +. h <= float_of_int Visuals.height

let rec pairs = function
  | [] -> []
  | x :: rest -> List.map (fun y -> (x, y)) rest @ pairs rest

let () =
  (* ---- clamp01 ---- *)
  check "clamp01 leaves 0.4 alone" (Visuals.clamp01 0.4 = 0.4);
  check "clamp01 caps 7.3 at 1" (Visuals.clamp01 7.3 = 1.0);
  check "clamp01 raises -2 to 0" (Visuals.clamp01 (-2.0) = 0.0);
  check "clamp01 turns NaN into 0" (Visuals.clamp01 Float.nan = 0.0);
  check "clamp01 keeps the endpoints"
    (Visuals.clamp01 0.0 = 0.0 && Visuals.clamp01 1.0 = 1.0);
  check "clamp01 caps infinity" (Visuals.clamp01 Float.infinity = 1.0);

  (* ---- level_at (array of levels + seconds per frame) ---- *)
  let arr = [| levels 0.1 0. 0.; levels 0.2 0. 0.; levels 0.3 0. 0. |] in
  let spf = 0.5 in
  check "level_at before the start gives the first frame"
    ((Visuals.level_at arr ~seconds_per_frame:spf (-1.0)).bass = 0.1);
  check "level_at in the middle gives the right frame (0.6 s is frame 1)"
    ((Visuals.level_at arr ~seconds_per_frame:spf 0.6).bass = 0.2);
  check
    "level_at exactly on a boundary starts the next frame (1.0 s is frame 2)"
    ((Visuals.level_at arr ~seconds_per_frame:spf 1.0).bass = 0.3);
  check "level_at past the end gives the last frame"
    ((Visuals.level_at arr ~seconds_per_frame:spf 99.0).bass = 0.3);
  check "level_at rejects an empty array"
    (rejects (fun () -> Visuals.level_at [||] ~seconds_per_frame:spf 0.0));

  (* ---- levels_of_frames / levels_at / duration / loop_time ---- *)
  let frames =
    [|
      frame 0.0 0.1 0.2 0.3;
      frame 0.1 0.4 0.5 0.6;
      frame 0.2 0.7 0.8 0.9;
      frame 0.3 1.0 0.0 0.5;
    |]
  in
  let lv = Visuals.levels_of_frames frames in
  check "levels_of_frames keeps one level per frame" (Array.length lv = 4);
  check "levels_of_frames copies the three bands"
    (lv.(1).bass = 0.4 && lv.(1).mid = 0.5 && lv.(1).treble = 0.6);
  check "levels_of_frames of nothing is nothing"
    (Visuals.levels_of_frames [||] = [||]);
  check "levels_at picks the window containing the time (0.15 s is frame 1)"
    ((Visuals.levels_at frames 0.15).bass = 0.4);
  check "levels_at before the start is the first frame"
    ((Visuals.levels_at frames (-5.0)).bass = 0.1);
  check "levels_at past the end is the last frame"
    ((Visuals.levels_at frames 50.0).bass = 1.0);
  check "levels_at an empty track is silent"
    (let l = Visuals.levels_at [||] 1.0 in
     l.bass = 0. && l.mid = 0. && l.treble = 0.);
  check "duration is the last start plus one window (0.3 + 0.1)"
    (close (Visuals.duration frames) 0.4);
  check "duration of nothing is 0" (Visuals.duration [||] = 0.0);
  check "duration of a single frame is one 1024-sample window at 44.1 kHz"
    (close (Visuals.duration [| frame 0.0 0. 0. 0. |]) (1024.0 /. 44100.0));
  check "loop_time leaves times inside the track alone"
    (close (Visuals.loop_time frames 0.25) 0.25);
  check "loop_time wraps past the end (0.45 -> 0.05)"
    (close (Visuals.loop_time frames 0.45) 0.05);
  check "loop_time wraps negative times (-0.1 -> 0.3)"
    (close (Visuals.loop_time frames (-0.1)) 0.3);
  check "loop_time of an empty track is 0" (Visuals.loop_time [||] 3.0 = 0.0);
  check "loop_time of NaN is 0" (Visuals.loop_time frames Float.nan = 0.0);

  (* ---- shapes_of_levels ---- *)
  check "one shape per band, whatever the style"
    (List.for_all
       (fun st ->
         List.length
           (Visuals.shapes_of_levels
              (settings Visuals.Ocean st)
              (levels 0.5 0.5 0.5))
         = 3)
       styles);

  List.iter
    (fun st ->
      let name = Visuals.style_name st in
      let s = settings Visuals.Neon st in
      let rest = sizes s (levels 0. 0. 0.) in
      check
        (name
       ^ ": silence gives all three shapes the same resting size, above zero")
        (match rest with
        | [ a; b; c ] -> a = b && b = c && a > 0.
        | _ -> false);
      check
        (name ^ ": louder bass gives a bigger bass shape (monotonic)")
        (let sz b = List.nth (sizes s (levels b 0.3 0.3)) 0 in
         sz 0.0 < sz 0.25 && sz 0.25 < sz 0.5 && sz 0.5 < sz 1.0);
      check
        (name ^ ": louder mid gives a bigger mid shape")
        (let sz m = List.nth (sizes s (levels 0.3 m 0.3)) 1 in
         sz 0.0 < sz 0.5 && sz 0.5 < sz 1.0);
      check
        (name ^ ": louder treble gives a bigger treble shape")
        (let sz t = List.nth (sizes s (levels 0.3 0.3 t)) 2 in
         sz 0.0 < sz 0.5 && sz 0.5 < sz 1.0);
      check
        (name ^ ": a bass-only sound moves only the bass shape")
        (match (sizes s (levels 1. 0. 0.), rest) with
        | [ b; m; t ], [ rb; rm; rt ] -> b > rb && m = rm && t = rt
        | _ -> false);
      check
        (name ^ ": a treble-only sound moves only the treble shape")
        (match (sizes s (levels 0. 0. 1.), rest) with
        | [ b; m; t ], [ rb; rm; rt ] -> b = rb && m = rm && t > rt
        | _ -> false);
      check
        (name ^ ": intensity 0 keeps every shape at rest, even for a loud sound")
        (sizes (settings ~intensity:0.0 Visuals.Neon st) (levels 1. 1. 1.)
        = rest);
      check
        (name ^ ": intensity 0.5 moves a shape half as far as intensity 1")
        (match
           ( sizes (settings ~intensity:1.0 Visuals.Neon st) (levels 1. 0. 0.),
             sizes (settings ~intensity:0.5 Visuals.Neon st) (levels 1. 0. 0.),
             rest )
         with
        | b1 :: _, b5 :: _, rb :: _ -> close (b5 -. rb) ((b1 -. rb) /. 2.)
        | _ -> false);
      check
        (name ^ ": intensity above 1 acts like 1, below 0 like 0")
        (let l = levels 0.8 0.6 0.4 in
         sizes (settings ~intensity:7.0 Visuals.Neon st) l
         = sizes (settings ~intensity:1.0 Visuals.Neon st) l
         && sizes (settings ~intensity:(-3.0) Visuals.Neon st) l = rest);
      check
        (name ^ ": NaN intensity or NaN levels act like silence")
        (sizes (settings ~intensity:Float.nan Visuals.Neon st) (levels 1. 1. 1.)
         = rest
        && sizes s (levels Float.nan Float.nan Float.nan) = rest);
      check
        (name ^ ": levels above 1 are treated as 1 (raw levels are safe)")
        (sizes s (levels 500. 500. 500.) = sizes s (levels 1. 1. 1.)))
    styles;

  check "shapes are listed bass, mid, treble: left to right"
    (List.for_all
       (fun st ->
         let xs =
           List.map
             (function
               | Visuals.Circle { x; _ } -> x
               | Visuals.Rect { x; w; _ } -> x +. (w /. 2.))
             (Visuals.shapes_of_levels
                (settings Visuals.Ocean st)
                (levels 0.5 0.5 0.5))
         in
         match xs with
         | [ a; b; c ] -> a < b && b < c
         | _ -> false)
       styles);
  check "bars stand on the same floor at any level"
    (let bottoms l =
       List.map
         (function
           | Visuals.Rect { y; h; _ } -> y +. h
           | Visuals.Circle _ -> nan)
         (Visuals.shapes_of_levels (settings Visuals.Ocean Visuals.Bars) l)
     in
     match (bottoms (levels 0. 0. 0.), bottoms (levels 1. 0.4 0.7)) with
     | [ a; b; c ], [ d; e; f ] -> a = b && b = c && c = d && d = e && e = f
     | _ -> false);

  (* shapes stay inside the window for every palette, style, extreme level and
     intensity *)
  let extremes = [ 0.0; 0.3; 1.0; 2.0; 1e9; -1.0; Float.nan; Float.infinity ] in
  check
    "every shape stays inside the window, even for absurd levels and \
     intensities"
    (List.for_all
       (fun p ->
         List.for_all
           (fun st ->
             List.for_all
               (fun i ->
                 List.for_all
                   (fun b ->
                     List.for_all
                       (fun m ->
                         List.for_all
                           (fun t ->
                             List.for_all inside
                               (Visuals.shapes_of_levels
                                  (settings ~intensity:i p st)
                                  (levels b m t)))
                           extremes)
                       extremes)
                   extremes)
               [ 0.0; 0.5; 1.0; 3.0; Float.nan ])
           styles)
       palettes);

  (* ---- palettes ---- *)
  check
    "within a palette the three band colors and the background are all \
     different"
    (List.for_all
       (fun p ->
         let all =
           Visuals.background p :: List.map (Visuals.band_color p) bands
         in
         List.for_all (fun (a, b) -> a <> b) (pairs all))
       palettes);
  check "each palette uses different band colors from the others"
    (List.for_all
       (fun (p, q) ->
         List.for_all
           (fun b -> Visuals.band_color p b <> Visuals.band_color q b)
           bands)
       (pairs palettes));
  check "different palettes have different backgrounds"
    (List.for_all
       (fun (p, q) -> Visuals.background p <> Visuals.background q)
       (pairs palettes));
  check "all colors are valid RGB (0 to 255)"
    (let ok (r, g, b) =
       List.for_all (fun v -> v >= 0 && v <= 255) [ r; g; b ]
     in
     List.for_all
       (fun p ->
         ok (Visuals.background p)
         && List.for_all (fun b -> ok (Visuals.band_color p b)) bands)
       palettes);
  check "shapes are drawn in their palette's band colors"
    (List.for_all
       (fun p ->
         List.for_all
           (fun st ->
             colors (settings p st) (levels 0.2 0.4 0.6)
             = List.map (Visuals.band_color p) bands)
           styles)
       palettes);
  check "switching palette changes the colors but not the sizes"
    (let l = levels 0.2 0.4 0.6 in
     sizes (settings Visuals.Ocean Visuals.Circles) l
     = sizes (settings Visuals.Neon Visuals.Circles) l
     && colors (settings Visuals.Ocean Visuals.Circles) l
        <> colors (settings Visuals.Neon Visuals.Circles) l);

  (* ---- controls ---- *)
  check
    "next_palette visits every palette and returns to the start after three \
     presses"
    (let p = Visuals.Ocean in
     let seen =
       [
         p;
         Visuals.next_palette p;
         Visuals.next_palette (Visuals.next_palette p);
       ]
     in
     List.length (List.sort_uniq compare seen) = 3
     && Visuals.next_palette (List.nth seen 2) = p);
  check "next_style alternates between the two styles"
    (Visuals.next_style Visuals.Circles = Visuals.Bars
    && Visuals.next_style Visuals.Bars = Visuals.Circles);
  check "adjust_intensity adds the step"
    (close
       (Visuals.adjust_intensity
          (settings ~intensity:0.5 Visuals.Ocean Visuals.Circles)
          0.1)
         .intensity
       0.6);
  check "adjust_intensity stops at 1 and at 0"
    ((Visuals.adjust_intensity
        (settings ~intensity:0.95 Visuals.Ocean Visuals.Circles)
        0.1)
       .intensity = 1.0
    && (Visuals.adjust_intensity
          (settings ~intensity:0.05 Visuals.Ocean Visuals.Circles)
          (-0.1))
         .intensity = 0.0);
  check "adjust_intensity does not drift over ten 0.1 steps"
    (let s = ref (settings ~intensity:0.0 Visuals.Ocean Visuals.Circles) in
     for _ = 1 to 10 do
       s := Visuals.adjust_intensity !s 0.1
     done;
     !s.intensity = 1.0);
  check "adjust_intensity keeps palette and style"
    (let s =
       Visuals.adjust_intensity (settings Visuals.Sunset Visuals.Bars) (-0.3)
     in
     s.palette = Visuals.Sunset && s.style = Visuals.Bars);
  check "default settings are valid"
    (Visuals.default_settings.intensity >= 0.0
    && Visuals.default_settings.intensity <= 1.0);

  (* ---- names (used by the command line and the on-screen text) ---- *)
  check "palette names round-trip, ignoring case"
    (List.for_all
       (fun p ->
         Visuals.palette_of_string (Visuals.palette_name p) = Some p
         && Visuals.palette_of_string
              (String.uppercase_ascii (Visuals.palette_name p))
            = Some p)
       palettes);
  check "style names round-trip, ignoring case"
    (List.for_all
       (fun s ->
         Visuals.style_of_string (Visuals.style_name s) = Some s
         && Visuals.style_of_string
              (String.lowercase_ascii (Visuals.style_name s))
            = Some s)
       styles);
  check "unknown palette and style names give None"
    (Visuals.palette_of_string "plaid" = None
    && Visuals.style_of_string "" = None);

  (* ---- fitting the window (fullscreen) ---- *)
  let lay w h = Visuals.layout ~width:w ~height:h in
  let close3 (a, b, c) (x, y, z) = close a x && close b y && close c z in
  check "layout at the scene's own size changes nothing"
    (close3 (lay 800 600) (1., 0., 0.));
  check "layout in a window twice as big doubles the scale"
    (close3 (lay 1600 1200) (2., 0., 0.));
  check
    "layout in a wide 1920x1080 window is limited by the height and centered \
     sideways"
    (close3 (lay 1920 1080) (1.8, 240., 0.));
  check
    "layout in a tall 600x1000 window is limited by the width and centered \
     downward"
    (close3 (lay 600 1000) (0.75, 0., 275.));
  check
    "layout treats a zero or negative window size as 1 (scale stays positive)"
    (let s0, _, _ = lay 0 0 and s1, _, _ = lay (-5) 300 in
     s0 > 0. && s1 > 0.);

  let scene s = Visuals.shapes_of_levels s (levels 0.8 0.5 0.2) in
  List.iter
    (fun st ->
      let name = Visuals.style_name st in
      let sh = scene (settings Visuals.Neon st) in
      check
        (name ^ ": fit at the scene's own size leaves the shapes unchanged")
        (Visuals.fit ~width:Visuals.width ~height:Visuals.height sh = sh);
      check
        (name ^ ": fit keeps the number, order and colors of the shapes")
        (let f = Visuals.fit ~width:1920 ~height:1080 sh in
         List.length f = List.length sh
         && List.map
              (function
                | Visuals.Circle { color; _ } | Visuals.Rect { color; _ } ->
                    color)
              f
            = List.map
                (function
                  | Visuals.Circle { color; _ } | Visuals.Rect { color; _ } ->
                      color)
                sh);
      check
        (name ^ ": fit in a window twice as big doubles every position and size")
        (List.for_all2
           (fun a b ->
             match (a, b) with
             | Visuals.Circle a, Visuals.Circle b ->
                 close b.x (2. *. a.x)
                 && close b.y (2. *. a.y)
                 && close b.r (2. *. a.r)
             | Visuals.Rect a, Visuals.Rect b ->
                 close b.x (2. *. a.x)
                 && close b.y (2. *. a.y)
                 && close b.w (2. *. a.w)
                 && close b.h (2. *. a.h)
             | _ -> false)
           sh
           (Visuals.fit ~width:1600 ~height:1200 sh));
      check
        (name
       ^ ": fit keeps shapes the same shape (same scale in both directions)")
        (let f = Visuals.fit ~width:1920 ~height:1080 sh in
         List.for_all2
           (fun a b ->
             match (a, b) with
             | Visuals.Circle a, Visuals.Circle b -> close (b.r /. a.r) 1.8
             | Visuals.Rect a, Visuals.Rect b ->
                 close (b.w /. a.w) 1.8 && close (b.h /. a.h) 1.8
             | _ -> false)
           sh f))
    styles;
  check "fit of no shapes is no shapes"
    (Visuals.fit ~width:1920 ~height:1080 [] = []);
  check "the middle of the scene lands in the middle of any window"
    (List.for_all
       (fun (w, h) ->
         match
           Visuals.fit ~width:w ~height:h
             (Visuals.shapes_of_levels
                (settings Visuals.Ocean Visuals.Circles)
                (levels 0. 0. 0.))
         with
         | [ _; Visuals.Circle { x; y; _ }; _ ] ->
             close x (float_of_int w /. 2.) && close y (float_of_int h /. 2.)
         | _ -> false)
       [
         (800, 600);
         (1920, 1080);
         (2560, 1440);
         (600, 1000);
         (1280, 800);
         (3840, 2160);
       ]);
  check
    "fitted shapes stay inside windows of every size and shape, loud or silent"
    (List.for_all
       (fun (w, h) ->
         (* a size below 1 counts as 1, as layout documents *)
         let fw = float_of_int (max 1 w) and fh = float_of_int (max 1 h) in
         List.for_all
           (fun st ->
             List.for_all
               (fun l ->
                 List.for_all
                   (function
                     | Visuals.Circle { x; y; r; _ } ->
                         x -. r >= 0.
                         && x +. r <= fw
                         && y -. r >= 0.
                         && y +. r <= fh
                     | Visuals.Rect { x; y; w = rw; h = rh; _ } ->
                         x >= 0. && y >= 0. && x +. rw <= fw && y +. rh <= fh)
                   (Visuals.fit ~width:w ~height:h
                      (Visuals.shapes_of_levels (settings Visuals.Neon st) l)))
               [ levels 0. 0. 0.; levels 1. 1. 1.; levels 1. 0. 0.5 ])
           styles)
       [
         (1, 1);
         (100, 50);
         (800, 600);
         (1280, 720);
         (1920, 1080);
         (3840, 2160);
         (600, 1000);
         (5000, 100);
         (100, 5000);
         (0, 0);
       ]);

  (* ---- run refuses to start with nothing to show ---- *)
  check "run rejects an empty track (before any window opens)"
    (rejects (fun () -> Visuals.run Visuals.default_settings [||]));

  Printf.printf "%d checks, %d failures\n" !checks !failures;
  exit (if !failures = 0 then 0 else 1)
