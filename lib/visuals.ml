type palette =
  | Ocean
  | Sunset
  | Neon

type style =
  | Circles
  | Bars

type settings = {
  palette : palette;
  style : style;
  intensity : float;
}

type band =
  | Bass
  | Mid
  | Treble

type shape =
  | Circle of {
      x : float;
      y : float;
      r : float;
      color : int * int * int;
    }
  | Rect of {
      x : float;
      y : float;
      w : float;
      h : float;
      color : int * int * int;
    }

let width = 800
let height = 600
let default_settings = { palette = Ocean; style = Circles; intensity = 1.0 }

(* ---------- numbers ---------- *)

let clamp01 x =
  if Float.is_nan x then 0. else if x < 0. then 0. else if x > 1. then 1. else x

(* ---------- palettes, styles, settings ---------- *)

let band_color palette band =
  match (palette, band) with
  | Ocean, Bass -> (20, 90, 200)
  | Ocean, Mid -> (0, 180, 200)
  | Ocean, Treble -> (170, 235, 255)
  | Sunset, Bass -> (200, 40, 60)
  | Sunset, Mid -> (255, 130, 40)
  | Sunset, Treble -> (255, 220, 120)
  | Neon, Bass -> (255, 40, 200)
  | Neon, Mid -> (40, 255, 160)
  | Neon, Treble -> (255, 240, 40)

let background = function
  | Ocean -> (5, 15, 40)
  | Sunset -> (30, 10, 30)
  | Neon -> (10, 10, 15)

let palette_name = function
  | Ocean -> "Ocean"
  | Sunset -> "Sunset"
  | Neon -> "Neon"

let style_name = function
  | Circles -> "Circles"
  | Bars -> "Bars"

let palette_of_string s =
  match String.lowercase_ascii s with
  | "ocean" -> Some Ocean
  | "sunset" -> Some Sunset
  | "neon" -> Some Neon
  | _ -> None

let style_of_string s =
  match String.lowercase_ascii s with
  | "circles" -> Some Circles
  | "bars" -> Some Bars
  | _ -> None

let next_palette = function
  | Ocean -> Sunset
  | Sunset -> Neon
  | Neon -> Ocean

let next_style = function
  | Circles -> Bars
  | Bars -> Circles

let adjust_intensity s delta =
  let v = clamp01 (clamp01 s.intensity +. delta) in
  { s with intensity = Float.round (v *. 100.) /. 100. }

(* ---------- choosing the frame ---------- *)

let levels_of_frame (f : Analysis.frame) : Analysis.band_levels =
  {
    Analysis.bass = f.Analysis.bass;
    mid = f.Analysis.mid;
    treble = f.Analysis.treble;
  }

let levels_of_frames frames = Array.map levels_of_frame frames

let level_at frames ~seconds_per_frame t =
  let n = Array.length frames in
  if n = 0 then invalid_arg "Visuals.level_at: no frames"
  else
    let i = int_of_float (t /. seconds_per_frame) in
    frames.(max 0 (min (n - 1) i))

let silent : Analysis.band_levels =
  { Analysis.bass = 0.; mid = 0.; treble = 0. }

let levels_at frames t =
  match Track.frame_at frames t with
  | None -> silent
  | Some f -> levels_of_frame f

(* Seconds covered by one window, read off the timestamps (44.1 kHz if there is
   only one frame to go by). *)
let window_seconds frames =
  if Array.length frames >= 2 then
    frames.(1).Analysis.time -. frames.(0).Analysis.time
  else float_of_int Track.window_size /. 44100.0

let duration frames =
  let n = Array.length frames in
  if n = 0 then 0.0 else frames.(n - 1).Analysis.time +. window_seconds frames

let loop_time frames t =
  let d = duration frames in
  if d <= 0.0 || Float.is_nan t then 0.0
  else
    let r = Float.rem t d in
    if r < 0.0 then r +. d else r

(* ---------- shapes (pure) ---------- *)

let center_x = function
  | Bass -> 160.
  | Mid -> 400.
  | Treble -> 640.

let center_y = 300.
let rest_radius = 20.
let extra_radius = 100.
let bar_width = 140.
let floor_y = 520.
let rest_bar = 10.
let extra_bar = 440.

let shapes_of_levels s (l : Analysis.band_levels) =
  let reach = clamp01 s.intensity in
  List.map
    (fun (band, level) ->
      let k = clamp01 level *. reach in
      let color = band_color s.palette band in
      match s.style with
      | Circles ->
          Circle
            {
              x = center_x band;
              y = center_y;
              r = rest_radius +. (extra_radius *. k);
              color;
            }
      | Bars ->
          let h = rest_bar +. (extra_bar *. k) in
          Rect
            {
              x = center_x band -. (bar_width /. 2.);
              y = floor_y -. h;
              w = bar_width;
              h;
              color;
            })
    [ (Bass, l.bass); (Mid, l.mid); (Treble, l.treble) ]

(* ---------- fitting the window (pure) ---------- *)

let layout ~width:w ~height:h =
  let w = float_of_int (max 1 w) and h = float_of_int (max 1 h) in
  let sw = float_of_int width and sh = float_of_int height in
  let scale = Float.min (w /. sw) (h /. sh) in
  (scale, (w -. (sw *. scale)) /. 2., (h -. (sh *. scale)) /. 2.)

let fit ~width:w ~height:h shapes =
  let scale, dx, dy = layout ~width:w ~height:h in
  List.map
    (function
      | Circle c ->
          Circle
            {
              x = dx +. (c.x *. scale);
              y = dy +. (c.y *. scale);
              r = c.r *. scale;
              color = c.color;
            }
      | Rect r ->
          Rect
            {
              x = dx +. (r.x *. scale);
              y = dy +. (r.y *. scale);
              w = r.w *. scale;
              h = r.h *. scale;
              color = r.color;
            })
    shapes

(* ---------- window loop ---------- *)

type key =
  | Palette_key
  | Style_key
  | Louder_key
  | Quieter_key
  | Pause_key
  | Fullscreen_key

type music = {
  pause : unit -> unit;
  resume : unit -> unit;
  update : unit -> unit;
  is_playing : unit -> bool;
  time_played : unit -> float;
  stop : unit -> unit;
}

type backend = {
  open_window : unit -> unit;
  window_should_close : unit -> bool;
  key_pressed : key -> bool;
  toggle_fullscreen : unit -> unit;
  screen_size : unit -> int * int;
  frame_time : unit -> float;
  load_music : string -> music;
  begin_drawing : unit -> unit;
  clear_background : int * int * int -> unit;
  draw_shape : shape -> unit;
  draw_text :
    string -> x:int -> y:int -> size:int -> color:int * int * int -> unit;
  end_drawing : unit -> unit;
  close_window : unit -> unit;
}

let status_text s ~paused =
  Printf.sprintf "%s | %s | Intensity %.1f%s" (palette_name s.palette)
    (style_name s.style) (clamp01 s.intensity)
    (if paused then " | paused" else "")

let keys_text =
  "[P] palette  [S] style  [Up/Down] intensity  [Space] pause  [F] fullscreen  \
   [Esc] quit"

let run_with be ?audio settings frames =
  if Array.length frames = 0 then invalid_arg "Visuals.run: no frames";
  be.open_window ();
  let music = Option.map be.load_music audio in
  let settings = ref settings and paused = ref false and clock = ref 0.0 in
  while not (be.window_should_close ()) do
    (* controls *)
    let cur = !settings in
    if be.key_pressed Palette_key then
      settings := { cur with palette = next_palette cur.palette };
    if be.key_pressed Style_key then
      settings := { cur with style = next_style cur.style };
    if be.key_pressed Louder_key then settings := adjust_intensity !settings 0.1;
    if be.key_pressed Quieter_key then
      settings := adjust_intensity !settings (-0.1);
    if be.key_pressed Fullscreen_key then be.toggle_fullscreen ();
    if be.key_pressed Pause_key then begin
      paused := not !paused;
      match music with
      | Some m -> if !paused then m.pause () else m.resume ()
      | None -> ()
    end;
    (* the clock follows the song while it plays, and the wall clock
       otherwise *)
    (match music with
    | Some m -> m.update ()
    | None -> ());
    let dt = be.frame_time () in
    (match music with
    | Some m when m.is_playing () -> clock := m.time_played ()
    | _ -> if not !paused then clock := !clock +. dt);
    let levels = levels_at frames (loop_time frames !clock) in
    let cur = !settings in
    (* refit to the current window size every frame, so fullscreen just works *)
    let w, h = be.screen_size () in
    let scale, dx, dy = layout ~width:w ~height:h in
    let size = max 10 (int_of_float (16. *. scale)) in
    let text_at x y =
      (int_of_float (dx +. (x *. scale)), int_of_float (dy +. (y *. scale)))
    in
    let sx, sy = text_at 10. (float_of_int (height - 52)) in
    let kx, ky = text_at 10. (float_of_int (height - 28)) in
    be.begin_drawing ();
    be.clear_background (background cur.palette);
    List.iter be.draw_shape
      (fit ~width:w ~height:h (shapes_of_levels cur levels));
    be.draw_text
      (status_text cur ~paused:!paused)
      ~x:sx ~y:sy ~size ~color:(220, 220, 220);
    be.draw_text keys_text ~x:kx ~y:ky ~size ~color:(150, 150, 150);
    be.end_drawing ()
  done;
  (match music with
  | Some m -> m.stop ()
  | None -> ());
  be.close_window ()

(* ---------- raylib glue: the only code that needs a real window ---------- *)

let rgba (r, g, b) = Raylib.Color.create r g b 255

let raylib_key = function
  | Palette_key -> Raylib.Key.P
  | Style_key -> Raylib.Key.S
  | Louder_key -> Raylib.Key.Up
  | Quieter_key -> Raylib.Key.Down
  | Pause_key -> Raylib.Key.Space
  | Fullscreen_key -> Raylib.Key.F

let raylib_music path =
  Raylib.init_audio_device ();
  let m = Raylib.load_music_stream path in
  Raylib.play_music_stream m;
  {
    pause = (fun () -> Raylib.pause_music_stream m);
    resume = (fun () -> Raylib.resume_music_stream m);
    update = (fun () -> Raylib.update_music_stream m);
    is_playing = (fun () -> Raylib.is_music_stream_playing m);
    time_played = (fun () -> Raylib.get_music_time_played m);
    stop =
      (fun () ->
        Raylib.unload_music_stream m;
        Raylib.close_audio_device ());
  }

let raylib_backend =
  {
    open_window =
      (fun () ->
        Raylib.init_window width height "Soundscape";
        Raylib.set_target_fps 60);
    window_should_close = Raylib.window_should_close;
    key_pressed = (fun k -> Raylib.is_key_pressed (raylib_key k));
    toggle_fullscreen = Raylib.toggle_fullscreen;
    screen_size =
      (fun () -> (Raylib.get_screen_width (), Raylib.get_screen_height ()));
    frame_time = Raylib.get_frame_time;
    load_music = raylib_music;
    begin_drawing = Raylib.begin_drawing;
    clear_background = (fun c -> Raylib.clear_background (rgba c));
    draw_shape =
      (function
      | Circle { x; y; r; color } ->
          Raylib.draw_circle (int_of_float x) (int_of_float y) r (rgba color)
      | Rect { x; y; w; h; color } ->
          Raylib.draw_rectangle (int_of_float x) (int_of_float y)
            (int_of_float w) (int_of_float h) (rgba color));
    draw_text =
      (fun s ~x ~y ~size ~color -> Raylib.draw_text s x y size (rgba color));
    end_drawing = Raylib.end_drawing;
    close_window = Raylib.close_window;
  }

let run ?audio settings frames = run_with raylib_backend ?audio settings frames
