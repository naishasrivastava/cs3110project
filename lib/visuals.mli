(** Soundscape visuals.

    Everything that decides {e what} to draw is pure and can be tested without a
    window: {!shapes_of_levels}, the palettes, the settings controls and the
    time lookup. Only {!run} touches raylib (window, keyboard, sound).

    One shape per band is drawn, left to right: bass, mid, treble. *)

type palette =
  | Ocean
  | Sunset
  | Neon

type style =
  | Circles  (** three orbs whose radius follows the band levels *)
  | Bars  (** three bars standing on a floor whose height follows the levels *)

type settings = {
  palette : palette;
  style : style;
  intensity : float;
}
(** [intensity] is how strongly the shapes react to the music: [0.] keeps every
    shape at its resting size, [1.] uses the full range. Values outside [[0, 1]]
    (and NaN) are clamped by every function here. *)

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
      (** Window pixels with the origin at the top left and [y] growing
          downward. Colors are RGB, each 0 to 255. [Rect] is anchored by its
          top-left corner. *)

val width : int
(** Width in pixels (800) of the scene {!shapes_of_levels} draws in. Every shape
    from it lies inside [0, width] x [0, height]. {!fit} maps that scene onto a
    window of any other size. *)

val height : int
(** Height in pixels (600) of the scene. *)

val default_settings : settings
(** [Ocean], [Circles], intensity [1.0]. *)

(** {1 Numbers} *)

val clamp01 : float -> float
(** [clamp01 x] is [x] limited to [0., 1.]; NaN becomes [0.]. *)

(** {1 Palettes, styles and settings} *)

val band_color : palette -> band -> int * int * int
(** The RGB color a palette gives to a band. The three colors of one palette are
    different from each other and from {!background}. *)

val background : palette -> int * int * int
(** The RGB clear color for a palette. *)

val palette_name : palette -> string
(** ["Ocean"], ["Sunset"] or ["Neon"]. *)

val style_name : style -> string
(** ["Circles"] or ["Bars"]. *)

val palette_of_string : string -> palette option
(** Inverse of {!palette_name}, ignoring case. [None] for anything else. *)

val style_of_string : string -> style option
(** Inverse of {!style_name}, ignoring case. [None] for anything else. *)

val next_palette : palette -> palette
(** Cycles Ocean, Sunset, Neon, Ocean, ... (bound to the [P] key). *)

val next_style : style -> style
(** Cycles Circles, Bars, Circles, ... (bound to the [S] key). *)

val adjust_intensity : settings -> float -> settings
(** [adjust_intensity s delta] is [s] with [delta] added to its intensity, kept
    within [[0, 1]] and rounded to two decimals so repeated 0.1 steps do not
    drift. *)

(** {1 Choosing the frame to show} *)

val levels_of_frames : Analysis.frame array -> Analysis.band_levels array
(** Drop the timestamps from [Track]'s frames, giving what {!level_at} takes. *)

val level_at :
  Analysis.band_levels array ->
  seconds_per_frame:float ->
  float ->
  Analysis.band_levels
(** [level_at frames ~seconds_per_frame t] is the frame playing at time [t].
    Times before the start or past the end give the first or last frame. Raises
    [Invalid_argument] if [frames] is empty. *)

val levels_at : Analysis.frame array -> float -> Analysis.band_levels
(** [levels_at frames t] is the band levels of the window containing time [t]
    seconds (via {!Track.frame_at}). Silent levels (all [0.]) when [frames] is
    empty. *)

val duration : Analysis.frame array -> float
(** Length of the track in seconds: the start of the last frame plus one window.
    [0.] for an empty array. *)

val loop_time : Analysis.frame array -> float -> float
(** [loop_time frames t] wraps [t] into [\[0, duration frames)] so the animation
    repeats. [0.] for an empty array or a NaN [t]. *)

(** {1 Drawing} *)

val shapes_of_levels : settings -> Analysis.band_levels -> shape list
(** What to draw for one frame, in the order bass, mid, treble. Pure: no drawing
    happens here. Levels are clamped, so any float is safe, and the result
    always lies inside the window. With silence, or intensity [0.], every shape
    has its resting size. A louder band only changes its own shape. *)

(** {1 Fitting the window} *)

val layout : width:int -> height:int -> float * float * float
(** [layout ~width ~height] is [(scale, dx, dy)]: how to fit the [width] x
    [height] scene into a window of the given size. [scale] is the largest
    uniform factor that fits, so circles stay round, and [(dx, dy)] centers the
    scene. Window sizes below 1 count as 1. *)

val fit : width:int -> height:int -> shape list -> shape list
(** [fit ~width ~height shapes] moves and scales [shapes] from the scene onto a
    window of the given size using {!layout}. Order and colors are kept, and
    shapes from {!shapes_of_levels} still lie inside the window. *)

val run : ?audio:string -> settings -> Analysis.frame array -> unit
(** [run ?audio settings frames] opens a window and animates [frames] until it
    is closed (Esc or the close button). If [audio] is a path, the song is
    played with raylib and the animation follows its playback position; without
    it, or if the file cannot be played, a wall clock is used. The animation
    loops. Keys: [P] next palette, [S] next style, [Up] and [Down] intensity,
    [Space] pause, [F] fullscreen. The drawing is refitted to the window size
    every frame, so it follows a change to or from fullscreen. Raises
    [Invalid_argument] if [frames] is empty. *)
