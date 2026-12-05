(** Song features for recommendation, built from raw Analysis frames. *)

type features = {
  bass : float;
  mid : float;
  treble : float;
}
(** Relative proportions of the song's mean bass, mid, and treble magnitudes.
    Each coordinate is in [0, 1]. Nonzero vectors sum to 1, up to floating-point
    rounding; empty or silent input produces the all-zero vector. These are
    proportions of Analysis's current average magnitudes, not band energies. *)

val summarize : Analysis.frame array -> features
(** [summarize frames] averages each band's raw levels across the frames,
    then divides those three means by their sum. Equivalently, each coordinate
    is the band's sum across all frames divided by the sum of all band levels.
    Normalize after averaging, rather than averaging per-frame proportions,
    so louder windows contribute more. A common positive scaling of all levels
    leaves the result unchanged, up to rounding.

    Every frame has equal weight, including a final zero-padded window.
    Timestamps and peak frequencies do not contribute. The input is unchanged.
    Use frames from {!Track.raw}, before display smoothing.
    Raises [Invalid_argument] if any band level is negative, infinite, or NaN. *)

val of_audio : Audio.t -> features
(** Analyze [audio] with {!Track.raw}, which runs FFT and Analysis, then
    summarize the raw frames. Empty and silent audio produce zero features. *)

val of_file : string -> (features, Audio.error) result
(** Load a file with {!Audio.load} and extract its features with {!of_audio}.
    Loading errors are returned unchanged. Supported WAV files do not need
    FFmpeg; compressed formats use Audio's existing FFmpeg conversion. *)

type song = {
  id : string;
  title : string;
  creator : string;
  file : string;
  features : features;
}
(** A library entry with its metadata and precomputed feature vector. *)

type recommendation = {
  song : song;
  distance : float;
}
(** A library song and its Euclidean distance from the query. Smaller is closer;
    the distance is not a similarity percentage. *)

val distance : features -> features -> float
(** [distance a b] is
    [sqrt((a.bass-b.bass)^2 + (a.mid-b.mid)^2 + (a.treble-b.treble)^2)].
    Identical vectors have distance zero. Finite coordinates outside [0, 1]
    are also accepted, without renormalizing either vector.
    Raises [Invalid_argument] if either vector contains NaN or infinity. *)

val recommend : ?limit:int -> features -> song list -> recommendation list
(** Compare the query against every library entry and return up to [limit]
    matches in ascending distance order. [limit] defaults to 3. Ties preserve
    library order. Empty libraries and [limit = 0] return an empty list;
    larger limits return all available songs. The library is not modified.
    A song is included even when the input is that same song.
    Raises [Invalid_argument] for a negative limit or nonfinite coordinates. *)

type library_error =
  | Manifest_error of string
  | Song_error of string * Audio.error

val library_error_to_string : library_error -> string
(** A readable manifest or audio-loading error, including the affected path. *)

val load_library : string -> (song list, library_error) result
(** Read a CSV manifest and compute each song's features with {!of_file}, once
    per call. The header must contain [id], [title], [creator], and [file], in
    any order; extra columns are ignored. Required values must be nonempty,
    song IDs must be unique, and nonblank rows must match the header's width.
    CSV quoting is supported; blank rows are ignored. A header with no entries
    produces an empty library.

    Relative audio paths are resolved from the working directory, matching
    the bundled manifest's project-root-relative paths. Run from the project
    root when using [samples/library/manifest.csv]. Audio errors stop loading
    and identify the affected file; entries are not silently skipped. *)
