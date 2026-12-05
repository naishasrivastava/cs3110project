(** Average raw FFT magnitudes for one audio window. *)
type band_levels = {
  bass : float; (** Frequencies satisfying [20 <= f < 250] Hz. *)
  mid : float; (** Frequencies satisfying [250 <= f < 4000] Hz. *)
  treble : float; (** Frequencies satisfying [4000 <= f < 16000] Hz. *)
}

(** Band levels and peak frequency with the window's start time, in seconds. *)
type frame = {
  time : float;
  bass : float;
  mid : float;
  treble : float;
  peak_hz : float option; (** Strongest positive-frequency bin in Hz; see {!peak_frequency}. *)
}

val window_size : int
(** 1024 samples per FFT window, producing 1024 complex bins. *)

val frequency_of_bin : sample_rate:int -> fft_size:int -> int -> float
(** [frequency_of_bin ~sample_rate ~fft_size bin] is
    [bin * sample_rate / fft_size] in Hz. For mirrored negative-frequency bins,
    this is the unwrapped frequency rather than a signed frequency.
    Raises [Invalid_argument] if either size or rate is nonpositive, or [bin]
    does not satisfy [0 <= bin < fft_size]. *)

val magnitude : Complex.t -> float
(** The complex magnitude, with no amplitude scaling. *)

val peak_frequency : sample_rate:int -> Complex.t array -> float option
(** Frequency of the largest-magnitude bin in a full, unshifted 1024-bin FFT
    of real audio. Search bins 1 through 512, including Nyquist and excluding
    DC and mirrored negative frequencies. The search is not limited to the
    bass/mid/treble ranges. Ties choose the lowest frequency; returns [None]
    when every searched bin has zero magnitude, including silence or DC-only
    input. Resolution is [sample_rate / 1024] Hz, without interpolation.
    This measures the strongest frequency component, not necessarily a note's
    fundamental frequency.
    Raises [Invalid_argument] for a nonpositive sample rate or an array length
    other than 1024. *)

val analyze : sample_rate:int -> Complex.t array -> band_levels
(** Analyze one full, unshifted 1024-bin FFT of real audio. The sample rate
    comes from Audio. Bin 0 (DC) and mirrored negative-frequency bins are
    excluded. Nyquist is included if it lies in a band. All bins in a band,
    including zero-valued bins, contribute to its average magnitude.
    A band with no bins has level [0.0]. No window function or FFT amplitude
    normalization is applied.
    Raises [Invalid_argument] if [sample_rate <= 0] or the array length is
    not 1024. *)

val frame_of_spectrum :
  sample_rate:int -> time:float -> Complex.t array -> frame
(** [frame_of_spectrum ~sample_rate ~time spectrum] combines the window's start
    time in seconds, raw levels from {!analyze}, and {!peak_frequency}.
    Has the same input requirements and exceptions as {!analyze}. *)

val analyze_track : sample_rate:int -> Complex.t array list -> frame array
(** Analyze a chronological list of consecutive, non-overlapping windows.
    Frame [i] starts at [i * 1024 / sample_rate] seconds. Returns raw frames
    in the same order; an empty list produces an empty array.
    Raises [Invalid_argument] for a nonpositive sample rate or any window
    whose FFT array length is not 1024. *)

val normalize : frame array -> frame array
(** Return a new array with all band levels divided by the single largest
    level across all frames and bands. For raw analysis levels, the results
    lie in [0, 1] and preserve relative levels between bands. Empty and silent
    tracks are supported. Timestamps, peak frequencies, and the input array
    are unchanged.
    This is optional display processing, separate from raw FFT analysis. *)

val smooth : ?alpha:float -> frame array -> frame array
(** Return a new array using exponential smoothing independently per band:
    [output[i] = alpha * input[i] + (1 - alpha) * output[i - 1]].
    The first frame is unchanged. [alpha] defaults to [0.3]; [1.0] leaves
    levels unchanged. Timestamps, peak frequencies, and the input array are
    unchanged; peak frequencies are not smoothed.
    Empty arrays are supported.
    Raises [Invalid_argument] unless [0 < alpha <= 1]. *)
