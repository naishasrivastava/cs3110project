(* Tests for Audio (WAV parsing, errors, windows, ffmpeg MP3 loading). Expected values are worked out by hand in the comments. *)

(** [failures] counts the checks that have failed. *)
let failures = ref 0

(** [check name cond] prints [PASS name] if [cond] is true and [FAIL name]
    otherwise, and records the failure. *)
let check name cond =
  if cond then Printf.printf "PASS %s\n" name
  else (Printf.printf "FAIL %s\n" name; incr failures)

(** [close a b] is [true] if [a] and [b] differ by less than [1e-4]. *)
let close a b = abs_float (a -. b) < 1e-4

(** [skip name why] prints [SKIP name] with the reason [why]; used when ffmpeg is
    not installed. *)
let skip name why = Printf.printf "SKIP %s (%s)\n" name why

(** [wav ~channels ~rate ~bits ~tag data] is the bytes of a WAV file with the given
    format whose data chunk holds [data]. An odd-sized junk chunk comes first
    to test chunk padding. *)
let wav ~channels ~rate ~bits ~tag data =
  let b = Buffer.create 128 in
  let u32 n = Buffer.add_int32_le b (Int32.of_int n) in
  Buffer.add_string b "RIFF"; u32 (36 + String.length data); Buffer.add_string b "WAVE";
  Buffer.add_string b "fmt "; u32 16;
  Buffer.add_uint16_le b tag; Buffer.add_uint16_le b channels; u32 rate;
  u32 (rate * channels * bits / 8); Buffer.add_uint16_le b (channels * bits / 8);
  Buffer.add_uint16_le b bits;
  Buffer.add_string b "junk"; u32 3; Buffer.add_string b "abc\000";
  Buffer.add_string b "data"; u32 (String.length data); Buffer.add_string b data;
  Buffer.contents b

(** [pcm16 vals] is the bytes of the integers [vals] as 16-bit little-endian
    samples. *)
let pcm16 vals =
  let b = Buffer.create 16 in
  List.iter (Buffer.add_int16_le b) vals;
  Buffer.contents b

(** [f32 vals] is the bytes of the floats [vals] as 32-bit little-endian floats. *)
let f32 vals =
  let b = Buffer.create 16 in
  List.iter (fun v -> Buffer.add_int32_le b (Int32.bits_of_float v)) vals;
  Buffer.contents b

let () =
  (* Stereo frames (L, R) = (16384, 0) and (-16384, -16384).
     16384 / 32768 = 0.5, so frame 0 = (0.5 + 0) / 2 = 0.25 and frame 1 = (-0.5 + -0.5) / 2 = -0.5. *)
  (match Audio.of_wav_bytes (wav ~channels:2 ~rate:44100 ~bits:16 ~tag:1 (pcm16 [ 16384; 0; -16384; -16384 ])) with
   | Ok a ->
       check "stereo gives one sample per frame" (Array.length a.Audio.samples = 2);
       check "frame 0 is the average of its channels (0.25)" (close a.Audio.samples.(0) 0.25);
       check "frame 1 is the average of its channels (-0.5)" (close a.Audio.samples.(1) (-0.5));
       check "sample rate is read" (a.Audio.sample_rate = 44100)
   | Error e -> check ("stereo decode: " ^ Audio.error_to_string e) false);
  (* 32767 / 32768 is about 1.0 and -32768 / 32768 is exactly -1.0 *)
  (match Audio.of_wav_bytes (wav ~channels:1 ~rate:22050 ~bits:16 ~tag:1 (pcm16 [ 32767; -32768 ])) with
   | Ok a -> check "mono 16-bit extremes" (close a.Audio.samples.(0) 1.0 && close a.Audio.samples.(1) (-1.0))
   | Error _ -> check "mono decode" false);
  check "garbage is rejected"
    (match Audio.of_wav_bytes "hello world, not a wav" with Error (Audio.Invalid_wav _) -> true | _ -> false);
  check "WAV with an empty data chunk is rejected"
    (match Audio.of_wav_bytes (wav ~channels:1 ~rate:44100 ~bits:16 ~tag:1 "") with Error (Audio.Invalid_wav _) -> true | _ -> false);
  check "compressed WAV tag is reported as unsupported"
    (match Audio.of_wav_bytes (wav ~channels:1 ~rate:44100 ~bits:16 ~tag:2 (pcm16 [ 1; 2 ])) with Error (Audio.Unsupported_format _) -> true | _ -> false);
  check "missing file"
    (match Audio.load "/no/such/file.wav" with Error (Audio.File_not_found _) -> true | _ -> false);
  let tmp = Filename.temp_file "audio_test" ".txt" in
  check "unsupported extension"
    (match Audio.load tmp with Error (Audio.Unsupported_format _) -> true | _ -> false);
  Sys.remove tmp;
  check "error messages are non-empty" (Audio.error_to_string Audio.Ffmpeg_not_found <> "");
  (* 2500 samples at 1000 Hz = 2.5 s; ceil(2500 / 1024) = 3 windows *)
  let a = { Audio.samples = Array.init 2500 float_of_int; sample_rate = 1000 } in
  check "duration is 2.5 s" (close (Audio.duration a) 2.5);
  check "num_windows rounds up to 3" (Audio.num_windows a ~size:1024 = 3);
  check "last window is zero-padded"
    (let w = Audio.window a ~start:2048 ~size:1024 in
     Array.length w = 1024 && w.(0) = 2048.0 && w.(451) = 2499.0 && w.(452) = 0.0);
  (* real files produced by ffmpeg (see scripts/make_samples.sh) *)
  (match Audio.load "../samples/sine440_stereo.wav" with
   | Ok a ->
       check "ffmpeg stereo WAV: 44100 Hz" (a.Audio.sample_rate = 44100);
       check "ffmpeg stereo WAV: 3 s long (132300 samples)" (Audio.num_samples a = 132300);
       check "ffmpeg stereo WAV: samples in range" (Array.for_all (fun x -> abs_float x <= 1.0) a.Audio.samples)
   | Error e -> check ("load stereo WAV: " ^ Audio.error_to_string e) false);
  (match Audio.load "../samples/sine1000_mono22k.wav" with
   | Ok a -> check "mono 22050 Hz WAV rate and length" (a.Audio.sample_rate = 22050 && Audio.num_samples a = 66150)
   | Error e -> check ("load mono WAV: " ^ Audio.error_to_string e) false);
  (match Audio.load "../samples/sine440.mp3" with
   | Ok a -> check "MP3 via ffmpeg: 44100 Hz, about 3 s" (a.Audio.sample_rate = 44100 && abs_float (Audio.duration a -. 3.0) < 0.2)
   | Error Audio.Ffmpeg_not_found -> skip "MP3 via ffmpeg" "ffmpeg is not installed"
   | Error e -> check ("load MP3: " ^ Audio.error_to_string e) false);
  (match Audio.load "../samples/bass_then_treble.mp3" with
   | Ok a -> check "second MP3: about 2 s, samples in range" (abs_float (Audio.duration a -. 2.0) < 0.2 && Array.for_all (fun x -> abs_float x <= 1.0) a.Audio.samples)
   | Error Audio.Ffmpeg_not_found -> skip "second MP3" "ffmpeg is not installed"
   | Error e -> check ("load second MP3: " ^ Audio.error_to_string e) false);
  (* 32-bit float WAVs (format tag 3): finite values load, NaN and infinity are rejected *)
  (match Audio.of_wav_bytes (wav ~channels:1 ~rate:44100 ~bits:32 ~tag:3 (f32 [ 0.5; -0.25 ])) with
   | Ok a -> check "float WAV with finite samples loads" (close a.Audio.samples.(0) 0.5 && close a.Audio.samples.(1) (-0.25))
   | Error e -> check ("float WAV decode: " ^ Audio.error_to_string e) false);
  check "float WAV containing NaN is rejected"
    (match Audio.of_wav_bytes (wav ~channels:1 ~rate:44100 ~bits:32 ~tag:3 (f32 [ 0.5; nan ])) with Error (Audio.Invalid_wav _) -> true | _ -> false);
  check "float WAV containing infinity is rejected"
    (match Audio.of_wav_bytes (wav ~channels:1 ~rate:44100 ~bits:32 ~tag:3 (f32 [ infinity; 0.0 ])) with Error (Audio.Invalid_wav _) -> true | _ -> false);
  check "float WAV with a NaN in one stereo channel is rejected"
    (match Audio.of_wav_bytes (wav ~channels:2 ~rate:44100 ~bits:32 ~tag:3 (f32 [ 0.5; nan ])) with Error (Audio.Invalid_wav _) -> true | _ -> false);
  ()

(* The tests below were added after a Bisect coverage run showed that most of
   Audio's error branches and sample formats were never exercised. *)

(** [le16 n] is the 2 bytes of [n] in little-endian order. *)
let le16 n =
  let b = Buffer.create 2 in
  Buffer.add_uint16_le b n;
  Buffer.contents b

(** [le32 n] is the 4 bytes of [n] in little-endian order. *)
let le32 n =
  let b = Buffer.create 4 in
  Buffer.add_int32_le b (Int32.of_int n);
  Buffer.contents b

(** [f64 vals] is the bytes of the floats [vals] as 64-bit little-endian floats. *)
let f64 vals =
  let b = Buffer.create 16 in
  List.iter (fun v -> Buffer.add_int64_le b (Int64.bits_of_float v)) vals;
  Buffer.contents b

(** [chunk id body] is a RIFF chunk named [id] (4 characters) holding [body],
    followed by a padding byte if [body] has an odd length. *)
let chunk id body =
  id ^ le32 (String.length body) ^ body
  ^ if String.length body land 1 = 1 then "\000" else ""

(** [riff chunks] is a WAV file made of the already built [chunks]. *)
let riff chunks = "RIFF" ^ le32 (4 + String.length chunks) ^ "WAVE" ^ chunks

(** [fmt_body ~tag ~channels ~rate ~bits] is the 16-byte body of a fmt chunk. *)
let fmt_body ~tag ~channels ~rate ~bits =
  le16 tag ^ le16 channels ^ le32 rate
  ^ le32 (rate * channels * bits / 8)
  ^ le16 (channels * bits / 8)
  ^ le16 bits

(** [write_temp suffix contents] writes [contents] to a new temporary file whose
    name ends in [suffix] and is the path of that file. *)
let write_temp suffix contents =
  let path = Filename.temp_file "audio_test" suffix in
  let oc = open_out_bin path in
  output_string oc contents;
  close_out oc;
  path

(** [read_all path] is the contents of the file at [path]. *)
let read_all path =
  let ic = open_in_bin path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic;
  s

let () =
  (* Error messages: each names the problem and repeats its detail. *)
  check "File_not_found message"
    (Audio.error_to_string (Audio.File_not_found "x.mp3") = "File not found: x.mp3");
  check "Unsupported_format message"
    (Audio.error_to_string (Audio.Unsupported_format "m") = "Unsupported audio format: m");
  check "Invalid_wav message"
    (Audio.error_to_string (Audio.Invalid_wav "m") = "Invalid WAV file: m");
  check "Ffmpeg_failed message"
    (Audio.error_to_string (Audio.Ffmpeg_failed "m") = "ffmpeg could not convert the file: m");

  (* Sample formats. Expected values worked out by hand from the encodings. *)
  (* 8-bit WAV is unsigned: 128 is silence, 0 is -128/128 = -1 and 255 is 127/128. *)
  (match Audio.of_wav_bytes (wav ~channels:1 ~rate:8000 ~bits:8 ~tag:1 "\128\000\255") with
   | Ok a ->
       check "8-bit samples (silence, minimum, maximum)"
         (Array.length a.Audio.samples = 3
          && close a.Audio.samples.(0) 0.0
          && close a.Audio.samples.(1) (-1.0)
          && close a.Audio.samples.(2) 0.9921875)
   | Error e -> check ("8-bit decode: " ^ Audio.error_to_string e) false);
  (* 24-bit: 0x400000 / 0x800000 = 0.5 and 0xC00000 is -0x400000, which gives -0.5. *)
  (match Audio.of_wav_bytes (wav ~channels:1 ~rate:8000 ~bits:24 ~tag:1 "\000\000\064\000\000\192") with
   | Ok a ->
       check "24-bit samples (0.5 and -0.5)"
         (Array.length a.Audio.samples = 2
          && close a.Audio.samples.(0) 0.5
          && close a.Audio.samples.(1) (-0.5))
   | Error e -> check ("24-bit decode: " ^ Audio.error_to_string e) false);
  (* 32-bit integer: 0x40000000 / 2^31 = 0.5 and 0xC0000000 is -0x40000000, which gives -0.5. *)
  (match Audio.of_wav_bytes (wav ~channels:1 ~rate:8000 ~bits:32 ~tag:1 "\000\000\000\064\000\000\000\192") with
   | Ok a ->
       check "32-bit integer samples (0.5 and -0.5)"
         (Array.length a.Audio.samples = 2
          && close a.Audio.samples.(0) 0.5
          && close a.Audio.samples.(1) (-0.5))
   | Error e -> check ("32-bit integer decode: " ^ Audio.error_to_string e) false);
  (match Audio.of_wav_bytes (wav ~channels:1 ~rate:8000 ~bits:64 ~tag:3 (f64 [ 0.25; -0.5 ])) with
   | Ok a ->
       check "64-bit float samples (0.25 and -0.5)"
         (Array.length a.Audio.samples = 2
          && close a.Audio.samples.(0) 0.25
          && close a.Audio.samples.(1) (-0.5))
   | Error e -> check ("64-bit float decode: " ^ Audio.error_to_string e) false);
  check "64-bit float WAV containing NaN is rejected"
    (match Audio.of_wav_bytes (wav ~channels:1 ~rate:8000 ~bits:64 ~tag:3 (f64 [ nan ])) with
     | Error (Audio.Invalid_wav _) -> true
     | _ -> false);
  check "16-bit float WAV is unsupported"
    (match Audio.of_wav_bytes (wav ~channels:1 ~rate:8000 ~bits:16 ~tag:3 (pcm16 [ 1 ])) with
     | Error (Audio.Unsupported_format _) -> true
     | _ -> false);
  check "12-bit PCM WAV is unsupported"
    (match Audio.of_wav_bytes (wav ~channels:1 ~rate:8000 ~bits:12 ~tag:1 (pcm16 [ 1 ])) with
     | Error (Audio.Unsupported_format _) -> true
     | _ -> false);

  (* Invalid format fields *)
  check "zero channels is rejected"
    (Audio.of_wav_bytes (wav ~channels:0 ~rate:8000 ~bits:16 ~tag:1 (pcm16 [ 1; 2 ]))
     = Error (Audio.Invalid_wav "zero channels"));
  check "sample rate 0 is rejected"
    (Audio.of_wav_bytes (wav ~channels:1 ~rate:0 ~bits:16 ~tag:1 (pcm16 [ 1; 2 ]))
     = Error (Audio.Invalid_wav "sample rate must be positive"));

  (* Malformed headers and chunks *)
  let fmt16 = chunk "fmt " (fmt_body ~tag:1 ~channels:1 ~rate:8000 ~bits:16) in
  check "empty input is rejected"
    (Audio.of_wav_bytes "" = Error (Audio.Invalid_wav "missing RIFF/WAVE header"));
  check "input shorter than a header is rejected"
    (Audio.of_wav_bytes "RIFF" = Error (Audio.Invalid_wav "missing RIFF/WAVE header"));
  check "RIFF file that is not WAVE is rejected"
    (Audio.of_wav_bytes ("RIFF" ^ le32 4 ^ "WAVX")
     = Error (Audio.Invalid_wav "missing RIFF/WAVE header"));
  check "file with no fmt chunk is rejected"
    (Audio.of_wav_bytes (riff (chunk "junk" "ab")) = Error (Audio.Invalid_wav "no fmt chunk"));
  check "file with no data chunk is rejected"
    (Audio.of_wav_bytes (riff fmt16) = Error (Audio.Invalid_wav "no data chunk"));
  check "data chunk before the fmt chunk is rejected"
    (Audio.of_wav_bytes (riff (chunk "data" (pcm16 [ 1; 2 ]) ^ fmt16))
     = Error (Audio.Invalid_wav "data chunk appears before fmt chunk"));
  check "fmt chunk shorter than 16 bytes is rejected"
    (Audio.of_wav_bytes (riff (chunk "fmt " "12345678"))
     = Error (Audio.Invalid_wav "truncated fmt chunk"));
  (* The extensible format hides the real tag in the first 2 bytes of the
     subformat GUID: here 1 (PCM), so the 16-bit samples decode as 0.5 and -0.5. *)
  let extensible =
    chunk "fmt "
      (fmt_body ~tag:0xFFFE ~channels:1 ~rate:8000 ~bits:16
       ^ le16 22 ^ le16 16 ^ le32 4 ^ le16 1 ^ String.make 14 '\000')
  in
  (match Audio.of_wav_bytes (riff (extensible ^ chunk "data" (pcm16 [ 16384; -16384 ]))) with
   | Ok a ->
       check "extensible WAV uses the tag from its subformat"
         (Array.length a.Audio.samples = 2
          && close a.Audio.samples.(0) 0.5
          && close a.Audio.samples.(1) (-0.5))
   | Error e -> check ("extensible decode: " ^ Audio.error_to_string e) false);
  check "extensible tag without a subformat is unsupported"
    (match
       Audio.of_wav_bytes
         (riff
            (chunk "fmt " (fmt_body ~tag:0xFFFE ~channels:1 ~rate:8000 ~bits:16)
             ^ chunk "data" (pcm16 [ 1; 2 ])))
     with
     | Error (Audio.Unsupported_format _) -> true
     | _ -> false);
  (* A streamed file can claim a huge data size; only the 2 samples present are read. *)
  (match
     Audio.of_wav_bytes
       ("RIFF" ^ le32 0 ^ "WAVE" ^ fmt16 ^ "data" ^ le32 1000000 ^ pcm16 [ 1000; -1000 ])
   with
   | Ok a -> check "oversized data chunk is clamped to the bytes present" (Array.length a.Audio.samples = 2)
   | Error e -> check ("streamed WAV decode: " ^ Audio.error_to_string e) false);

  (* Loading from disk *)
  check "a directory is rejected"
    (match Audio.load "../samples" with Error (Audio.Unsupported_format _) -> true | _ -> false);
  let noext = write_temp "" "not audio" in
  check "file with no extension is rejected"
    (Audio.load noext
     = Error (Audio.Unsupported_format "file has no extension (expected .wav or .mp3)"));
  Sys.remove noext;
  let upper = write_temp ".WAV" (wav ~channels:1 ~rate:8000 ~bits:16 ~tag:1 (pcm16 [ 16384 ])) in
  (match Audio.load upper with
   | Ok a ->
       check "extension is matched ignoring case (.WAV)"
         (Array.length a.Audio.samples = 1 && close a.Audio.samples.(0) 0.5)
   | Error e -> check ("load .WAV: " ^ Audio.error_to_string e) false);
  Sys.remove upper;
  List.iter
    (fun ext ->
      let path = write_temp ext "this is not audio" in
      (match Audio.load path with
       | Error Audio.Ffmpeg_not_found -> skip ("garbage " ^ ext ^ " file") "ffmpeg is not installed"
       | Error _ -> check ("garbage " ^ ext ^ " file is rejected") true
       | Ok _ -> check ("garbage " ^ ext ^ " file is rejected") false);
      Sys.remove path)
    [ ".mp3"; ".m4a"; ".aac"; ".flac"; ".ogg" ];

  (* ffmpeg conversion *)
  check "convert_to_wav on a missing file"
    (Audio.convert_to_wav "/no/such/file.mp3" = Error (Audio.File_not_found "/no/such/file.mp3"));
  (match Audio.convert_to_wav ~sample_rate:8000 "../samples/sine440.mp3" with
   | Ok path ->
       (match Audio.of_wav_bytes (read_all path) with
        | Ok a ->
            check "convert_to_wav ~sample_rate:8000 gives an 8000 Hz WAV of about 3 s"
              (a.Audio.sample_rate = 8000 && abs_float (Audio.duration a -. 3.0) < 0.2)
        | Error e -> check ("converted WAV: " ^ Audio.error_to_string e) false);
       Sys.remove path
   | Error Audio.Ffmpeg_not_found -> skip "convert_to_wav ~sample_rate" "ffmpeg is not installed"
   | Error e -> check ("convert_to_wav: " ^ Audio.error_to_string e) false);
  (* With no directories on PATH, ffmpeg cannot be found, whether or not it is installed. *)
  let old_path = Sys.getenv_opt "PATH" in
  Unix.putenv "PATH" "";
  let without_ffmpeg = Audio.load "../samples/sine440.mp3" in
  (match old_path with Some p -> Unix.putenv "PATH" p | None -> ());
  check "MP3 without ffmpeg on PATH gives Ffmpeg_not_found"
    (match without_ffmpeg with Error Audio.Ffmpeg_not_found -> true | _ -> false);

  (* Slicing the audio into windows, and window counts *)
  (* Starting 2 samples before the audio gives two zeros, then samples 1. and 2. *)
  let short = { Audio.samples = [| 1.0; 2.0; 3.0 |]; sample_rate = 1000 } in
  check "window starting before the audio is zero-padded at the front"
    (Audio.window short ~start:(-2) ~size:4 = [| 0.0; 0.0; 1.0; 2.0 |]);
  check "num_windows is exact when the length is a multiple of the size"
    (Audio.num_windows { Audio.samples = Array.make 2048 0.0; sample_rate = 1000 } ~size:1024 = 2);
  check "num_windows of empty audio is 0"
    (Audio.num_windows { Audio.samples = [||]; sample_rate = 1000 } ~size:1024 = 0);
  exit (if !failures = 0 then 0 else 1)