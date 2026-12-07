(* Loads a WAV or MP3, runs it through Fft and Analysis (via Track), prints a
   table of the frames, and can save every frame as CSV.

   main.exe FILE [--every SECONDS] [--csv OUT.csv] [--recommend] [--library
   MANIFEST.csv]

   With --visualize it opens the animated window instead (Visuals.run), which
   plays the song too:

   main.exe FILE --visualize [--palette ocean|sunset|neon] [--style
   circles|bars] [--intensity 0..1] [--mute]

   Keys in the window: P palette, S style, Up/Down intensity, Space pause, Esc
   quit. *)

let usage =
  "usage: main.exe FILE [--every SECONDS] [--csv OUT.csv] [--recommend] \
   [--library MANIFEST.csv]\n\
  \       main.exe FILE --visualize [--palette ocean|sunset|neon] [--style \
   circles|bars] [--intensity 0..1] [--mute]"

let fail msg =
  prerr_endline msg;
  exit 1

let dominant (f : Analysis.frame) =
  let b = f.Analysis.bass and m = f.Analysis.mid and t = f.Analysis.treble in
  if b = 0.0 && m = 0.0 && t = 0.0 then "-"
  else if b >= m && b >= t then "bass"
  else if m >= t then "mid"
  else "treble"

(* Options for --visualize *)
let visualize = ref false
let viz_settings = ref Visuals.default_settings
let mute = ref false

let print_recommendations manifest (query : Recommend.features) =
  if query.bass = 0.0 && query.mid = 0.0 && query.treble = 0.0 then
    Printf.printf
      "\nNo recommendations: input has no bass, mid, or treble content.\n"
  else
    match Recommend.load_library manifest with
    | Error error -> fail ("error: " ^ Recommend.library_error_to_string error)
    | Ok library ->
        let matches = Recommend.recommend query library in
        if matches = [] then
          Printf.printf "\nNo songs in the recommendation library.\n"
        else begin
          Printf.printf
            "\n\
             Closest songs (smaller distance means closer band proportions):\n";
          List.iteri
            (fun index (result : Recommend.recommendation) ->
              Printf.printf "%d. %s by %s [id=%s]  distance=%.6f\n" (index + 1)
                result.song.title result.song.creator result.song.id
                result.distance)
            matches
        end

let parse args =
  let file = ref None and every = ref 0.5 and csv = ref None in
  let recommend = ref false and library = ref "samples/library/manifest.csv" in
  let rec go = function
    | [] -> ()
    | "--every" :: v :: rest -> (
        match float_of_string_opt v with
        | Some s when s > 0.0 ->
            every := s;
            go rest
        | _ -> fail ("--every needs a number greater than 0\n" ^ usage))
    | "--csv" :: v :: rest ->
        csv := Some v;
        go rest
    | "--recommend" :: rest ->
        recommend := true;
        go rest
    | "--library" :: v :: rest ->
        library := v;
        recommend := true;
        go rest
    | "--visualize" :: rest ->
        visualize := true;
        go rest
    | "--mute" :: rest ->
        mute := true;
        go rest
    | "--palette" :: v :: rest -> (
        match Visuals.palette_of_string v with
        | Some p ->
            viz_settings := { !viz_settings with Visuals.palette = p };
            go rest
        | None -> fail ("unknown palette: " ^ v ^ "\n" ^ usage))
    | "--style" :: v :: rest -> (
        match Visuals.style_of_string v with
        | Some st ->
            viz_settings := { !viz_settings with Visuals.style = st };
            go rest
        | None -> fail ("unknown style: " ^ v ^ "\n" ^ usage))
    | "--intensity" :: v :: rest -> (
        match float_of_string_opt v with
        | Some x when x >= 0.0 && x <= 1.0 ->
            viz_settings := { !viz_settings with Visuals.intensity = x };
            go rest
        | _ -> fail ("--intensity needs a number from 0 to 1\n" ^ usage))
    | f :: rest when String.length f > 0 && f.[0] <> '-' && !file = None ->
        file := Some f;
        go rest
    | other :: _ -> fail ("unexpected argument: " ^ other ^ "\n" ^ usage)
  in
  go args;
  match !file with
  | Some f -> (f, !every, !csv, !recommend, !library)
  | None -> fail usage

let () =
  let file, every, csv, recommend, library =
    parse (List.tl (Array.to_list Sys.argv))
  in
  match Audio.load file with
  | Error e -> fail ("error: " ^ Audio.error_to_string e)
  | Ok audio ->
      let raw_frames = Track.raw audio in
      let frames = Analysis.smooth (Analysis.normalize raw_frames) in
      if Array.length frames = 0 then fail "error: the file contains no audio";
      if !visualize then begin
        Visuals.run
          ?audio:(if !mute then None else Some file)
          !viz_settings frames;
        exit 0
      end;
      Printf.printf "%s: %.2f s, %d Hz, %d windows of %d samples\n\n" file
        (Audio.duration audio) audio.Audio.sample_rate (Array.length frames)
        Track.window_size;
      Printf.printf "%8s  %5s  %5s  %6s  %8s  %9s\n" "time(s)" "bass" "mid"
        "treble" "dominant" "peak_hz";
      let last = frames.(Array.length frames - 1).Analysis.time in
      let t = ref 0.0 in
      while !t <= last do
        (match Track.frame_at frames !t with
        | Some f ->
            let peak =
              match f.Analysis.peak_hz with
              | None -> "-"
              | Some hz -> Printf.sprintf "%.2f" hz
            in
            Printf.printf "%8.2f  %5.2f  %5.2f  %6.2f  %8s  %9s\n"
              f.Analysis.time f.Analysis.bass f.Analysis.mid f.Analysis.treble
              (dominant f) peak
        | None -> ());
        t := !t +. every
      done;
      (match csv with
      | None -> ()
      | Some path ->
          let oc = try open_out path with Sys_error msg -> fail ("error: " ^ msg) in
          output_string oc "time,bass,mid,treble,peak_hz\n";
          Array.iter
            (fun (f : Analysis.frame) ->
              let peak =
                match f.Analysis.peak_hz with
                | None -> ""
                | Some hz -> Printf.sprintf "%.5f" hz
              in
              Printf.fprintf oc "%.5f,%.5f,%.5f,%.5f,%s\n" f.Analysis.time
                f.Analysis.bass f.Analysis.mid f.Analysis.treble peak)
            frames;
          close_out oc;
          Printf.printf "\nsaved %d frames to %s\n" (Array.length frames) path);
      if recommend then
        print_recommendations library (Recommend.summarize raw_frames)