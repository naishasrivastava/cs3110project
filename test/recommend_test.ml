open OUnit2

let frame ?(time = 0.0) ?(peak_hz = None) bass mid treble : Analysis.frame =
  { time; bass; mid; treble; peak_hz }

let features bass mid treble : Recommend.features = { bass; mid; treble }

let assert_features (expected : Recommend.features) (actual : Recommend.features) =
  List.iter
    (fun (name, expected, actual) ->
      assert_bool
        (Printf.sprintf "%s: expected %.12g, got %.12g" name expected actual)
        (Float.is_finite actual && abs_float (expected -. actual) < 1e-9))
    ["bass", expected.bass, actual.bass;
     "mid", expected.mid, actual.mid;
     "treble", expected.treble, actual.treble]

let test_hand_calculated _ =
  (* Means are (3, 2, 1), so their normalized proportions are (1/2, 1/3, 1/6). *)
  assert_features (features 0.5 (1.0 /. 3.0) (1.0 /. 6.0))
    (Recommend.summarize [|frame 2.0 4.0 0.0; frame 4.0 0.0 2.0|])

let test_average_before_normalizing _ =
  (* Means are (0.5, 0.5, 4). Averaging per-frame proportions would instead
     produce (0.25, 0.25, 0.5), incorrectly giving the quiet window equal say. *)
  assert_features (features 0.1 0.1 0.8)
    (Recommend.summarize [|frame 1.0 1.0 0.0; frame 0.0 0.0 8.0|])

let test_empty_and_silence _ =
  List.iter
    (fun frames ->
      assert_features (features 0.0 0.0 0.0) (Recommend.summarize frames))
    [ [||]; [|frame 0.0 0.0 0.0; frame 0.0 0.0 0.0|] ]

let test_single_bands _ =
  List.iter
    (fun (input, expected) ->
      assert_features expected (Recommend.summarize [|input|]))
    [frame 5.0 0.0 0.0, features 1.0 0.0 0.0;
     frame 0.0 5.0 0.0, features 0.0 1.0 0.0;
     frame 0.0 0.0 5.0, features 0.0 0.0 1.0]

let test_volume_scaling _ =
  let quiet = [|frame 0.25 0.5 1.0; frame 0.5 0.0 0.25|] in
  let loud = [|frame 2.0 4.0 8.0; frame 4.0 0.0 2.0|] in
  assert_features (Recommend.summarize quiet) (Recommend.summarize loud)

let test_repetition_and_silence _ =
  let original = [|frame 2.0 4.0 0.0; frame 4.0 0.0 2.0|] in
  let expected = Recommend.summarize original in
  assert_features expected (Recommend.summarize (Array.append original original));
  assert_features expected
    (Recommend.summarize (Array.append original [|frame 0.0 0.0 0.0|]))

let test_metadata_and_input_preserved _ =
  let frames =
    [|frame ~time:1.5 ~peak_hz:(Some 100.0) 2.0 4.0 0.0;
      frame ~time:2.5 ~peak_hz:(Some 8000.0) 4.0 0.0 2.0|]
  in
  let before = Array.copy frames in
  assert_features (features 0.5 (1.0 /. 3.0) (1.0 /. 6.0))
    (Recommend.summarize frames);
  assert_equal before frames

let test_invalid_levels _ =
  List.iter
    (fun invalid ->
      List.iter
        (fun bad_frame ->
          assert_raises
            (Invalid_argument
               "Recommend.summarize: band levels must be finite and nonnegative")
            (fun () -> ignore (Recommend.summarize [|bad_frame|])))
        [frame invalid 0.0 0.0; frame 0.0 invalid 0.0;
         frame 0.0 0.0 invalid])
    [-1.0; Float.nan; Float.infinity; Float.neg_infinity]

let test_extreme_scales _ =
  assert_features (features 0.5 0.25 0.25)
    (Recommend.summarize
       [|frame Float.max_float Float.max_float 0.0;
         frame Float.max_float 0.0 Float.max_float|]);
  assert_features (features 0.25 0.5 0.25)
    (Recommend.summarize [|frame 1e-300 2e-300 1e-300|])

let test_known_tones _ =
  (* These tones complete whole cycles within the FFT window, so their
     magnitudes fall entirely within the expected band, without leakage. *)
  List.iter
    (fun (cycles, expected) ->
      let samples = Array.init 1024 (fun i ->
          0.5 *. sin (2.0 *. Float.pi *. float_of_int (cycles * i) /. 1024.0)) in
      let audio : Audio.t = { samples; sample_rate = 44100 } in
      assert_features expected (Recommend.of_audio audio))
    [2, features 1.0 0.0 0.0;
     23, features 0.0 1.0 0.0;
     186, features 0.0 0.0 1.0]

let test_empty_and_silent_audio _ =
  List.iter
    (fun samples ->
      let audio : Audio.t = { samples; sample_rate = 44100 } in
      assert_features (features 0.0 0.0 0.0) (Recommend.of_audio audio))
    [[||]; Array.make 2500 0.0]

let test_wav_file _ =
  match Recommend.of_file "../samples/sine1000_mono22k.wav" with
  | Error error -> assert_failure (Audio.error_to_string error)
  | Ok result ->
      assert_bool "known 1000 Hz WAV is primarily midrange"
        (result.mid > result.bass && result.mid > result.treble);
      assert_bool "file features sum to one"
        (abs_float (result.bass +. result.mid +. result.treble -. 1.0) < 1e-9)

let test_load_error _ =
  let path = "../samples/no-such-recommendation-input.wav" in
  assert_equal (Error (Audio.File_not_found path)) (Recommend.of_file path)

let assert_distance expected actual =
  assert_bool (Printf.sprintf "expected distance %.12g, got %.12g" expected actual)
    (abs_float (expected -. actual) < 1e-9)

let test_distance_identical _ =
  List.iter
    (fun vector -> assert_equal 0.0 (Recommend.distance vector vector))
    [features 0.0 0.0 0.0; features 0.2 0.3 0.5; features 1.0 0.0 0.0]

let test_distance_hand_calculated _ =
  (* sqrt(3^2 + 4^2 + 0^2) = 5, and the normalized analogue is 0.5. *)
  assert_distance 5.0
    (Recommend.distance (features 0.0 0.0 0.0) (features 3.0 4.0 0.0));
  assert_distance 0.5
    (Recommend.distance (features 0.2 0.3 0.5) (features 0.5 0.7 0.5));
  assert_distance (sqrt 2.0)
    (Recommend.distance (features 1.0 0.0 0.0) (features 0.0 0.0 1.0))

let test_distance_symmetry _ =
  let a = features 0.15 0.25 0.6 in
  let b = features 0.5 0.4 0.1 in
  assert_distance (Recommend.distance a b) (Recommend.distance b a)

let test_distance_invalid _ =
  let good = features 0.2 0.3 0.5 in
  List.iter
    (fun bad ->
      List.iter
        (fun vector ->
          List.iter
            (fun (a, b) ->
              assert_raises
                (Invalid_argument "Recommend.distance: feature coordinates must be finite")
                (fun () -> ignore (Recommend.distance a b)))
            [good, vector; vector, good])
        [features bad 0.0 0.0; features 0.0 bad 0.0; features 0.0 0.0 bad])
    [Float.nan; Float.infinity; Float.neg_infinity]

let song id vector : Recommend.song =
  { id; title = id; creator = "Test artist"; file = id ^ ".wav"; features = vector }

let result_ids results =
  List.map (fun (result : Recommend.recommendation) -> result.song.id) results

let test_closest_songs _ =
  let query = features 0.6 0.3 0.1 in
  let library =
    [song "far" (features 0.1 0.1 0.8);
     song "third" (features 0.7 0.2 0.1);
     song "closest" query;
     song "second" (features 0.58 0.32 0.1)]
  in
  let matches = Recommend.recommend query library in
  assert_equal ["closest"; "second"; "third"] (result_ids matches);
  List.iter2
    (fun expected (result : Recommend.recommendation) ->
      assert_distance expected result.distance)
    [0.0; sqrt 0.0008; sqrt 0.02] matches;
  assert_equal ["far"; "third"; "closest"; "second"]
    (List.map (fun (entry : Recommend.song) -> entry.id) library)

let test_ranking_ties _ =
  let query = features 0.5 0.5 0.0 in
  let library =
    [song "b" (features 1.0 0.0 0.0);
     song "a" (features 0.0 1.0 0.0)]
  in
  assert_equal ["b"; "a"] (result_ids (Recommend.recommend query library))

let test_ranking_limits _ =
  let query = features 0.5 0.5 0.0 in
  let library = [song "a" query; song "b" (features 0.0 1.0 0.0)] in
  assert_equal [] (Recommend.recommend query []);
  assert_equal [] (Recommend.recommend ~limit:0 query library);
  assert_equal ["a"] (result_ids (Recommend.recommend ~limit:1 query library));
  assert_equal ["a"; "b"] (result_ids (Recommend.recommend ~limit:10 query library));
  assert_raises
    (Invalid_argument "Recommend.recommend: limit must be nonnegative")
    (fun () -> ignore (Recommend.recommend ~limit:(-1) query library));
  assert_raises
    (Invalid_argument "Recommend.recommend: feature coordinates must be finite")
    (fun () -> ignore (Recommend.recommend (features Float.nan 0.0 0.0) []));
  assert_raises
    (Invalid_argument "Recommend.distance: feature coordinates must be finite")
    (fun () -> ignore (Recommend.recommend query
                        [song "invalid" (features Float.infinity 0.0 0.0)]))

let with_manifest contents f =
  let path = Filename.temp_file "recommend-library-" ".csv" in
  Fun.protect
    ~finally:(fun () -> Sys.remove path)
    (fun () ->
      let channel = open_out path in
      Fun.protect ~finally:(fun () -> close_out_noerr channel)
        (fun () -> output_string channel contents);
      f path)

let test_library_manifest _ =
  (* Reordered headers, extra metadata, and quoted commas/quotes must work. *)
  with_manifest
    ("file,creator,title,id,license\n"
     ^ "../samples/sine1000_mono22k.wav,\"Artist, A\",\"A \"\"quoted\"\" song\",first,CC0-1.0\n"
     ^ "../samples/sine1000_mono22k.wav,Artist B,Another song,second,CC0-1.0\n")
    (fun path ->
      match Recommend.load_library path with
      | Error error -> assert_failure (Recommend.library_error_to_string error)
      | Ok library ->
          assert_equal ["first"; "second"]
            (List.map (fun (entry : Recommend.song) -> entry.id) library);
          let first = List.hd library in
          assert_equal "Artist, A" first.creator;
          assert_equal "A \"quoted\" song" first.title;
          assert_bool "loaded WAV is mid-dominant"
            (first.features.mid > first.features.bass
             && first.features.mid > first.features.treble);
          assert_equal ["first"; "second"]
            (result_ids (Recommend.recommend first.features library)))

let test_empty_library _ =
  with_manifest "id,title,creator,file\n"
    (fun path -> assert_equal (Ok []) (Recommend.load_library path))

let test_manifest_errors _ =
  List.iter
    (fun contents ->
      with_manifest contents (fun path ->
          match Recommend.load_library path with
          | Error (Recommend.Manifest_error _) -> ()
          | Error error -> assert_failure (Recommend.library_error_to_string error)
          | Ok _ -> assert_failure "invalid manifest was accepted"))
    ["";
     "id,title,creator\n";
     "id,id,title,creator,file\n";
     "id,title,creator,file\na,title,creator\n";
     "id,title,creator,file\na,,creator,unused.wav\n";
     "id,title,creator,file\na,title,creator,unused.wav\na,other,creator,unused.wav\n";
     "id,title,creator,file\na,\"unterminated,creator,unused.wav\n"]

let test_library_audio_error _ =
  let missing = "../samples/no-such-library-song.wav" in
  with_manifest ("id,title,creator,file\na,title,creator," ^ missing ^ "\n")
    (fun path ->
      assert_equal
        (Error (Recommend.Song_error (missing, Audio.File_not_found missing)))
        (Recommend.load_library path));
  match Recommend.load_library "../samples/no-such-library-manifest.csv" with
  | Error (Recommend.Manifest_error message) -> assert_bool "error is readable" (message <> "")
  | _ -> assert_failure "missing manifest did not return Manifest_error"

let tests =
  "recommend features"
  >::: [
         "hand-calculated vector" >:: test_hand_calculated;
         "average before normalizing" >:: test_average_before_normalizing;
         "empty and silent frames" >:: test_empty_and_silence;
         "single bands" >:: test_single_bands;
         "volume scaling" >:: test_volume_scaling;
         "repetition and silence" >:: test_repetition_and_silence;
         "metadata and input preserved" >:: test_metadata_and_input_preserved;
         "invalid levels" >:: test_invalid_levels;
         "extreme scales" >:: test_extreme_scales;
         "known tones through Track and Analysis" >:: test_known_tones;
         "empty and silent audio" >:: test_empty_and_silent_audio;
         "WAV file" >:: test_wav_file;
         "load error" >:: test_load_error;
         "distance of identical vectors" >:: test_distance_identical;
         "hand-calculated distance" >:: test_distance_hand_calculated;
         "distance symmetry" >:: test_distance_symmetry;
         "invalid distance coordinates" >:: test_distance_invalid;
         "closest songs and distances" >:: test_closest_songs;
         "ranking ties" >:: test_ranking_ties;
         "ranking limits and invalid inputs" >:: test_ranking_limits;
         "library manifest and quoted fields" >:: test_library_manifest;
         "empty library" >:: test_empty_library;
         "invalid manifests" >:: test_manifest_errors;
         "library loading errors" >:: test_library_audio_error;
       ]

let () = run_test_tt_main tests
