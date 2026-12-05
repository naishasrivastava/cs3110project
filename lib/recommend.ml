type features = {
  bass : float;
  mid : float;
  treble : float;
}

let zero = { bass = 0.0; mid = 0.0; treble = 0.0 }

let check_level level =
  if not (Float.is_finite level) || level < 0.0 then
    invalid_arg "Recommend.summarize: band levels must be finite and nonnegative"

let summarize (frames : Analysis.frame array) : features =
  let scale =
    Array.fold_left
      (fun largest (frame : Analysis.frame) ->
        check_level frame.bass;
        check_level frame.mid;
        check_level frame.treble;
        max largest (max frame.bass (max frame.mid frame.treble)))
      0.0 frames
  in
  if scale = 0.0 then zero
  else
    (* Dividing by a common scale before summing avoids overflow. Both this
       scale and the frame count cancel when normalizing the band means. *)
    let totals =
      Array.fold_left
        (fun (totals : features) (frame : Analysis.frame) ->
          { bass = totals.bass +. frame.bass /. scale;
            mid = totals.mid +. frame.mid /. scale;
            treble = totals.treble +. frame.treble /. scale })
        zero frames
    in
    let total = totals.bass +. totals.mid +. totals.treble in
    { bass = totals.bass /. total;
      mid = totals.mid /. total;
      treble = totals.treble /. total }

let of_audio audio = summarize (Track.raw audio)
let of_file path = Result.map of_audio (Audio.load path)

type song = {
  id : string;
  title : string;
  creator : string;
  file : string;
  features : features;
}

type recommendation = {
  song : song;
  distance : float;
}

type library_error =
  | Manifest_error of string
  | Song_error of string * Audio.error

let library_error_to_string = function
  | Manifest_error message -> message
  | Song_error (file, error) ->
      Printf.sprintf "Library song %s: %s" file (Audio.error_to_string error)

let check_features name (vector : features) =
  if not (Float.is_finite vector.bass && Float.is_finite vector.mid
          && Float.is_finite vector.treble) then
    invalid_arg (name ^ ": feature coordinates must be finite")

let distance (a : features) (b : features) =
  check_features "Recommend.distance" a;
  check_features "Recommend.distance" b;
  (* hypot computes sqrt(x*x + y*y) without overflowing intermediate squares. *)
  Float.hypot (a.bass -. b.bass)
    (Float.hypot (a.mid -. b.mid) (a.treble -. b.treble))

let recommend ?(limit = 3) query library =
  if limit < 0 then invalid_arg "Recommend.recommend: limit must be nonnegative";
  check_features "Recommend.recommend" query;
  let ranked =
    List.map (fun song -> { song; distance = distance query song.features }) library
    |> List.stable_sort (fun a b -> Float.compare a.distance b.distance)
  in
  let rec take n = function
    | [] -> []
    | _ when n = 0 -> []
    | result :: rest -> result :: take (n - 1) rest
  in
  take limit ranked

exception Bad_manifest of string

let parse_manifest = function
  | [] -> raise (Bad_manifest "missing header")
  | header :: rows ->
      let header = List.map String.trim header in
      let columns = List.mapi (fun index name -> name, index) header in
      List.iter
        (fun name ->
          match List.filter (fun (column, _) -> column = name) columns with
          | [_] -> ()
          | [] -> raise (Bad_manifest ("missing column: " ^ name))
          | _ -> raise (Bad_manifest ("duplicate column: " ^ name)))
        ["id"; "title"; "creator"; "file"];
      let ids = Hashtbl.create 16 in
      rows
      |> List.mapi (fun index row -> index + 2, row)
      |> List.filter_map (fun (number, row) ->
             if List.for_all (fun value -> String.trim value = "") row then None
             else begin
               let bad message =
                 raise (Bad_manifest (Printf.sprintf "row %d: %s" number message))
               in
               if List.length row <> List.length header then
                 bad "column count does not match header";
               let field name =
                 let value = String.trim (List.nth row (List.assoc name columns)) in
                 if value = "" then bad ("empty " ^ name);
                 value
               in
               let id = field "id" in
               if Hashtbl.mem ids id then bad ("duplicate song id: " ^ id);
               Hashtbl.add ids id ();
               Some (id, field "title", field "creator", field "file")
             end)

let load_library manifest =
  try
    let channel = open_in manifest in
    let rows =
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> Csv.load_in ~excel_tricks:false channel)
      |> parse_manifest
    in
    let rec load acc = function
      | [] -> Ok (List.rev acc)
      | (id, title, creator, file) :: rest ->
          match of_file file with
          | Error error -> Error (Song_error (file, error))
          | Ok features ->
              load ({ id; title; creator; file; features } :: acc) rest
    in
    load [] rows
  with
  | Bad_manifest message | Sys_error message ->
      Error (Manifest_error (Printf.sprintf "Manifest %s: %s" manifest message))
  | Csv.Failure (row, field, message) ->
      Error (Manifest_error
               (Printf.sprintf "Manifest %s, row %d, field %d: %s"
                  manifest row field message))
