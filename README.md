# CS 3110 Project
Group 8 - Ate  
Naisha Srivastava - ns2229  
Duncan Park - dcp253  
Phoebe Deimler - pmd222  
Suhana Kumar - sk3487  

Takes a song (MP3 or WAV), cuts it into short windows, takes the Fourier transform of each, and measures how much bass, mid and treble each window has. The command-line program prints the results as a table, can export them as CSV, can recommend the closest songs from the bundled demo library, and can generate an interactive visualization.

Audio loading, frequency analysis, the full pipeline (Track), the command-line program, and a Raylib visualization with theme and style options are implemented. 

## Requirements
 
- OCaml 4.14 or newer and Dune 3.0 or newer. The application uses the compiler's bundled `unix` library.
- OUnit2 for the tests.
- The OCaml `csv` package for reading the recommendation library manifest.
- Raylib (the OCaml `raylib` package) for `lib/visuals.ml`. The library will not build without it.
- `ffmpeg` on the PATH for MP3 input. The loader also accepts M4A, AAC, FLAC, and OGG through `ffmpeg`. Supported WAV files load directly without it, and MP3 tests print `SKIP` when it is unavailable.
With OCaml installed and an opam switch using OCaml 4.14 or newer selected, install the build, test, and graphics dependencies:
 
```sh
opam install dune ounit2 raylib csv
eval $(opam env)
```
 
If `opam install raylib` fails, you may be missing a system graphics library. On Linux, install your distribution's OpenGL and X11 development packages first (for example `libgl1-mesa-dev` and `libx11-dev` on Ubuntu or Debian). On macOS and Windows the OCaml `raylib` package bundles what it needs, but on Windows it is easiest to build inside WSL.
 
Make sure `raylib` is listed in the `libraries` field of `lib/dune`:
 
```text
(library
 (name cs3110project)
 (wrapped false)
 (libraries unix raylib csv))
```
 
For MP3 input, install `ffmpeg` using your system's package manager. For example, on macOS with Homebrew:
 
```sh
brew install ffmpeg
```
 
On Windows, use `winget install ffmpeg` or download it from https://ffmpeg.org and add it to the PATH.


## Build, Test, Run

Run these commands from the project root:

```sh
dune build
dune test --force
```

`dune build` builds the library and command-line executable. `dune test --force` runs the audio, FFT, analysis, pipeline, and recommendation tests even if their results are cached; it does not require building the separate command-line executable. Audio, analysis, and pipeline tests print custom `PASS` / `FAIL` lines, audio and pipeline tests can also print `SKIP`, and FFT and recommendation tests use OUnit2's output format. Test failures produce a nonzero exit status.

To check just the command-line executable:

```sh
dune build bin/main.exe
```

Example runs:

```sh
dune exec bin/main.exe -- samples/bass_then_treble.mp3
dune exec bin/main.exe -- samples/dance_128.mp3 --every 0.25 --csv frames.csv
dune exec bin/main.exe -- samples/sine440_stereo.wav
dune exec bin/main.exe -- samples/library/audio/712772.wav --recommend
dune exec bin/main.exe -- samples/library/audio/722381.wav --visualize
```

## Command-line Options

```text
main.exe FILE [--every SECONDS] [--csv OUT.csv] [--recommend] [--library MANIFEST.csv]
```

- `FILE`: path to the input audio file.
- `--every SECONDS`: positive interval between requested table rows, in seconds; defaults to `0.5`. Each row uses the analysis frame containing the requested time, so its printed timestamp can be slightly earlier. This option does not change the analysis windows or CSV output.
- `--csv OUT.csv`: writes every processed analysis frame with the columns `time,bass,mid,treble,peak_hz`. An existing output file is overwritten. The table is still printed. The `peak_hz` field is empty when there is no nonzero positive-frequency component.
- `--recommend`: appends up to three closest library songs, with their titles,
  creators, IDs, and Euclidean distances. The default library manifest is
  `samples/library/manifest.csv`. Run from the project root.
- `--library MANIFEST.csv`: selects another library manifest and enables
  recommendations. Relative audio paths in the manifest are resolved from the
  working directory, as in the bundled manifest.


```text
main.exe FILE [--visualize] 
```

- `FILE`: path to the input audio file.
- `--visualize` generates an interactive visualization from the given file.
  
## Visual Interface

The visual interface provides an interactive way to explore the frequency content of a song in real time. It displays three visual elements representing the bass, midrange, and treble frequency bands. The size of each circle or the height of each bar changes according to the intensity of its corresponding frequency band. Users can customize the visualization using the following keyboard controls:

| Key | Function |
| --- | --- |
| `P` | Cycle through the Ocean, Sunset, and Neon color palettes. |
| `S` | Switch between Circles and Bars display styles. |
| `Up` / `Down` | Increase or decrease the visualization's intensity. |
| `Space` | Pause or resume audio playback. |
| `F` | Toggle fullscreen mode. |
| `Esc` | Exit the visualization. |

The Ocean palette uses shades of blue and cyan, the Sunset palette uses red, orange, and yellow, and the Neon palette uses bright pink, green, and yellow. Each palette also changes the background color. The current palette, display style, and intensity are shown at the bottom of the window, along with the available keyboard controls. These features allow users to customize the appearance of the visualization while observing how the different frequency bands change throughout the song.

## Understanding the Output

The table contains:

| Column | Meaning |
| --- | --- |
| `time(s)` | Start time of the analysis window, in seconds. |
| `bass` | Level for frequencies from 20 Hz up to, but excluding, 250 Hz. |
| `mid` | Level for frequencies from 250 Hz up to, but excluding, 4,000 Hz. |
| `treble` | Level for frequencies from 4,000 Hz up to, but excluding, 16,000 Hz. |
| `dominant` | Band with the largest processed level, or `-` if all three are zero. Ties prefer bass, then mid, then treble. |
| `peak_hz` | Frequency of the strongest positive-frequency FFT bin, in Hz, or `-` when none is nonzero. Ties prefer the lower frequency. |

Each raw band level is the average FFT magnitude of the frequency bins in that band. The program divides all levels by the single largest level across the entire track, then applies exponential smoothing with `alpha = 0.3`. The displayed and exported levels are relative values in `[0, 1]`, not decibels or percentages; they do not necessarily add up to 1. CSV output uses `time` for the timestamp column and does not include `dominant`.

Peak frequency is calculated from the raw spectrum and is preserved through normalization and smoothing. It searches all positive-frequency bins, including Nyquist, while excluding DC and mirrored negative frequencies; it is not restricted to the three band ranges. Silence and DC-only spectra produce `None` in `Analysis.frame.peak_hz`. At 44,100 Hz, the frequency resolution is about 43.1 Hz, so a 440 Hz tone typically peaks at 430.7 Hz. This identifies the strongest frequency component, which is not necessarily a note's fundamental pitch.

## Analysis Details

Audio channels are averaged into mono. Analysis uses consecutive, non-overlapping windows of 1,024 samples, with zeros added to the final window if necessary. At 44,100 Hz, each window covers approximately 23.2 milliseconds. Before the FFT, each window is multiplied by a Hann window, which fades the samples to 0 at both edges. Without it, a tone that falls between two FFT bins leaks into other bins because the bass band has only 5 bins and that leakage made tones look different than they were supposed to. The Hann window halves magnitudes, but levels are normalized, so the displayed values are unaffected. 2,048 samples halves the time resolution and did not fix the leakage so we kept 1,024 samples.

## Recommendations

### Run recommendations

Run commands from the project root. Install the dependencies listed above,
including `csv`. The ten demo clips and their manifest are already included in
`samples/library/`; you do not need a Freesound account to use the bundled clips.
Source links, licenses, and processing details are in
[the library credits](samples/library/CREDITS.md).

Start with a bundled song:

```sh
dune exec bin/main.exe -- samples/library/audio/712772.wav --every 30 --recommend
```

The normal analysis table is printed first, followed by up to three matches.
`--every 30` reduces the number of table rows; it does not change the features
or ranking. For this input, the recommendation section is:

```text
Closest songs (smaller distance means closer band proportions):
1. Evening Chores by mochadaddy [id=712772]  distance=0.000000
2. Upbeat Background Music by Seth_Makes_Sounds [id=696111]  distance=0.016047
3. Orchestral_Song_Short4.wav by bainmack [id=567196]  distance=0.016261
```

The first result is a self-match because this input is also a library song.
For your own song, replace the input path with its actual location. Quote paths
containing spaces. For example, if `My Song.mp3` is in your Music folder:

```sh
dune exec bin/main.exe -- "$HOME/Music/My Song.mp3" --every 30 --recommend
```

Your input can stay anywhere on your computer; it does not need to be copied
into the library. Supported WAV files load directly. MP3, M4A, AAC, FLAC, and OGG
input require FFmpeg.

To select a custom library, replace `--recommend` with `--library` followed by
the path to its manifest. For example, this explicitly selects the bundled one:

```sh
dune exec bin/main.exe -- samples/sine440_stereo.wav --every 30 --library samples/library/manifest.csv
```

Both flags can also be used together. Library audio paths are relative to the
working directory, so run from the project root for the bundled manifest.
An empty library prints a message; silence produces no recommendations.
Missing audio files and invalid manifests produce an error and exit status 1.

### Test recommendation quality with outside songs

Keep evaluation songs outside the library manifest so they cannot recommend
themselves. A convenient local location is
`$HOME/Downloads/soundscape-evaluation/`, outside the Git repository. Keep
original downloads in its `originals/` folder and converted clips in `audio/`.

For a first comparison, use the same duration and format as the library:
30 seconds, mono, 44,100 Hz, 16-bit PCM WAV. The following commands assume you
have saved an original as `originals/test-song.mp3`; replace that filename with
your actual download before running them:

```sh
mkdir -p "$HOME/Downloads/soundscape-evaluation/audio"
ffmpeg -n -nostdin -i "$HOME/Downloads/soundscape-evaluation/originals/test-song.mp3" \
  -t 30 -vn -ac 1 -ar 44100 -c:a pcm_s16le \
  "$HOME/Downloads/soundscape-evaluation/audio/test-song.wav"
dune exec bin/main.exe -- "$HOME/Downloads/soundscape-evaluation/audio/test-song.wav" --every 30 --recommend
```

Try several inputs with different instrumentation. Record their top three
matches and distances, then listen to the inputs and suggested clips to compare
bass presence and brightness. The displayed time table contains individual
processed frames, rather than the song-wide feature vector used for ranking.
The local evaluation files can remain outside Git; do not add them to the
candidate manifest while evaluating them.

For automated validation, run `dune test --force`. The recommendation tests cover
feature extraction, identical vectors having distance zero, hand-calculated
distances, symmetry, closest-song ordering, ties, limits, and library errors.

### Feature extraction and ranking

`Recommend.summarize` turns raw `Analysis.frame` values into one feature vector
with `bass`, `mid`, and `treble` proportions. It averages each band's levels
across the song, then divides the three means by their sum. For example, mean
levels of `(3, 2, 1)` become `(0.5, 0.3333, 0.1667)`. Nonzero vectors sum to 1;
empty or silent inputs produce `(0, 0, 0)`. Common volume scaling does not
change the proportions. Timestamps and peak frequencies are excluded.

`Recommend.of_audio` runs `Track.raw`, which calls FFT and Analysis, before
summarizing. It uses raw levels before display smoothing. `Recommend.of_file`
loads a song with `Audio.load` and returns either its features or an
`Audio.error`. For example, from OCaml code:

```ocaml
match Recommend.of_file "samples/library/audio/712772.wav" with
| Ok features ->
    Printf.printf "bass=%.3f mid=%.3f treble=%.3f\n"
      features.bass features.mid features.treble
| Error error -> prerr_endline (Audio.error_to_string error)
```

These features use Analysis's existing average magnitudes, not band energy.
The Hann window applied before the FFT keeps leakage from inflating the bass
band, but the bands still have different widths. Results compare these three band proportions. Genre, melody, or personal taste are not measured.

`Recommend.distance` calculates Euclidean distance between two feature vectors:
`sqrt((bass1-bass2)^2 + (mid1-mid2)^2 + (treble1-treble2)^2)`. Identical vectors
have distance zero, and smaller distances indicate closer band proportions.
Distances are not percentages.

`Recommend.load_library` reads the manifest using the `csv` package and analyzes
each listed song once per call. Required columns are `id`, `title`, `creator`,
and `file`, in any order. Extra columns are retained in the manifest but ignored
by the loader. CSV quoting is supported, and song IDs must be unique. A missing
or malformed manifest or an audio-loading failure produces a readable error
rather than silently omitting songs.

`Recommend.recommend query library` compares the query against every library
vector and returns up to three matches by default. Pass `~limit:n` to request
another number. Ties retain manifest order; an empty library returns no matches.
If the input itself belongs to the library, it remains eligible for a zero-distance
self-match. The CLI reuses the input's raw frames for feature extraction, prints
the recommendations after the table/CSV output, and gives no recommendations
when the input has no bass, mid, or treble content.

## Project Structure

- `lib/`: audio decoding (`Audio`), Fourier transforms (`Fft`), frequency-band analysis (`Analysis`), the complete processing pipeline (`Track`), song feature extraction (`Recommend`), and visualization (`Visuals`).
- `bin/`: the command-line entry point, `main.ml`.
- `test/`: the audio, FFT, analysis, pipeline, and recommendation tests configured in `test/dune`.
- `samples/`: WAV and MP3 fixtures used by tests and example commands.

## Troubleshooting
 
- `Unbound module Raylib`: install the package with `opam install raylib`, run `eval $(opam env)`, and add `raylib` to the `libraries` field in `lib/dune`.
- `Unbound module OUnit2`: run `opam install ounit2`.
- `Library "csv" not found`: run `opam install csv` and `eval $(opam env)`.
- `git` or `ffmpeg` not recognized on Windows: reopen the terminal (or VS Code) after installing so the PATH refreshes.
