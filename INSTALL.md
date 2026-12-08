# INSTALL

These steps take you from downloading the code to running the program and its tests.
Run every command from the **project root**, the folder that contains `dune-project`.

## Supported setup

- **Operating systems:** Linux (Ubuntu or Debian), macOS, and Windows through WSL 2 (Ubuntu).
  Native Windows is not supported for the build because the Raylib bindings are hard to build there.
- **OCaml:** 4.14 or newer, with Dune 3.0 or newer.
- **Tested on:** a fresh clone and a fresh OPAM switch by Suhana Kumar (not the author of these instructions), on macOS 15.7.4 (Apple Silicon), OCaml 4.14.2, dune 3.21.1. All tests passed and every example in step 7 behaved as described. Also used by the author on Ubuntu 26.04.1 under WSL 2, OCaml 5.3.0, dune 3.24.2.

## 1. Get the code

```sh
git clone https://github.com/naishasrivastava/cs3110project.git
cd cs3110project
```

If you received a zip file instead, unzip it and `cd` into the folder that contains `dune-project`.

## 2. Install system dependencies

`ffmpeg` is needed for MP3, M4A, AAC, FLAC, and OGG input. Plain WAV files work without it,
and the MP3 tests print `SKIP` if it is missing.

Ubuntu or Debian (and WSL):

```sh
sudo apt update
sudo apt install ffmpeg opam pkg-config libgl1-mesa-dev libx11-dev libxrandr-dev libxi-dev libxcursor-dev libxinerama-dev
```

macOS with Homebrew:

```sh
brew install opam ffmpeg pkg-config
```

The graphics libraries are needed for the `raylib` OCaml package. On macOS and Windows (WSL) no extra
graphics packages are needed beyond the ones above.

## 3. Create a fresh OPAM switch and install the OCaml packages

```sh
opam init            # first time only; accept the defaults
opam switch create cs3110project 4.14.2
eval $(opam env --switch=cs3110project)
opam install dune ounit2 raylib csv
```

The packages are `dune` (build), `ounit2` (tests), `csv` (reads the recommendation library),
and `raylib` (the visualization window).
If `opam install raylib` fails, install the system graphics libraries in step 2 and run it again.

## 4. Get the data

Nothing needs to be downloaded or set up. The small test sounds are in `samples/`,
and the ten demo songs and their manifest for recommendations are in `samples/library/`
(sources and licenses are listed in `samples/library/CREDITS.md`).
The program uses no external service, account, or password.

## 5. Build

```sh
dune build
```

This should finish with no errors.

## 6. Run the tests

```sh
dune test --force
```

All six test programs (audio, FFT, analysis, pipeline, recommend, visuals) should finish with no `FAIL` lines
and a zero exit status. If `ffmpeg` is missing, you will see some `SKIP` lines for the MP3 checks; install
`ffmpeg` and run again to run them. The tests need no display or sound card.

## 7. Try it

### Analyze a sound

```sh
dune exec bin/main.exe -- samples/sine440_stereo.wav --every 0.5
```

`sine440_stereo.wav` is a 3-second 440 Hz tone. You should see a table with one row every half second.
The `mid` column is the highest in every row, `dominant` says `mid`, and `peak_hz` is about 430.7
(the FFT bin closest to 440 Hz).

To save every analysis frame to a file:

```sh
dune exec bin/main.exe -- samples/bass_then_treble.mp3 --csv frames.csv
```

`bass_then_treble.mp3` plays a low tone and then a high tone. The table shows `bass` as the dominant band
in the first half and `treble` in the second half. `frames.csv` has the columns `time,bass,mid,treble,peak_hz`.

### Get song recommendations

```sh
dune exec bin/main.exe -- samples/library/audio/712772.wav --every 30 --recommend
```

After the table, the program prints the three closest songs in the demo library. The first is the song itself
with `distance=0.000000`, followed by two other songs with small distances.

### Open the visualization

```sh
dune exec bin/main.exe -- samples/library/audio/722381.wav --visualize
```

A window opens and plays the song. Three shapes (bass, mid, treble) move with the music.
This needs a display, and audio playback needs a sound device. On WSL 2 with Windows 11 this works through WSLg.

| Key | What it does |
| --- | --- |
| `P` | Cycle the Ocean, Sunset, and Neon palettes |
| `S` | Switch between Circles and Bars |
| `Up` / `Down` | Increase or decrease intensity |
| `Space` | Pause or resume |
| `F` | Toggle fullscreen |
| `Esc` | Quit |

### Your own song

```sh
dune exec bin/main.exe -- "path/to/My Song.mp3" --every 5 --recommend
dune exec bin/main.exe -- "path/to/My Song.mp3" --visualize
```

The file can be anywhere on your computer. Quote paths that contain spaces.
