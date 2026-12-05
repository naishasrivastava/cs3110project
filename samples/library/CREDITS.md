# Demo music library credits

This collection provides music excerpts for Soundscape's recommendation library.
The audio was created by the contributors below, not by the project team.
Each linked Freesound page listed **CC0 1.0 Universal** when checked on
December 5, 2026. See the [CC0 dedication](https://creativecommons.org/publicdomain/zero/1.0/).

| ID | Original title | Creator | Source |
| --- | --- | --- | --- |
| 712772 | Evening Chores | mochadaddy | [Freesound](https://freesound.org/people/mochadaddy/sounds/712772/) |
| 548171 | Acoustic Jazz Loop.wav | BaDoink | [Freesound](https://freesound.org/people/BaDoink/sounds/548171/) |
| 696111 | Upbeat Background Music | Seth_Makes_Sounds | [Freesound](https://freesound.org/people/Seth_Makes_Sounds/sounds/696111/) |
| 853609 | F Standard Stoner Metal Track | soundfinder7 | [Freesound](https://freesound.org/people/soundfinder7/sounds/853609/) |
| 717168 | FUNK IT | Mad Gravity Studio (MadGravityStudio) | [Freesound](https://freesound.org/people/MadGravityStudio/sounds/717168/) |
| 687363 | Soulja Unit - Faded Empires (2021) | SouljaUnit | [Freesound](https://freesound.org/people/SouljaUnit/sounds/687363/) |
| 683457 | Dope Video Game Boss Music | Seth_Makes_Sounds | [Freesound](https://freesound.org/people/Seth_Makes_Sounds/sounds/683457/) |
| 684511 | Simple Game Music Loop | Seth_Makes_Sounds | [Freesound](https://freesound.org/people/Seth_Makes_Sounds/sounds/684511/) |
| 567196 | Orchestral_Song_Short4.wav | bainmack | [Freesound](https://freesound.org/people/bainmack/sounds/567196/) |
| 722381 | Recuperatio | Vrymaa | [Freesound](https://freesound.org/people/Vrymaa/sounds/722381/) |

## Processing and file paths

Each bundled clip contains the first 30 seconds of its source recording,
converted with FFmpeg to mono, 44,100 Hz, 16-bit PCM WAV. Files are named
with their Freesound IDs, such as `audio/712772.wav`. The collection occupies
approximately 26.5 MB. Original downloads are kept outside the repository.

`manifest.csv` contains one row per clip, including its title, creator, path,
source URL, license, source start time, and excerpt duration. Its `file` paths
are relative to the project root; run the application from that directory.
The timing columns refer to seconds in the original source recording.
