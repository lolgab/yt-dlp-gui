# Third-party software

`yt-dlp-gui.com` contains code from these projects. Their licenses are compatible with the GPL-3.0-or-later license
of this app.

| Component | License |
|---|---|
| [scalaui](https://github.com/lolgab/scalaui) | MIT |
| [Scala 3 standard library](https://github.com/scala/scala3) | Apache-2.0 |
| [Scala Native](https://github.com/scala-native/scala-native) runtime and javalib | Apache-2.0 / BSD-3-Clause |
| [Cosmopolitan libc](https://github.com/jart/cosmopolitan) | ISC |
| Inter, Noto Sans, JetBrains Mono fonts (bundled by scalaui) | SIL Open Font License 1.1 |
| Hack font (bundled by scalaui) | MIT / Bitstream Vera License |

The license texts of the fonts are embedded next to them in the executable.

The app does not include yt-dlp, ffmpeg or Deno. It runs them as separate programs, which you install or which the
app downloads on request from their official sources:

| Program | License |
|---|---|
| [yt-dlp](https://github.com/yt-dlp/yt-dlp) | Unlicense |
| [FFmpeg](https://ffmpeg.org) builds from yt-dlp/FFmpeg-Builds and martin-riedl.de | GPL |
| [Deno](https://github.com/denoland/deno) | MIT |
