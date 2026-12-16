# yt-dlp GUI

A desktop app for [yt-dlp](https://github.com/yt-dlp/yt-dlp), shipped as **one file that runs on Windows, macOS
and Linux**, on x86_64 and ARM64. It is written in Scala with [scalaui](https://github.com/lolgab/scalaui) and built
with [Cosmopolitan libc](https://github.com/jart/cosmopolitan) into an
[Actually Portable Executable](https://justine.lol/ape.html). There is no installer and no runtime to set up.

This is an unofficial front end. It is not affiliated with the yt-dlp project.

![Downloads page](docs/downloads.png)

## Download and run

Get `yt-dlp-gui.com` from the [latest release](https://github.com/lolgab/yt-dlp-gui/releases/latest).

| OS | How to start it |
|---|---|
| Windows | Double-click `yt-dlp-gui.com`. You can also rename it to `yt-dlp-gui.exe`. |
| macOS | `sh ./yt-dlp-gui.com` in Terminal. If you downloaded it with a browser, run `xattr -d com.apple.quarantine yt-dlp-gui.com` first. |
| Linux | `chmod +x yt-dlp-gui.com && ./yt-dlp-gui.com`. If your shell refuses it, use `sh ./yt-dlp-gui.com`. |

On first start, open **Settings**. If yt-dlp, ffmpeg or Deno are missing, one click downloads each into the app's
folder:

- **yt-dlp** comes from its GitHub releases.
- **ffmpeg** comes from [yt-dlp/FFmpeg-Builds](https://github.com/yt-dlp/FFmpeg-Builds) on Windows and Linux, and
  from [martin-riedl.de](https://ffmpeg.martin-riedl.de) on macOS.
- **Deno** comes from its GitHub releases.

Programs you already installed (with Homebrew, apt, winget, scoop or pip) are found automatically.

## Features

**Downloading**
- Paste one or many links, drop a text file of links, or import a list (`File › Import URLs`).
- Type words instead of a link to search YouTube, SoundCloud, Bilibili or Niconico, then tick the results you want.
- **Analyze** shows the title, thumbnail, channel, length, date and views, then tabs for:
  - **Formats**: every format, sortable, with codecs, sizes and bit rates. Pick one to download exactly that; a
    video-only format gets the best audio merged in.
  - **Items**: for playlists and channels, with thumbnails, All / None / Invert and the total length.
  - **Chapters**: tick chapters to download only those parts.
  - **Trim**: download a time range only.
  - **Subtitles**: the available languages, which you can click to select.
  - **Details**: the description.
- A queue with a limit on parallel downloads, and per-item progress, speed, ETA and the current step (merging,
  extracting audio, cutting sponsors…). Stop, resume, retry, open, or show in the folder. Each item keeps its log
  and can copy its exact yt-dlp command.
- When the window gets focus with a new link on the clipboard, the app offers to download it.
- A desktop notification when a download ends while the window is in the background (macOS, and Linux with
  `notify-send`).
- History of finished downloads, with search, open, show in folder and download again.

**Options**: every yt-dlp feature, in two layers
- Pages for the common choices, each with explanations and the yt-dlp flag in its tooltip:
  - **Format**: video or audio; resolution, container, codec, frame rate, SDR; audio format and quality; custom `-f`
    and `-S`; all audio tracks; live streams from the start; waiting for premieres.
  - **Subtitles**: normal and automatic subtitles, languages, format, conversion, embedding, subtitles only.
  - **Metadata**: embed metadata, cover art, chapters and info JSON; save the thumbnail, description, info JSON,
    comments and an internet shortcut; xattrs; metadata parsing.
  - **Chapters & SponsorBlock**: remove or mark SponsorBlock categories, split by chapter, remove chapters by name,
    download sections, precise cuts.
  - **Playlists & filters**: item ranges, order, dates, file sizes, match filters, age limit, a download archive
    to skip what you already have, lazy playlists.
  - **Download**: speed limit, parallel fragments, retries, sleep intervals, chunk size, aria2c and other external
    downloaders.
  - **Network**: proxy, browser impersonation, IPv4/IPv6, geo bypass, user agent, headers, extractor arguments,
    YouTube's challenge solver.
  - **Sign in**: cookies from a browser or a cookies file, user name, `.netrc`, video password, TV provider.
  - **Files**: file name templates with presets, a temporary folder, safe file names, overwrite rules, file dates.
  - **Post-processing**: remux, re-encode, post-processor arguments, `--exec`, fixups.
- **All yt-dlp options**: every option of the installed yt-dlp, read from `yt-dlp --help` and searchable. Tick an
  option and type its value. New yt-dlp versions show their new options here with no app update.
- **Profiles**: named sets of options. The built-in ones are Best video, MP4 1080p, MP4 720p, Music MP3, Music
  album, Podcast, No sponsors, Archive a channel and Subtitles only. Save your own, and switch between them from the
  Downloads page.
- A live preview of the yt-dlp command your options produce.

**Programs**
- Download, update (stable or nightly) and auto-update yt-dlp. Download ffmpeg and Deno.
- Errors with a known fix get a hint: sign-in checks point to browser cookies, missing formats on YouTube point to
  Deno, and so on.

| | |
|---|---|
| ![Options](docs/options.png) | ![All options](docs/all-options.png) |
| ![Settings](docs/settings.png) | ![Light theme](docs/downloads-light.png) |

## Where things are stored

Settings, profiles (`profiles/`), history (`history.tsv`), the download archive (`archive.txt`) and downloaded
programs (`bin/`) live in:

- Windows: `%APPDATA%\yt-dlp-gui`
- macOS: `~/Library/Application Support/yt-dlp-gui`
- Linux: `$XDG_CONFIG_HOME/yt-dlp-gui`, or `~/.config/yt-dlp-gui` if that is not set

Passwords are not saved; use cookies from your browser instead.

## Building

You need [scalino](https://github.com/lolgab/scalino) 0.0.40 or later (`brew install lolgab/tap/scalino`).

```sh
./build.sh                     # out/yt-dlp-gui.com, for every OS and CPU
scalino package . -o out/app   # a native binary for this machine only, faster to build
scalino compile .              # type-check only
```

Two options help when you change the app:

```sh
out/app --screenshot shot.png [download|options|sponsorblock|all|history|settings|chapters] [--light]
out/app --selftest <url> <folder> [--ffmpeg] [--deno] [--info-only] [key=value ...]
```

`--screenshot` draws the window with sample data into a PNG, without opening a window and without touching your
settings. `--selftest` finds or downloads the programs, analyzes the URL and downloads it through the app's own code,
printing what the window would show. `key=value` sets options from `src/Options.scala`, for example
`mode=audio afmt=mp3 sbRemove=sponsor`.

| File | What it does |
|---|---|
| `src/Gui.scala` | Window state, sidebar, actions: analyze, queue, clipboard, history |
| `src/DownloadView.scala` | The Downloads page: link field, info card with tabs, queue |
| `src/OptionsView.scala` | Option pages, All options, profiles, command preview |
| `src/HistoryView.scala`, `src/SettingsView.scala` | The other pages |
| `src/Options.scala` | Every curated option and how it becomes yt-dlp arguments |
| `src/Help.scala` | Parses `yt-dlp --help` |
| `src/YtDlp.scala` | Running yt-dlp: info JSON, download jobs, progress parsing |
| `src/Tools.scala` | Downloading yt-dlp, ffmpeg and Deno |
| `src/Sys.scala` | OS detection at run time, paths, processes, notifications |
| `src/Settings.scala`, `src/History.scala` | Storage |

Progress comes from yt-dlp's `--progress-template` and `--print` hooks, one line per update, so no output is
screen-scraped. On Windows, Cosmopolitan shows paths as `/c/Users/…`. The app converts them where yt-dlp reads or
writes paths.

CI (`.github/workflows/ci.yml`) builds the single file on Linux, then runs it on Linux x86_64 and ARM64, Windows and
Intel macOS. There it downloads yt-dlp, ffmpeg and Deno, downloads a video and renders a screenshot. Pushing a `v*` tag
publishes a release.

## Known issues

- The x86_64 half of the executable, which runs on Windows and Intel Macs, sometimes crashes inside the Scala Native
  runtime. CI saw it in about 1 of 15 headless self-test runs, right after a child process ended: a SIGSEGV on
  Windows, a bus error on an Intel Mac. Linux x86_64 and all ARM64 runs have not shown it. If the window closes
  unexpectedly, start it again; downloads that were interrupted resume. Reports with the console output help.
- Windows has no desktop notifications yet, and cancelling a download there ends yt-dlp with `taskkill`.
- Passwords cannot be typed hidden and are not saved. Use cookies from your browser.

## License

[GPL-3.0-or-later](LICENSE). The app runs yt-dlp, ffmpeg and Deno as separate programs, under their own licenses. See
[THIRD_PARTY.md](THIRD_PARTY.md) for what is compiled into the executable.
