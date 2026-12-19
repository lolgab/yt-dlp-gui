// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

/** How an option is shown, and the yt-dlp arguments it adds. An empty `flag` adds nothing by itself:
  * [[Options.args]] reads those options directly. */
enum Kind:
  /** A checkbox that adds `flag` when on. */
  case Flag(flag: String)
  /** A text field that adds `flag value` when not empty. A `secret` one (a password) is shown as bullets, never saved
    * and masked in the command lines the app shows. */
  case Text(flag: String, hint: String = "", width: Double = 260, mono: Boolean = false, secret: Boolean = false)
  /** A combo box of (value, label) pairs; the empty value adds nothing. */
  case Choice(flag: String, choices: Seq[(String, String)])
  /** A file or folder path with a Choose… button. */
  case PathField(flag: String, folder: Boolean, hint: String = "")
  /** Checkboxes whose values are joined with commas into one argument. */
  case Multi(flag: String, choices: Seq[(String, String)])

/** One option of the Options page. `when` hides it when it does not apply. */
final case class Opt(key: String, label: String, kind: Kind, help: String = "", default: String = "",
    ffmpeg: Boolean = false, when: Opts => Boolean = _ => true)

final case class Section(title: String, icon: scalaui.ui.Icon, intro: String, opts: Seq[Opt])

/** The option values: keys of [[Options.all]] plus `raw:<flag>` entries from the All options list. */
final case class Opts(values: Map[String, String]):
  def apply(key: String): String = values.getOrElse(key, Options.defaults.getOrElse(key, ""))
  def on(key: String): Boolean = apply(key) == "true"
  def has(key: String): Boolean = values.contains(key)
  def remove(key: String): Opts = Opts(values - key)
  def set(key: String, v: String): Opts =
    val default = Options.defaults.getOrElse(key, if key.startsWith("raw:") then "\u0000" else "")
    if v == default || (v == "false" && default.isEmpty) then Opts(values - key)
    else Opts(values.updated(key, v))
  def raw: Seq[(String, String)] = values.toSeq.collect { case (k, v) if k.startsWith("raw:") => k.drop(4) -> v }.sortBy(_._1)
  def audio: Boolean = apply("mode") == "audio"
  def video: Boolean = !audio

object Opts:
  val empty: Opts = Opts(Map.empty)

object Options:
  import scalaui.ui.Icons

  private val sponsorCategories = Seq(
    "sponsor" -> "Sponsor", "intro" -> "Intro", "outro" -> "Outro (credits)", "selfpromo" -> "Self promotion",
    "preview" -> "Preview / recap", "filler" -> "Filler", "interaction" -> "Like and subscribe reminders",
    "music_offtopic" -> "Non-music in music videos", "hook" -> "Hook / greetings")

  val resolutions: Seq[(String, String)] = Seq("" -> "Best available", "4320" -> "Up to 8K (4320p)", "2160" -> "Up to 4K (2160p)",
    "1440" -> "Up to 1440p", "1080" -> "Up to 1080p", "720" -> "Up to 720p", "480" -> "Up to 480p", "360" -> "Up to 360p",
    "240" -> "Up to 240p", "144" -> "Up to 144p")
  val containers: Seq[(String, String)] = Seq("" -> "Any container", "mp4" -> "MP4", "mkv" -> "MKV", "webm" -> "WebM", "mov" -> "MOV")
  val audioFormats: Seq[(String, String)] = Seq("best" -> "Original (no conversion)", "mp3" -> "MP3", "m4a" -> "M4A (AAC)",
    "opus" -> "Opus", "flac" -> "FLAC", "wav" -> "WAV", "alac" -> "ALAC", "vorbis" -> "Vorbis", "aac" -> "AAC")
  val audioQualities: Seq[(String, String)] = Seq("0" -> "Best (VBR 0)", "2" -> "High (VBR 2)", "5" -> "Medium (VBR 5)",
    "320K" -> "320 kbit/s", "256K" -> "256 kbit/s", "192K" -> "192 kbit/s", "128K" -> "128 kbit/s", "96K" -> "96 kbit/s")
  val browsers: Seq[(String, String)] = Seq("" -> "None", "chrome" -> "Chrome", "firefox" -> "Firefox", "safari" -> "Safari",
    "edge" -> "Edge", "brave" -> "Brave", "chromium" -> "Chromium", "opera" -> "Opera", "vivaldi" -> "Vivaldi", "whale" -> "Whale")
  val templates: Seq[(String, String)] = Seq(
    "%(title)s [%(id)s].%(ext)s" -> "Title [id]",
    "%(title)s.%(ext)s" -> "Title",
    "%(uploader)s - %(title)s.%(ext)s" -> "Uploader - Title",
    "%(uploader)s/%(title)s [%(id)s].%(ext)s" -> "Uploader folder / Title [id]",
    "%(upload_date>%Y-%m-%d)s %(title)s [%(id)s].%(ext)s" -> "Date Title [id]",
    "%(playlist_title|Videos)s/%(playlist_index|00)03d - %(title)s.%(ext)s" -> "Playlist folder / 001 - Title",
    "%(artist,uploader)s/%(album,playlist_title|Singles)s/%(track_number,playlist_index|00)02d %(track,title)s.%(ext)s" ->
      "Music: Artist / Album / 01 Track")

  val sections: Seq[Section] = Seq(
    Section("Format", Icons.layers, "What to download. A format picked in the format table of a link overrides these.", Seq(
      Opt("mode", "Download", Kind.Choice("", Seq("video" -> "Video and audio", "audio" -> "Audio only")), default = "video"),
      Opt("res", "Resolution", Kind.Choice("", resolutions), "The highest resolution to download.", when = _.video),
      Opt("container", "Container", Kind.Choice("", containers),
        "Prefer this container and merge or remux into it (--merge-output-format, --remux-video).", when = _.video, ffmpeg = true),
      Opt("vcodec", "Video codec", Kind.Choice("", Seq("" -> "Any (best)", "h264" -> "H.264 (most compatible)", "h265" -> "H.265 / HEVC",
        "vp9" -> "VP9", "av01" -> "AV1")), "Preferred video codec; others are used when it is not available (-S vcodec).", when = _.video),
      Opt("fps", "Frame rate", Kind.Choice("", Seq("" -> "Highest", "30" -> "Up to 30 fps", "60" -> "Up to 60 fps")), when = _.video),
      Opt("hdr", "Prefer SDR over HDR", Kind.Flag(""), "Avoid HDR formats, which look washed out on many screens.", when = _.video),
      Opt("single", "Single file only (no merging)", Kind.Flag(""),
        "Download a format that already has video and audio, so ffmpeg is not needed. Often lower quality.", when = _.video),
      Opt("afmt", "Audio format", Kind.Choice("", audioFormats), "Convert the audio into this format (-x --audio-format).",
        default = "mp3", when = _.audio),
      Opt("aq", "Audio quality", Kind.Choice("", audioQualities), "VBR level or bit rate (--audio-quality).", default = "0",
        when = o => o.audio && o("afmt") != "best"),
      Opt("keepVideo", "Keep the video file too", Kind.Flag("-k"), "Keep the downloaded video after extracting the audio.",
        when = _.audio),
      Opt("customFormat", "Format selector", Kind.Text("", "bv*+ba/b", mono = true),
        "A yt-dlp -f expression; replaces the choices above."),
      Opt("customSort", "Format sorting", Kind.Text("", "res,fps,vcodec:h264", mono = true), "A -S expression, applied after the choices above."),
      Opt("audioMulti", "Merge all audio tracks", Kind.Flag("--audio-multistreams"), "Keep every audio language in one file.", ffmpeg = true,
        when = _.video),
      Opt("checkFormats", "Check that formats can be downloaded", Kind.Flag("--check-formats")),
      Opt("freeFormats", "Prefer free formats (WebM, Opus)", Kind.Flag("--prefer-free-formats")),
      Opt("liveStart", "Live streams: download from the start", Kind.Flag("--live-from-start")),
      Opt("waitVideo", "Wait for scheduled streams (seconds)", Kind.Text("--wait-for-video", "60", 80),
        "Retry every so many seconds until a scheduled stream or premiere starts."))),
    Section("Subtitles", Icons.typography, "Subtitles are saved next to the video or embedded into it.", Seq(
      Opt("subs", "Download subtitles", Kind.Flag("--write-subs")),
      Opt("autoSubs", "Include automatic subtitles", Kind.Flag("--write-auto-subs"), "Machine generated captions, such as YouTube's."),
      Opt("subLangs", "Languages", Kind.Text("--sub-langs", "en.*,de", 200), "Comma separated, regex allowed; \"all\" for every language.",
        default = "en.*", when = o => o.on("subs") || o.on("autoSubs")),
      Opt("subFormat", "Preferred format", Kind.Choice("--sub-format", Seq("" -> "Best", "srt/best" -> "SRT", "vtt/best" -> "VTT",
        "ass/best" -> "ASS")), when = o => o.on("subs") || o.on("autoSubs")),
      Opt("convertSubs", "Convert to", Kind.Choice("--convert-subs", Seq("" -> "Keep", "srt" -> "SRT", "vtt" -> "VTT", "ass" -> "ASS",
        "lrc" -> "LRC")), ffmpeg = true, when = o => o.on("subs") || o.on("autoSubs")),
      Opt("embedSubs", "Embed into the video", Kind.Flag("--embed-subs"), "MP4, MKV and WebM only.", ffmpeg = true,
        when = o => o.on("subs") || o.on("autoSubs")),
      Opt("subsOnly", "Subtitles only (skip the video)", Kind.Flag("--skip-download")))),
    Section("Metadata", Icons.tag, "Information written into the file or saved next to it.", Seq(
      Opt("embedMeta", "Embed metadata (title, artist, date…)", Kind.Flag("--embed-metadata"), default = "true", ffmpeg = true),
      Opt("embedThumb", "Embed thumbnail as cover art", Kind.Flag("--embed-thumbnail"), ffmpeg = true),
      Opt("embedChapters", "Embed chapter markers", Kind.Flag("--embed-chapters"), ffmpeg = true),
      Opt("embedInfo", "Embed the info JSON (MKV)", Kind.Flag("--embed-info-json"), ffmpeg = true),
      Opt("writeThumb", "Save the thumbnail as a file", Kind.Flag("--write-thumbnail")),
      Opt("convertThumb", "Thumbnail format", Kind.Choice("--convert-thumbnails", Seq("" -> "Keep", "jpg" -> "JPG", "png" -> "PNG",
        "webp" -> "WebP")), ffmpeg = true),
      Opt("writeDesc", "Save the description (.description)", Kind.Flag("--write-description")),
      Opt("writeInfo", "Save the info JSON (.info.json)", Kind.Flag("--write-info-json")),
      Opt("writeComments", "Save comments (into the info JSON)", Kind.Flag("--write-comments")),
      Opt("writeLink", "Save an internet shortcut", Kind.Flag("--write-link")),
      Opt("xattrs", "Write extended file attributes", Kind.Flag("--xattrs")),
      Opt("parseMeta", "Parse metadata", Kind.Text("--parse-metadata", "title:%(artist)s - %(track)s", 300, true),
        "FROM:TO: fill metadata fields from others."))),
    Section("Chapters & SponsorBlock", Icons.crop, "Cut parts of videos, using chapters or SponsorBlock's crowd-sourced segments.", Seq(
      Opt("sbRemove", "Remove segments", Kind.Multi("--sponsorblock-remove", sponsorCategories), ffmpeg = true,
        help = "Cut these SponsorBlock categories out of the video."),
      Opt("sbMark", "Mark as chapters", Kind.Multi("--sponsorblock-mark", sponsorCategories ++ Seq("poi_highlight" -> "Highlight",
        "chapter" -> "Chapters from SponsorBlock")), ffmpeg = true, help = "Add chapters for these categories."),
      Opt("sbApi", "SponsorBlock server", Kind.Text("--sponsorblock-api", "https://sponsor.ajay.app", 260)),
      Opt("splitChapters", "Split into one file per chapter", Kind.Flag("--split-chapters"), ffmpeg = true),
      Opt("removeChapters", "Remove chapters matching", Kind.Text("--remove-chapters", "(?i)intro|outro", 220, true), ffmpeg = true),
      Opt("sections", "Download only", Kind.Text("--download-sections", "*1:30-2:45 or a chapter regex", 260, true),
        "A time range such as *10:15-inf, or a chapter title regex. The Trim tab of a link sets this per download.", ffmpeg = true),
      Opt("keyframes", "Precise cuts (re-encode at cut points)", Kind.Flag("--force-keyframes-at-cuts"), ffmpeg = true))),
    Section("Playlists & filters", Icons.listNumbers, "Which items of a playlist or channel to download.", Seq(
      Opt("playlist", "Download the whole playlist", Kind.Flag(""), "When a link is a video inside a playlist."),
      Opt("items", "Items", Kind.Text("-I", "1:10,15,-5::", 200, true), "Indices and ranges, e.g. 1-3,7,-5:: for the last five."),
      Opt("reverse", "Newest last (reverse order)", Kind.Flag("--playlist-reverse")),
      Opt("random", "Random order", Kind.Flag("--playlist-random")),
      Opt("maxDownloads", "Stop after", Kind.Text("--max-downloads", "number of files", 140)),
      Opt("dateAfter", "Uploaded on or after", Kind.Text("--dateafter", "YYYYMMDD or today-2weeks", 200)),
      Opt("dateBefore", "Uploaded on or before", Kind.Text("--datebefore", "YYYYMMDD", 200)),
      Opt("minSize", "Smallest file", Kind.Text("--min-filesize", "50k", 100)),
      Opt("maxSize", "Largest file", Kind.Text("--max-filesize", "2G", 100)),
      Opt("matchFilter", "Match filter", Kind.Text("--match-filters", "duration>60 & !is_live", 300, true),
        "Only items matching this filter, e.g. !is_live, like_count>?100, title~='(?i)review'."),
      Opt("ageLimit", "Age limit", Kind.Text("--age-limit", "years", 80)),
      Opt("archive", "Skip items already downloaded", Kind.Flag(""),
        "Remember downloaded items in an archive file and skip them next time (--download-archive)."),
      Opt("archiveFile", "Archive file", Kind.PathField("", false, "the app's archive.txt"), when = _.on("archive")),
      Opt("breakExisting", "Stop at the first archived item", Kind.Flag("--break-on-existing"), when = _.on("archive")),
      Opt("lazy", "Process entries as they are received", Kind.Flag("--lazy-playlist"), "Faster start for large channels."),
      Opt("abortOnError", "Stop the playlist at the first error", Kind.Flag("--abort-on-error")))),
    Section("Download", Icons.download, "Speed, retries and how files are fetched.", Seq(
      Opt("rate", "Speed limit", Kind.Text("--limit-rate", "e.g. 2M (bytes per second)", 180)),
      Opt("throttled", "Restart below", Kind.Text("--throttled-rate", "100K", 120), "Re-extract when the speed drops below this."),
      Opt("fragments", "Parallel fragments", Kind.Choice("-N", ("" -> "1") +: (2 to 16).map(i => i.toString -> i.toString))),
      Opt("retries", "Retries", Kind.Text("-R", "10 or infinite", 120)),
      Opt("fragRetries", "Fragment retries", Kind.Text("--fragment-retries", "10", 120)),
      Opt("sleep", "Wait between downloads (seconds)", Kind.Text("--sleep-interval", "0", 80)),
      Opt("maxSleep", "Random wait up to (seconds)", Kind.Text("--max-sleep-interval", "", 80), when = _("sleep").nonEmpty),
      Opt("sleepRequests", "Wait between requests (seconds)", Kind.Text("--sleep-requests", "0", 80)),
      Opt("chunk", "HTTP chunk size", Kind.Text("--http-chunk-size", "10M", 100)),
      Opt("downloader", "External downloader", Kind.Choice("--downloader", Seq("" -> "Built-in", "aria2c" -> "aria2c", "axel" -> "axel",
        "curl" -> "curl", "ffmpeg" -> "ffmpeg", "wget" -> "wget"))),
      Opt("downloaderArgs", "Downloader arguments", Kind.Text("--downloader-args", "aria2c:-x 16 -k 1M", 260, true)),
      Opt("noPart", "Write directly to the file (no .part)", Kind.Flag("--no-part")),
      Opt("hlsTs", "Use MPEG-TS for HLS", Kind.Flag("--hls-use-mpegts")))),
    Section("Network", Icons.globe, "Proxies, geo restrictions and how yt-dlp looks to websites.", Seq(
      Opt("proxy", "Proxy", Kind.Text("--proxy", "socks5://127.0.0.1:1080", 260, true)),
      Opt("impersonate", "Impersonate a browser", Kind.Choice("--impersonate", Seq("" -> "No", "chrome" -> "Chrome", "edge" -> "Edge",
        "safari" -> "Safari", "firefox" -> "Firefox")), "Needs curl_cffi, which the yt-dlp release binaries include."),
      Opt("ipv", "IP version", Kind.Choice("", Seq("" -> "Automatic", "4" -> "IPv4 only", "6" -> "IPv6 only"))),
      Opt("geoBypass", "Geo bypass (fake X-Forwarded-For)", Kind.Text("--xff", "default, never or a country code", 220)),
      Opt("geoProxy", "Geo verification proxy", Kind.Text("--geo-verification-proxy", "", 260, true)),
      Opt("timeout", "Socket timeout (seconds)", Kind.Text("--socket-timeout", "20", 80)),
      Opt("sourceAddress", "Source address", Kind.Text("--source-address", "", 160)),
      Opt("userAgent", "User agent", Kind.Text("--user-agent", "", 300)),
      Opt("referer", "Referer", Kind.Text("--referer", "", 300)),
      Opt("headers", "Extra header", Kind.Text("--add-headers", "Name:Value", 260, true)),
      Opt("noCert", "Do not check TLS certificates", Kind.Flag("--no-check-certificates")),
      Opt("remoteEjs", "Allow fetching YouTube's challenge solver", Kind.Flag(""),
        "Lets yt-dlp download its JavaScript challenge solver from GitHub when it does not ship one (--remote-components ejs:github)."),
      Opt("extractorArgs", "Extractor arguments", Kind.Text("--extractor-args", "youtube:player_client=default,mweb", 300, true)))),
    Section("Sign in", Icons.lock, "For members-only, age-restricted or private videos. Cookies from a browser are the most reliable.", Seq(
      Opt("cookiesBrowser", "Cookies from browser", Kind.Choice("", browsers)),
      Opt("cookiesProfile", "Browser profile", Kind.Text("", "Default", 160), "Optional profile name or path.",
        when = _("cookiesBrowser").nonEmpty),
      Opt("cookiesFile", "Cookies file", Kind.PathField("--cookies", false, "cookies.txt in Netscape format")),
      Opt("username", "User name", Kind.Text("--username", "", 200)),
      Opt("password", "Password", Kind.Text("--password", "", 200, secret = true), "Not saved: asked again after a restart.",
        when = _("username").nonEmpty),
      Opt("netrc", "Use .netrc", Kind.Flag("--netrc")),
      Opt("videoPassword", "Video password", Kind.Text("--video-password", "", 200, secret = true),
        "For password-protected videos (Vimeo…). Not saved."),
      Opt("apMso", "TV provider", Kind.Text("--ap-mso", "provider id", 160)),
      Opt("apUser", "TV provider user", Kind.Text("--ap-username", "", 200)),
      Opt("apPassword", "TV provider password", Kind.Text("--ap-password", "", 200, secret = true), "Not saved.",
        when = _("apUser").nonEmpty))),
    Section("Files", Icons.folder, "Where files go and how they are named.", Seq(
      Opt("template", "File name", Kind.Text("", Settings.DefaultTemplate, 380, true), default = Settings.DefaultTemplate),
      Opt("tempDir", "Temporary folder", Kind.PathField("", true, "same as the download folder")),
      Opt("restrict", "ASCII-only file names", Kind.Flag("--restrict-filenames")),
      Opt("windowsNames", "Windows-compatible file names", Kind.Flag("--windows-filenames")),
      Opt("trim", "Shorten file names to (characters)", Kind.Text("--trim-filenames", "", 80)),
      Opt("overwrite", "Existing files", Kind.Choice("", Seq("" -> "Keep (skip)", "force" -> "Overwrite", "never" -> "Never overwrite anything"))),
      Opt("mtime", "Use the upload date as file date", Kind.Flag("--mtime")),
      Opt("noContinue", "Restart partial downloads", Kind.Flag("--no-continue")))),
    Section("Post-processing", Icons.sliders, "Converting and running commands after the download.", Seq(
      Opt("remux", "Remux video into", Kind.Text("--remux-video", "mp4 or mkv or webm>mkv/mp4", 220, true), ffmpeg = true,
        help = "Change the container without re-encoding."),
      Opt("recode", "Re-encode video into", Kind.Text("--recode-video", "mp4", 220, true), ffmpeg = true, help = "Slow."),
      Opt("ppa", "Post-processor arguments", Kind.Text("--postprocessor-args", "ffmpeg:-threads 4", 300, true)),
      Opt("fixup", "Fix up files", Kind.Choice("--fixup", Seq("" -> "Automatic", "never" -> "Never", "warn" -> "Only warn",
        "detect_or_warn" -> "Detect or warn", "force" -> "Force"))),
      Opt("exec", "Run a command after each file", Kind.Text("--exec", "echo {}", 320, true),
        "{} is replaced by the file path. Runs in a shell."),
      Opt("keepFragments", "Keep fragments", Kind.Flag("--keep-fragments")),
      Opt("noPostOverwrites", "Do not overwrite post-processed files", Kind.Flag("--no-post-overwrites")))))

  val all: Seq[Opt] = sections.flatMap(_.opts)
  val byKey: Map[String, Opt] = all.map(o => o.key -> o).toMap
  val defaults: Map[String, String] = all.collect { case o if o.default.nonEmpty => o.key -> o.default }.toMap
  /** Options that hold passwords: kept in memory only. */
  val secretKeys: Set[String] = all.collect { case Opt(k, _, Kind.Text(_, _, _, _, true), _, _, _, _) => k }.toSet
  /** Their yt-dlp flags, whose values command lines shown to the user mask. */
  val secretFlags: Set[String] = all.collect { case Opt(_, _, Kind.Text(f, _, _, _, true), _, _, _, _) => f }.toSet

  /** Flags this app passes itself; the All options list hides them. */
  val managed: Set[String] = Set("--help", "--version", "--update", "--no-update", "--update-to", "--quiet", "--no-quiet",
    "--no-warnings", "--simulate", "--no-simulate", "--newline", "--no-progress", "--progress", "--console-title",
    "--progress-template", "--progress-delta", "--print", "--dump-json", "--dump-single-json", "--list-formats", "--list-subs",
    "--list-thumbnails", "--list-extractors", "--extractor-descriptions", "--list-impersonate-targets", "--color", "--colors", "--no-colors",
    "--ffmpeg-location", "--paths", "--output", "--batch-file", "--no-batch-file", "--get-url", "--get-title", "--get-id",
    "--get-description", "--get-duration", "--get-filename", "--get-format", "--get-thumbnail", "--print-json", "--print-traffic",
    "--load-info-json", "--dump-user-agent", "--alias", "--config-locations", "--ignore-config", "--no-config-locations")

  /** The arguments for these options, without the URL, output folder and progress flags. */
  def args(o: Opts, ffmpeg: Boolean, format: Option[Format], archiveDefault: String): Seq[String] =
    val out = Seq.newBuilder[String]
    out ++= formatArgs(o, ffmpeg, format)
    out += (if o.on("playlist") then "--yes-playlist" else "--no-playlist")
    out ++= Seq("-o", if o("template").isEmpty then Settings.DefaultTemplate else o("template"))
    if o("tempDir").nonEmpty then out ++= Seq("-P", "temp:" + Sys.toNative(o("tempDir")))
    if o.on("archive") then
      out ++= Seq("--download-archive", Sys.toNative(if o("archiveFile").nonEmpty then o("archiveFile") else archiveDefault))
    if o("ipv") == "4" then out += "-4" else if o("ipv") == "6" then out += "-6"
    if o("overwrite") == "force" then out += "--force-overwrites" else if o("overwrite") == "never" then out += "-w"
    for opt <- all if opt.when(o) && (ffmpeg || !opt.ffmpeg) do
      val v = o(opt.key)
      opt.kind match
        case Kind.Flag(f) if f.nonEmpty && v == "true" => out += f
        case Kind.Text(f, _, _, _, _) if f.nonEmpty && v.trim.nonEmpty => out ++= Seq(f, v.trim)
        case Kind.Choice(f, _) if f.nonEmpty && v.nonEmpty => out ++= Seq(f, v)
        case Kind.PathField(f, _, _) if f.nonEmpty && v.nonEmpty => out ++= Seq(f, Sys.toNative(v))
        case Kind.Multi(f, _) if f.nonEmpty && v.nonEmpty => out ++= Seq(f, v)
        case _ => ()
    for (flag, v) <- o.raw do
      out += flag
      if v.nonEmpty then out ++= Sys.splitArgs(v)
    out.result()

  /** -f, -S and the audio extraction arguments. */
  def formatArgs(o: Opts, ffmpeg: Boolean, format: Option[Format]): Seq[String] =
    val sort = Seq.newBuilder[String]
    val out = Seq.newBuilder[String]
    if o.audio then
      val afmt = o("afmt")
      format match
        case Some(f) => out ++= Seq("-f", f.id)
        case None if o("customFormat").nonEmpty => out ++= Seq("-f", o("customFormat"))
        case None =>
          out ++= Seq("-f", afmt match
            case "m4a" | "aac" | "alac" => "ba[ext=m4a]/ba/b"
            case "opus" | "vorbis" => "ba[acodec=opus]/ba/b"
            case _ => "ba/b")
      if ffmpeg then
        out += "-x"
        if afmt != "best" then out ++= Seq("--audio-format", afmt, "--audio-quality", o("aq"))
    else
      val res = o("res")
      val c = o("container")
      if res.nonEmpty then sort += s"res:$res"
      if o("fps").nonEmpty then sort += s"fps:${o("fps")}"
      if o.on("hdr") then sort += "hdr:sdr"
      if o("vcodec").nonEmpty then sort += s"vcodec:${o("vcodec")}"
      c match
        case "mp4" | "mov" => sort += "ext:mp4:m4a"
        case "webm" => sort += "ext:webm:webm"
        case _ => ()
      format match
        case Some(f) => out ++= Seq("-f", f.selector(ffmpeg))
        case None if o("customFormat").nonEmpty => out ++= Seq("-f", o("customFormat"))
        case None if o.on("single") || !ffmpeg => out ++= Seq("-f", "b")
        case None => out ++= Seq("-f", "bv*+ba/b")
      if ffmpeg && c.nonEmpty then
        out ++= Seq("--merge-output-format", c)
        if c != "webm" then out ++= Seq("--remux-video", c)
    if o("customSort").nonEmpty then sort ++= o("customSort").split(",").map(_.trim).filter(_.nonEmpty)
    val s = sort.result()
    (if s.nonEmpty then Seq("-S", s.mkString(",")) else Nil) ++ out.result()

  /** Whether this choice needs ffmpeg to give what it promises. */
  def needsFfmpeg(o: Opts, format: Option[Format]): Boolean =
    if o.audio then o("afmt") != "best"
    else format.fold(!o.on("single") || o("container").nonEmpty)(f => f.hasVideo && !f.hasAudio)

  /** A one-line summary of the format choice, for the download card. */
  def summary(o: Opts): String =
    if o.audio then
      val f = audioFormats.find(_._1 == o("afmt")).fold(o("afmt"))(_._2)
      if o("afmt") == "best" then s"Audio · $f" else s"Audio · $f · ${audioQualities.find(_._1 == o("aq")).fold(o("aq"))(_._2)}"
    else
      Seq(resolutions.find(_._1 == o("res")).fold(o("res"))(_._2),
        if o("container").nonEmpty then o("container").toUpperCase else "",
        if o("vcodec").nonEmpty then o("vcodec") else "").filter(_.nonEmpty).mkString(" · ")
