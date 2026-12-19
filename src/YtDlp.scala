// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

import java.io.{BufferedReader, File, InputStreamReader}
import java.nio.charset.StandardCharsets
import scala.collection.mutable.ArrayBuffer

final case class Format(id: String, ext: String, resolution: String, height: Int, fps: Double, vcodec: String,
    acodec: String, size: Long, approx: Boolean, tbr: Double, note: String):
  def hasVideo: Boolean = vcodec != "none"
  def hasAudio: Boolean = acodec != "none"
  def kind: String = if hasVideo && hasAudio then "video + audio" else if hasVideo then "video only" else "audio only"
  /** The `-f` selector: a video-only format gets the best audio merged in when ffmpeg can merge. */
  def selector(ffmpeg: Boolean): String = if hasVideo && !hasAudio && ffmpeg then s"$id+ba/$id" else id
  def describe: String =
    s"$id · ${if hasVideo then resolution else "audio"} · $ext" + (if hasVideo && !hasAudio then " + best audio" else "")

/** An item of a playlist, channel or search. `index` counts from 1. */
final case class Entry(index: Int, url: String, title: String, uploader: String, duration: Double, thumbnail: String)

final case class Chapter(title: String, start: Double, end: Double)

final case class SubLang(code: String, name: String, auto: Boolean)

final case class MediaInfo(url: String, title: String, uploader: String, duration: Double, thumbnail: String,
    isPlaylist: Boolean, count: Int, extractor: String, formats: Vector[Format], entries: Vector[Entry] = Vector.empty,
    chapters: Vector[Chapter] = Vector.empty, subtitles: Vector[SubLang] = Vector.empty, uploadDate: String = "",
    views: Long = -1, isLive: Boolean = false, description: String = ""):
  def isSearch: Boolean = extractor.toLowerCase.contains("search")

object MediaInfo:
  def fromJson(url: String, j: Json): MediaInfo =
    val isPlaylist = j("_type").str.contains("playlist")
    val formats = j("formats").arr.flatMap { f =>
      val vcodec = f("vcodec").str.getOrElse("")
      val acodec = f("acodec").str.getOrElse("")
      val note = f("format_note").str.getOrElse("")
      val ext = f("ext").str.getOrElse("")
      // storyboards are image strips, not media
      if ext == "mhtml" || note.contains("storyboard") then None
      else
        val size = f("filesize").num.orElse(f("filesize_approx").num)
        Some(Format(
          id = f("format_id").str.getOrElse("?"),
          ext = ext,
          resolution = f("resolution").str.getOrElse(""),
          height = f("height").num.map(_.toInt).getOrElse(0),
          fps = f("fps").num.getOrElse(0.0),
          vcodec = if vcodec.isEmpty then "?" else vcodec,
          acodec = if acodec.isEmpty then "?" else acodec,
          size = size.map(_.toLong).getOrElse(-1L),
          approx = f("filesize").num.isEmpty,
          tbr = f("tbr").num.getOrElse(0.0),
          note = note))
    }.reverse // yt-dlp lists worst first
    val thumb = j("thumbnail").str.orElse {
      // playlists: the first entry's last (largest) thumbnail
      j("thumbnails").arr.lastOption.flatMap(_("url").str)
        .orElse(j("entries").arr.headOption.flatMap(_("thumbnails").arr.lastOption).flatMap(_("url").str))
    }
    def thumbOf(e: Json) = e("thumbnail").str.orElse(e("thumbnails").arr.lastOption.flatMap(_("url").str)).getOrElse("")
    val entries = j("entries").arr.zipWithIndex.map { (e, i) =>
      Entry(i + 1, e("url").str.orElse(e("webpage_url").str).orElse(e("id").str).getOrElse(""),
        e("title").str.getOrElse(e("id").str.getOrElse(s"Item ${i + 1}")),
        e("channel").str.orElse(e("uploader").str).getOrElse(""), e("duration").num.getOrElse(0.0), thumbOf(e))
    }
    val chapters = j("chapters").arr.map(c =>
      Chapter(c("title").str.getOrElse(""), c("start_time").num.getOrElse(0.0), c("end_time").num.getOrElse(0.0)))
    def langs(key: String, auto: Boolean) = j(key) match
      case Json.Obj(m) => m.toVector.map((code, v) => SubLang(code, v.arr.headOption.flatMap(_("name").str).getOrElse(code), auto))
      case _ => Vector.empty
    MediaInfo(
      url = url,
      title = j("title").str.getOrElse(url),
      uploader = j("uploader").str.orElse(j("channel").str).orElse(j("uploader_id").str).getOrElse(""),
      duration = j("duration").num.getOrElse(0.0),
      thumbnail = thumb.getOrElse(""),
      isPlaylist = isPlaylist,
      count = j("playlist_count").num.map(_.toInt).getOrElse(j("entries").arr.size),
      extractor = j("extractor_key").str.getOrElse(""),
      formats = formats,
      entries = entries,
      chapters = chapters,
      subtitles = (langs("subtitles", false) ++ langs("automatic_captions", true).filterNot(_.code.contains("-orig")))
        .sortBy(l => (l.auto, l.code)),
      uploadDate = j("upload_date").str.filter(_.length == 8).map(d => s"${d.take(4)}-${d.slice(4, 6)}-${d.drop(6)}").getOrElse(""),
      views = j("view_count").num.map(_.toLong).getOrElse(-1L),
      isLive = j("is_live").bool.contains(true),
      description = j("description").str.getOrElse(""))

enum JobState:
  case Queued, Running, Done, Failed, Cancelled

/** One download. The worker thread writes the volatile fields; the UI thread reads them every frame. */
final class Job(val id: Int, val url: String, val args: Seq[String], val program: String, initialTitle: String,
    initialThumbnail: String):
  @volatile var thumbnail: String = initialThumbnail
  @volatile var state: JobState = JobState.Queued
  @volatile var title: String = initialTitle
  @volatile var phase: String = "Waiting"
  @volatile var fraction: Double = -1
  @volatile var detail: String = ""
  @volatile var item: String = ""
  @volatile var error: String = ""
  /** Set by the UI once the finished download is in the history. */
  var recorded = false
  @volatile private var process: Process = null
  @volatile private var cancelled = false
  private val logLines = ArrayBuffer.empty[String]
  private val fileList = ArrayBuffer.empty[String]

  def log: Vector[String] = logLines.synchronized(logLines.toVector)
  def files: Vector[String] = fileList.synchronized(fileList.toVector)
  def active: Boolean = state == JobState.Queued || state == JobState.Running

  private def addLog(line: String): Unit = logLines.synchronized {
    logLines += line
    if logLines.size > 400 then logLines.remove(0, logLines.size - 400)
  }

  def cancel(): Unit =
    cancelled = true
    if state == JobState.Queued then state = JobState.Cancelled
    val p = process
    if p != null then
      // yt-dlp.exe is a launcher that runs a second process: end the whole tree
      if Sys.isWindows then
        try Sys.run("taskkill", Seq("/PID", p.pid().toString, "/T", "/F"))
        catch case _: Exception => ()
      p.destroy()

  def start(): Unit =
    state = JobState.Running
    phase = "Starting"
    Sys.background(s"job-$id") {
      try
        val p = Sys.start(program, args)
        process = p
        if cancelled then p.destroy()
        val r = new BufferedReader(new InputStreamReader(p.getInputStream, StandardCharsets.UTF_8))
        var line = r.readLine()
        while line != null do
          handle(line)
          line = r.readLine()
        val code = p.waitFor()
        state =
          if cancelled then JobState.Cancelled
          else if code == 0 then JobState.Done
          else JobState.Failed
        if state == JobState.Done then { phase = "Done"; fraction = 1 }
        else if state == JobState.Failed && error.isEmpty then error = s"yt-dlp exited with code $code"
      catch
        case e: Exception =>
          error = s"Could not run yt-dlp: ${e.getMessage}"
          state = JobState.Failed
    }

  private def handle(line: String): Unit =
    if line.startsWith("@@P ") then progress(line.substring(4))
    else if line.startsWith("@@THUMB ") then
      val t = line.substring(8).trim
      if t.startsWith("http") then thumbnail = t
    else if line.startsWith("@@PP ") then postprocess(line.substring(5))
    else if line.startsWith("@@FILE ") then
      val f = Sys.fromNative(line.substring(7).trim)
      fileList.synchronized(fileList += f)
      addLog("Saved " + f)
    else
      addLog(line)
      if line.startsWith("ERROR:") then error = line.stripPrefix("ERROR:").trim

  // status|downloaded|total|estimate|speed|eta|playlist_index|n_entries|title
  private def progress(s: String): Unit =
    val p = s.split("\\|", 9)
    if p.length < 9 then return
    def num(i: Int) = p(i).toDoubleOption.filter(v => !v.isNaN)
    val done = num(1)
    val total = num(2).orElse(num(3))
    phase = if p(0) == "finished" then "Downloaded" else "Downloading"
    fraction = (done, total) match
      case (Some(d), Some(t)) if t > 0 => (d / t).min(1)
      case _ => -1
    val parts = Seq(
      (done, total) match
        case (Some(d), Some(t)) => s"${Fmt.bytes(d)} of ${Fmt.bytes(t)}"
        case (Some(d), None) => Fmt.bytes(d)
        case _ => "",
      num(4).map(v => Fmt.bytes(v) + "/s").getOrElse(""),
      if p(0) == "finished" then "" else num(5).map(v => "ETA " + Fmt.duration(v)).getOrElse(""))
    detail = parts.filter(_.nonEmpty).mkString(" · ")
    item = (p(6).toIntOption, p(7).toIntOption) match
      case (Some(i), Some(n)) => s"$i of $n"
      case _ => ""
    if p(8).nonEmpty && p(8) != "NA" then title = p(8)

  private def postprocess(s: String): Unit =
    val p = s.split("\\|", 2)
    if p.length == 2 && p(0) == "started" then
      phase = p(1) match
        case "Merger" => "Merging video and audio"
        case "ExtractAudio" | "FFmpegExtractAudio" => "Extracting audio"
        case "EmbedThumbnail" => "Embedding thumbnail"
        case "FFmpegMetadata" | "Metadata" => "Writing metadata"
        case "FFmpegEmbedSubtitle" | "EmbedSubtitle" => "Embedding subtitles"
        case "MoveFiles" => "Moving files"
        case "SponsorBlock" => "Checking SponsorBlock"
        case "ModifyChapters" => "Cutting segments"
        case "FFmpegSplitChapters" | "SplitChapters" => "Splitting chapters"
        case "FFmpegThumbnailsConvertor" => "Converting thumbnail"
        case "FFmpegSubtitlesConvertor" => "Converting subtitles"
        case "FFmpegVideoConvertor" => "Converting video"
        case "EmbedChapters" | "FFmpegEmbedChapters" => "Embedding chapters"
        case "FFmpegVideoRemuxer" | "VideoRemuxer" => "Remuxing"
        case "FFmpegFixupM3u8" | "FixupM3u8" | "FFmpegFixupM4a" | "FFmpegFixupStretched" => "Fixing up"
        case other => other
      fraction = -1
      detail = ""

object Fmt:
  /** `yyyy-MM-dd HH:mm` in the local time zone. */
  def date(millis: Long): String =
    import scala.scalanative.unsafe.*
    import scala.scalanative.posix.time
    import scala.scalanative.posix.timeOps.tmOps
    Zone.acquire { implicit z =>
      val t = alloc[time.time_t]()
      !t = (millis / 1000).toSize
      val tm = alloc[time.tm]()
      if time.localtime_r(t, tm) == null then ""
      else f"${tm.tm_year + 1900}%04d-${tm.tm_mon + 1}%02d-${tm.tm_mday}%02d ${tm.tm_hour}%02d:${tm.tm_min}%02d"
    }

  def bytes(b: Double): String =
    if b < 1024 then f"${b}%.0f B"
    else if b < 1024 * 1024 then f"${b / 1024}%.1f KiB"
    else if b < 1024.0 * 1024 * 1024 then f"${b / 1024 / 1024}%.1f MiB"
    else f"${b / 1024 / 1024 / 1024}%.2f GiB"

  def duration(seconds: Double): String =
    val s = seconds.toLong
    if s >= 3600 then f"${s / 3600}:${s / 60 % 60}%02d:${s % 60}%02d" else f"${s / 60}:${s % 60}%02d"

/** Running yt-dlp. */
object YtDlp:
  private val progressTemplate = "download:@@P %(progress.status)s|%(progress.downloaded_bytes)s|%(progress.total_bytes)s|" +
    "%(progress.total_bytes_estimate)s|%(progress.speed)s|%(progress.eta)s|%(info.playlist_index)s|%(info.n_entries)s|%(info.title)s"
  private val postprocessTemplate = "postprocess:@@PP %(progress.status)s|%(progress.postprocessor)s"

  /** The programs found for one run. */
  final case class Programs(ytDlp: String, ffmpeg: Option[String], deno: Option[String])

  def locate(s: Settings): Option[String] =
    if s.ytDlpPath.nonEmpty then Some(s.ytDlpPath).filter(p => new File(p).isFile) else Sys.which("yt-dlp")

  def locateFfmpeg(s: Settings): Option[String] =
    if s.ffmpegPath.nonEmpty then Some(s.ffmpegPath).filter(p => new File(p).isFile) else Sys.which("ffmpeg")

  def locateDeno(): Option[String] = Sys.which("deno")

  /** Arguments every run gets: where ffmpeg and Deno are, and how to sign in. */
  private def environment(p: Programs, o: Opts): Seq[String] =
    p.ffmpeg.toSeq.flatMap(f => Seq("--ffmpeg-location", Sys.toNative(f))) ++
      p.deno.toSeq.flatMap(d => Seq("--js-runtimes", "deno:" + Sys.toNative(d))) ++
      (if o("cookiesBrowser").nonEmpty then
        Seq("--cookies-from-browser", o("cookiesBrowser") + (if o("cookiesProfile").nonEmpty then ":" + o("cookiesProfile") else ""))
      else Nil) ++
      (if o("cookiesFile").nonEmpty then Seq("--cookies", Sys.toNative(o("cookiesFile"))) else Nil) ++
      (if o("proxy").trim.nonEmpty then Seq("--proxy", o("proxy").trim) else Nil) ++
      (if o.on("remoteEjs") then Seq("--remote-components", "ejs:github") else Nil) ++
      (if o("impersonate").nonEmpty then Seq("--impersonate", o("impersonate")) else Nil) ++
      (if o("extractorArgs").trim.nonEmpty then Seq("--extractor-args", o("extractorArgs").trim) else Nil)

  /** Reads a URL's metadata, formats, entries and chapters. Blocks: call from a worker thread. */
  def fetchInfo(p: Programs, url: String, o: Opts): Either[String, MediaInfo] =
    try
      val proc = Sys.start(p.ytDlp, Seq("-J", "--flat-playlist", "--no-warnings") ++ environment(p, o) ++ Seq("--", url))
      val out = Sys.readAll(proc)
      val code = proc.waitFor()
      // the JSON is the line that starts with '{'; anything else is a message
      out.linesIterator.find(_.startsWith("{")) match
        case Some(js) if code == 0 => Right(MediaInfo.fromJson(url, Json.parse(js)))
        case _ =>
          val err = out.linesIterator.filter(_.startsWith("ERROR:")).toSeq.lastOption
            .orElse(out.linesIterator.toSeq.lastOption).getOrElse(s"exit code $code")
          Left(explain(err.stripPrefix("ERROR:").trim))
    catch case e: Exception => Left(Option(e.getMessage).getOrElse(e.toString))

  /** Adds a hint to errors that have a known fix. */
  def explain(err: String): String =
    val e = err.toLowerCase
    if e.contains("sign in to confirm") || e.contains("not a bot") then
      err + " — Choose a browser under Options › Sign in › Cookies from browser."
    else if e.contains("private video") || e.contains("members-only") || e.contains("age") && e.contains("confirm") then
      err + " — Sign in with cookies from your browser (Options › Sign in)."
    else if e.contains("requested format is not available") || e.contains("n challenge") || e.contains("js runtime")
      || e.contains("javascript runtime") then
      err + " — Install Deno in Settings; YouTube needs it."
    else if e.contains("ffmpeg") && (e.contains("not found") || e.contains("not installed")) then
      err + " — Install ffmpeg in Settings."
    else if e.contains("unsupported url") then err + " — This site is not supported by yt-dlp."
    else err

  /** The full argument list of a download. `extra` holds the choices made for this link only. */
  def downloadArgs(url: String, s: Settings, p: Programs, format: Option[Format], extra: Seq[String]): Seq[String] =
    val o = s.opts
    val envKeys = Set("cookiesBrowser", "cookiesFile", "proxy", "remoteEjs", "impersonate", "extractorArgs")
    val own = Options.args(Opts(o.values.filterNot((k, _) => envKeys(k))), p.ffmpeg.nonEmpty, format,
      Settings.archiveFile.getPath)
    Seq("--newline", "--progress", "--no-simulate", "--no-colors",
      "--print", "before_dl:@@THUMB %(thumbnail)s", "--print", "after_move:@@FILE %(filepath)s",
      "--progress-template", progressTemplate, "--progress-template", postprocessTemplate,
      "-P", Sys.toNative(s.outputDir)) ++
      environment(p, o) ++ own ++ extra ++ Sys.splitArgs(s.extraArgs) ++ Seq("--", url)

  /** A command line to paste into a terminal, with passwords masked. */
  def commandLine(program: String, args: Seq[String]): String =
    val masked = args.indices.map(i => if i > 0 && Options.secretFlags(args(i - 1)) then "********" else args(i))
    (program +: masked).map(quote).mkString(" ")

  private def quote(a: String): String =
    if a.nonEmpty && a.forall(c => c.isLetterOrDigit || "-_./:=,+@%".contains(c)) then a
    else if Sys.isWindows then "\"" + a.replace("\"", "\\\"") + "\""
    else "'" + a.replace("'", "'\\''") + "'"

  /** Updates a yt-dlp release binary in place (`yt-dlp -U`, or `--update-to nightly`). Blocks. */
  def update(program: String, nightly: Boolean): String =
    try
      val args = if nightly then Seq("--update-to", "nightly") else Seq("-U")
      Sys.run(program, args)._2.trim.linesIterator.toSeq.lastOption.getOrElse("")
    catch case e: Exception => Option(e.getMessage).getOrElse(e.toString)
