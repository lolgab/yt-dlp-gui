// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

import java.io.File

/** User settings, kept as `key=value` lines in the data directory. yt-dlp options are `opt.<key>` lines. */
final case class Settings(
    ytDlpPath: String = "",          // empty: look it up
    ffmpegPath: String = "",         // empty: look it up
    outputDir: String = Sys.defaultDownloadDir,
    maxParallel: Int = 2,
    extraArgs: String = "",
    darkTheme: Boolean = true,
    watchClipboard: Boolean = true,
    notifications: Boolean = true,
    autoUpdate: Boolean = false,
    search: String = "ytsearch",
    opts: Opts = Opts.empty
)

object Settings:
  val DefaultTemplate = "%(title)s [%(id)s].%(ext)s"

  def file: File = new File(Sys.dataDir, "settings.txt")
  def profilesDir: File = new File(Sys.dataDir, "profiles")
  def archiveFile: File = new File(Sys.dataDir, "archive.txt")

  def load(): Settings =
    val kv = readKv(file)
    val d = Settings()
    def s(k: String, default: String) = kv.getOrElse(k, default)
    def b(k: String, default: Boolean) = kv.get(k).map(_ == "true").getOrElse(default)
    Settings(
      ytDlpPath = s("ytDlpPath", d.ytDlpPath),
      ffmpegPath = s("ffmpegPath", d.ffmpegPath),
      outputDir = s("outputDir", d.outputDir),
      maxParallel = kv.get("maxParallel").flatMap(_.toIntOption).getOrElse(d.maxParallel).max(1),
      extraArgs = s("extraArgs", d.extraArgs),
      darkTheme = b("darkTheme", d.darkTheme),
      watchClipboard = b("watchClipboard", d.watchClipboard),
      notifications = b("notify", d.notifications),
      autoUpdate = b("autoUpdate", d.autoUpdate),
      search = s("search", d.search),
      opts = optsFrom(kv, "opt.")) // (0.1.0 saved passwords: optsFrom drops them)

  def save(s: Settings): Unit =
    val kv = Seq(
      "ytDlpPath" -> s.ytDlpPath, "ffmpegPath" -> s.ffmpegPath, "outputDir" -> s.outputDir,
      "maxParallel" -> s.maxParallel.toString, "extraArgs" -> s.extraArgs, "darkTheme" -> s.darkTheme.toString,
      "watchClipboard" -> s.watchClipboard.toString, "notify" -> s.notifications.toString, "autoUpdate" -> s.autoUpdate.toString,
      "search" -> s.search) ++ saved(s.opts).sortBy(_._1).map((k, v) => s"opt.$k" -> v)
    writeKv(file, kv)

  // ---- profiles: named sets of options ----

  /** Profiles that come with the app. */
  val builtIn: Seq[(String, Opts)] = Seq(
    "Best video" -> Opts.empty,
    "MP4 1080p (compatible)" -> Opts(Map("res" -> "1080", "container" -> "mp4", "vcodec" -> "h264")),
    "MP4 720p (small)" -> Opts(Map("res" -> "720", "container" -> "mp4", "vcodec" -> "h264")),
    "Music MP3" -> Opts(Map("mode" -> "audio", "afmt" -> "mp3", "embedThumb" -> "true", "convertThumb" -> "jpg",
      "template" -> "%(artist,uploader)s - %(track,title)s.%(ext)s")),
    "Music album (Opus)" -> Opts(Map("mode" -> "audio", "afmt" -> "opus", "embedThumb" -> "true", "playlist" -> "true",
      "template" -> Options.templates.last._1)),
    "Podcast / audio M4A" -> Opts(Map("mode" -> "audio", "afmt" -> "m4a", "aq" -> "5", "sbRemove" -> "sponsor,selfpromo")),
    "No sponsors" -> Opts(Map("sbRemove" -> "sponsor,selfpromo,interaction", "embedChapters" -> "true")),
    "Archive a channel" -> Opts(Map("playlist" -> "true", "archive" -> "true", "writeInfo" -> "true", "writeDesc" -> "true",
      "writeThumb" -> "true", "embedChapters" -> "true", "subs" -> "true", "embedSubs" -> "true", "subLangs" -> "all,-live_chat",
      "template" -> "%(uploader)s/%(upload_date>%Y-%m-%d)s %(title)s [%(id)s].%(ext)s")),
    "Subtitles only" -> Opts(Map("subs" -> "true", "autoSubs" -> "true", "subsOnly" -> "true", "embedMeta" -> "false")))

  def userProfiles(): Seq[(String, Opts)] =
    Option(profilesDir.listFiles()).toSeq.flatten.filter(_.getName.endsWith(".txt")).sortBy(_.getName.toLowerCase)
      .map(f => f.getName.stripSuffix(".txt") -> optsFrom(readKv(f), ""))

  def saveProfile(name: String, o: Opts): Unit =
    profilesDir.mkdirs()
    writeKv(new File(profilesDir, safeName(name) + ".txt"), saved(o).sortBy(_._1))

  /** The options that are written to disk: all but passwords. */
  private def saved(o: Opts): Seq[(String, String)] = o.values.toSeq.filterNot((k, _) => Options.secretKeys(k))

  def deleteProfile(name: String): Unit = new File(profilesDir, safeName(name) + ".txt").delete()

  def safeName(name: String): String = name.trim.map(c => if "/\\:*?\"<>|".contains(c) || c < ' ' then '_' else c)

  // ---- storage ----

  private def optsFrom(kv: Map[String, String], prefix: String): Opts =
    Opts(kv.collect { case (k, v) if k.startsWith(prefix) && k.length > prefix.length && !Options.secretKeys(k.substring(prefix.length)) =>
      k.substring(prefix.length) -> v })

  def readKv(f: File): Map[String, String] =
    Sys.readFile(f).toSeq.flatMap(_.linesIterator).flatMap { line =>
      val i = line.indexOf('=')
      if i <= 0 then None else Some(line.substring(0, i).trim -> unescape(line.substring(i + 1)))
    }.toMap

  def writeKv(f: File, kv: Seq[(String, String)]): Unit =
    Sys.writeFile(f, kv.map((k, v) => s"$k=${escape(v)}").mkString("", "\n", "\n"))

  def escape(v: String): String = v.replace("\\", "\\\\").replace("\n", "\\n").replace("\t", "\\t")
  def unescape(v: String): String =
    val sb = new StringBuilder
    var i = 0
    while i < v.length do
      val c = v.charAt(i)
      if c == '\\' && i + 1 < v.length then
        sb += (v.charAt(i + 1) match
          case 'n' => '\n'
          case 't' => '\t'
          case o => o)
        i += 2
      else
        sb += c
        i += 1
    sb.toString
