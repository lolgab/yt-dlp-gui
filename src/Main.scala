// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

import java.nio.file.{Files, Paths}
import scalaui.codecs.Png
import scalaui.geom.Rect
import scalaui.gpu.HeadlessBackend
import scalaui.ui.*

/** scalaui's Windows fix for Cosmopolitan builds (scalaui_cosmo.c): lets system DLLs handle their own exceptions and
  * gives Windows the real bounds of the stack `main` runs on. scalaui calls it before the first window; the headless
  * modes open none, so main calls it first. Does nothing on other systems; native builds leave the call out. */
@scala.scalanative.unsafe.extern
private object CosmoHooks:
  def scalaui_cosmo_filter_exceptions(): Unit = scala.scalanative.unsafe.extern

@scala.scalanative.unsafe.resolvedAtLinktime
private def isCosmo: Boolean = scala.scalanative.meta.LinktimeInfo.target.os == "cosmo"

@main def main(args: String*): Unit =
  if isCosmo then CosmoHooks.scalaui_cosmo_filter_exceptions()
  args.toList match
    case "--screenshot" :: out :: rest =>
      screenshot(out, dark = !rest.contains("--light"), page = rest.find(!_.startsWith("--")).getOrElse("download"))
    case "--selftest" :: url :: dir :: rest => selftest(url, dir, rest)
    case ("--version" | "-V") :: _ => println(s"yt-dlp-gui ${BuildInfo.version}")
    case _ =>
      val gui = new Gui
      try App.run("yt-dlp GUI", 1120, 800, style = gui.style, menuBar = gui.menus)(gui)
      finally gui.shutdown()

/** Renders the window with sample content into a PNG, without opening a window. */
private def screenshot(path: String, dark: Boolean, page: String, width: Int = 1120, height: Int = 800,
    scale: Double = 2.0): Unit =
  val backend = new HeadlessBackend
  val ctx = new Context(backend)
  val gui = new Gui
  val helpText = YtDlp.locate(gui.s).map(p => Sys.run(p, Seq("--help"))._2).getOrElse("")
  gui.demo(page, helpText)
  gui.settings.update(_.copy(darkTheme = dark))
  ctx.style = gui.style
  // a few frames: cards and right-aligned rows are sized from the frame before
  for _ <- 0 until 5 do
    ctx.begin(width, height, scale)
    gui(new Ui(ctx, Rect(10, 8, width - 10.0, height.toDouble), true, 1L))
    backend.submit(ctx.end())
  Files.write(Paths.get(path), Png.encode(backend.screenshot()))

/** Analyzes a URL and downloads it with the GUI's code paths, printing what the window would show.
  * `--deno` and `--ffmpeg` download those first when missing. */
private def selftest(url: String, dir: String, flags: Seq[String]): Unit =
  val chosen = flags.filter(_.contains("=")).map(f => f.takeWhile(_ != '=') -> f.dropWhile(_ != '=').drop(1)).toMap
  val s = Settings().copy(outputDir = dir,
    opts = Opts(if chosen.isEmpty then Map("single" -> "true", "embedMeta" -> "false") else chosen))
  println(s"os=${Sys.osName} arch=${Sys.arch} home=${Sys.home} data=${Sys.dataDir}")
  def need(name: String, found: Option[String], install: => Either[String, String]): Option[String] =
    found.filterNot(_ => flags.contains("--fresh") && name != "yt-dlp").orElse {
      println(s"$name not found, downloading it")
      install match
        case Right(p) => println(s"installed $p"); Some(p)
        case Left(e) => println(s"$name install failed: $e"); None
    }
  val yt = need("yt-dlp", YtDlp.locate(s), Tools.installYtDlp()).getOrElse(sys.exit(1))
  val ff = if flags.contains("--ffmpeg") then need("ffmpeg", YtDlp.locateFfmpeg(s), Tools.installFfmpeg()) else YtDlp.locateFfmpeg(s)
  val dn = if flags.contains("--deno") then need("deno", YtDlp.locateDeno(), Tools.installDeno()) else YtDlp.locateDeno()
  println(s"yt-dlp=$yt ${Tools.version(yt)}")
  println(s"ffmpeg=$ff ${ff.map(Tools.version(_, "-version").map(_.take(40)))}")
  println(s"deno=$dn ${dn.map(Tools.version(_))}")
  val help = Help.parse(Sys.run(yt, Seq("--help"))._2)
  println(s"help: ${help.size} groups, ${help.map(_.opts.size).sum} options")
  val p = YtDlp.Programs(yt, ff, dn)
  if flags.contains("--trace") then
    println("trace: running -J")
    val (code, out) = Sys.run(yt, Seq("-J", "--flat-playlist", "--no-warnings", "--", url))
    println(s"trace: exit=$code chars=${out.length} lines=${out.linesIterator.size}")
    val js = out.linesIterator.find(_.startsWith("{"))
    println(s"trace: json line ${js.map(_.length)}")
    val parsed = js.map(Json.parse)
    println(s"trace: parsed ${parsed.map(_("title").str)}")
    parsed.foreach(j => println(s"trace: info ${MediaInfo.fromJson(url, j).formats.size} formats"))
    println("trace: fetchInfo with environment")
  YtDlp.fetchInfo(p, url, s.opts) match
    case Left(e) => println(s"info error: $e")
    case Right(i) =>
      println(s"info: ${i.title} by ${i.uploader}, ${i.formats.size} formats, ${i.entries.size} entries, " +
        s"${i.chapters.size} chapters, ${i.subtitles.size} subtitle languages")
      val img = Tools.fetchBytes(i.thumbnail).map(scalaui.codecs.Image.decode)
      println(s"thumbnail: ${img.map(m => s"${m.width}x${m.height}")}")
      i.entries.take(3).foreach(e => println(s"  entry ${e.index}: ${e.title} ${e.url} ${Fmt.duration(e.duration)}"))
      i.chapters.take(3).foreach(c => println(s"  chapter: ${c.title} ${c.start}-${c.end}"))
      println(s"  subtitles: ${i.subtitles.take(6).map(l => l.code + (if l.auto then "*" else "")).mkString(" ")}")
  if flags.contains("--info-only") then return
  val args = YtDlp.downloadArgs(url, s, p, None, Nil)
  println("command: " + YtDlp.commandLine(yt, args))
  val job = new Job(1, url, args, yt, url, "")
  job.start()
  var last = ""
  while job.active do
    val now = s"${job.state} ${job.phase} ${if job.fraction >= 0 then f"${job.fraction * 100}%.0f%%" else ""} ${job.detail}"
    if now != last then { println(now); last = now }
    Thread.sleep(100)
  println(s"${job.state} title=${job.title} thumb=${job.thumbnail} files=${job.files} error=${job.error}")
  if job.state != JobState.Done then job.log.foreach(l => println("  " + l))
