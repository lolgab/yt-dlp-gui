// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

import java.io.File
import java.nio.file.Paths
import java.util.concurrent.ConcurrentLinkedQueue
import scala.collection.mutable
import scalaui.clipboard.Clipboard
import scalaui.color.Color
import scalaui.dialogs.Dialogs
import scalaui.geom.*
import scalaui.gpu.Texture
import scalaui.ui.*

enum Page:
  case Download, History, Options, AllOptions, Settings

/** The whole window. `apply` runs once per frame on the UI thread; worker threads hand results back through [[post]].
  * The pages live in the view traits; this class holds the state and the actions they share. */
final class Gui extends (Ui => Unit) with DownloadView with OptionsView with HistoryView with SettingsView:
  // ---- state owned by the UI thread ----
  /** False in screenshot mode: nothing is written to disk. */
  var persist = true
  val settings = Var(Settings.load())
  private var savedSettings = settings.value
  val url = Var("")
  val page = Var(Page.Download)
  val section = Var(Options.sections.head.title)
  val jobs = mutable.ArrayBuffer.empty[Job]
  private var nextJobId = 1

  // programs
  var ytDlp: Option[String] = None
  var ytDlpStatus = "Looking for yt-dlp…"
  var ytDlpOk = false
  var ffmpeg: Option[String] = None
  var ffmpegStatus = ""
  var deno: Option[String] = None
  var denoStatus = ""
  var toolsBusy = false
  private var toolsFor: (String, String) = ("\u0000", "\u0000")
  /** What is being installed or updated, or empty. */
  var installing = ""
  var help: Vector[HelpGroup] = Vector.empty
  private var updatedOnce = false

  // the analyzed link
  var fetching = false
  var fetchGen = 0
  var info: Option[MediaInfo] = None
  var infoError = ""
  val formatTable = TableState[Format]()
  val pickedEntries = mutable.HashSet.empty[Int]
  val pickedChapters = mutable.HashSet.empty[Int]
  val trimFrom = Var("")
  val trimTo = Var("")
  val infoTab = Var("Formats")

  var history: Vector[HistoryEntry] = History.load()

  // clipboard watching
  private var lastClip: Option[String] = None
  var clipOffer: Option[String] = None
  private var wasFocused = true

  val thumbs = mutable.HashMap.empty[String, Texture]
  private val thumbsRequested = mutable.HashSet.empty[String]

  private val folderDialog = new FileDialog("Choose a folder", Paths.get(Sys.home), FileDialogMode.OpenFolder)
  private val fileDialog = new FileDialog("Choose a file", Paths.get(Sys.home), FileDialogMode.OpenFile)
  private var dialogTarget: String => Unit = _ => ()

  private val queue = new ConcurrentLinkedQueue[Context => Unit]
  def post(f: Context => Unit): Unit = queue.add(f)

  def s: Settings = settings.value
  def opts: Opts = settings.value.opts
  def field[A](get: Settings => A)(set: (Settings, A) => Settings): Var[A] = settings.zoom(get)(set)
  def opt(key: String): Var[String] = settings.zoom(_.opts(key))((x, v) => x.copy(opts = x.opts.set(key, v)))
  def flag(key: String): Var[Boolean] = settings.zoom(_.opts.on(key))((x, v) => x.copy(opts = x.opts.set(key, v.toString)))
  def updateOpts(f: Opts => Opts): Unit = settings.update(x => x.copy(opts = f(x.opts)))

  private val accent = Color.rgb8(255, 88, 88)
  def style: Style = if s.darkTheme then Style.Dark.withAccent(accent) else Style.Light.withAccent(accent)

  def programs: Option[YtDlp.Programs] = ytDlp.map(YtDlp.Programs(_, ffmpeg, deno))

  val menus: Seq[Menu] = Seq(
    Menu("File")(
      MenuItem("Paste URL and Download", "mod+shift+v")(pasteAndDownload()),
      MenuItem("Import URLs from a File…", "mod+shift+i")(importList()),
      MenuItem("Open Downloads Folder", "mod+shift+o")(Sys.open(s.outputDir)),
      MenuSeparator,
      MenuItem("Settings…", "mod+,")(page.value = Page.Settings)),
    Menu("View")(
      MenuItem("Downloads", "mod+1")(page.value = Page.Download),
      MenuItem("History", "mod+2")(page.value = Page.History),
      MenuItem("Options", "mod+3")(page.value = Page.Options),
      MenuSeparator,
      MenuItem("Dark Theme")(settings.update(x => x.copy(darkTheme = !x.darkTheme)))),
    Menu("Help")(
      MenuItem("yt-dlp Documentation")(Sys.open("https://github.com/yt-dlp/yt-dlp#readme")),
      MenuItem("Supported Sites")(Sys.open("https://github.com/yt-dlp/yt-dlp/blob/master/supportedsites.md")),
      MenuItem("Output Template Fields")(Sys.open("https://github.com/yt-dlp/yt-dlp#output-template")),
      MenuItem("Format Selection")(Sys.open("https://github.com/yt-dlp/yt-dlp#format-selection"))))

  // ---- frame ----

  def apply(ui: Ui): Unit =
    var f = queue.poll()
    while f != null do { f(ui.ctx); f = queue.poll() }
    housekeeping(ui)
    val st = ui.style

    ui.toolbar(52) { bar =>
      bar.icon(Icons.download, 22, st.accent)
      bar.label("yt-dlp", st.textStrong, size = 17, weight = Weight.SemiBold)
      bar.label("GUI", st.textWeak, size = 17)
      bar.trailing { r =>
        if r.iconButton(Icons.folderOpen, "Open the download folder").clicked then Sys.open(s.outputDir)
        if r.iconButton(if s.darkTheme then Icons.sun else Icons.moon, "Switch theme").clicked then
          settings.update(x => x.copy(darkTheme = !x.darkTheme))
      }
    }
    ui.statusBar() { bar =>
      if toolsBusy then bar.spinner(12)
      else bar.icon(if ytDlpOk then Icons.checkCircle else Icons.warning, 14, if ytDlpOk then st.success else st.warning)
      bar.caption(ytDlpStatus)
      bar.caption("·")
      bar.caption(if ffmpeg.nonEmpty then "ffmpeg ✓" else "no ffmpeg")
      bar.caption("·")
      bar.caption(if deno.nonEmpty then "Deno ✓" else "no Deno")
      val active = jobs.filter(_.state == JobState.Running)
      val queued = jobs.count(_.state == JobState.Queued)
      bar.trailing { r =>
        if active.isEmpty && queued == 0 then r.caption(s"${Sys.osName} ${Sys.arch}")
        else
          val known = active.map(_.fraction).filter(_ >= 0)
          if known.nonEmpty then r.progressBar(known.sum / active.size, 90, showText = false)
          r.caption(s"${active.size} downloading" + (if queued > 0 then s" · $queued queued" else ""))
      }
    }
    ui.leftPanel(214)(sidebar)
    ui.workspace(st.background, 18) { w =>
      page.value match
        case Page.Download => downloadPage(w)
        case Page.History => historyPage(w)
        case Page.Options => optionsPage(w)
        case Page.AllOptions => allOptionsPage(w)
        case Page.Settings => settingsPage(w)
    }
    folderDialog.update(ui).foreach(p => dialogTarget(p.toString))
    fileDialog.update(ui).foreach(p => dialogTarget(p.toString))

  private def sidebar(ui: Ui): Unit =
    val active = jobs.count(_.active)
    def nav(icon: Icon, label: String, p: Page, badge: String = "", sec: String = "") =
      val selected = page.value == p && (sec.isEmpty || section.value == sec)
      if ui.navItem(icon, label, selected, badge).clicked then
        page.value = p
        if sec.nonEmpty then section.value = sec
    nav(Icons.download, "Downloads", Page.Download, if active > 0 then active.toString else "")
    nav(Icons.clock, "History", Page.History)
    ui.space(6)
    ui.separatorLabel("Options")
    for sec <- Options.sections do nav(sec.icon, sec.title, Page.Options, sec = sec.title)
    nav(Icons.terminal, "All yt-dlp options", Page.AllOptions, if opts.raw.nonEmpty then opts.raw.size.toString else "")
    ui.space(6)
    ui.separator()
    nav(Icons.sliders, "Settings", Page.Settings, if ytDlpOk || toolsBusy then "" else "!")

  /** Saves changed settings, re-detects tools when their paths change, watches the clipboard, records finished
    * downloads and starts queued ones. */
  private def housekeeping(ui: Ui): Unit =
    if settings.value != savedSettings then
      if settings.value.darkTheme != savedSettings.darkTheme then ui.ctx.style = style
      savedSettings = settings.value
      if persist then Settings.save(savedSettings)
    if (s.ytDlpPath, s.ffmpegPath) != toolsFor && !toolsBusy then detectTools()
    watchClipboard(ui)
    for job <- jobs if !job.recorded && !job.active do
      job.recorded = true
      if job.state == JobState.Done then
        val files = job.files
        val now = System.currentTimeMillis()
        val added =
          if files.isEmpty then Seq(HistoryEntry(now, job.title, job.url, "", job.thumbnail))
          else files.map(f => HistoryEntry(now, if files.size == 1 then job.title else new File(f).getName, job.url, f, job.thumbnail))
        history = history ++ added
        History.save(history)
      if s.notifications && !ui.ctx.input.windowFocused then
        job.state match
          case JobState.Done => ui.showNotification("Download finished", job.title)
          case JobState.Failed => ui.showNotification("Download failed", job.title)
          case _ => ()
    for file <- ui.ctx.input.droppedFiles do importFile(Sys.fromNative(file.toString))
    val running = jobs.count(_.state == JobState.Running)
    jobs.iterator.filter(_.state == JobState.Queued).take((s.maxParallel - running).max(0)).foreach(_.start())

  /** When the window gains focus with a new link on the clipboard, offers to download it. */
  private def watchClipboard(ui: Ui): Unit =
    val focused = ui.ctx.input.windowFocused
    if focused && (!wasFocused || lastClip.isEmpty) then
      val clip = Clipboard.readText().map(_.trim).filter(_.nonEmpty)
      if lastClip.isEmpty then lastClip = Some(clip.getOrElse("")) // what was there at start is not new
      else if clip.nonEmpty && clip != lastClip then
        lastClip = clip
        clip.filter(c => s.watchClipboard && looksLikeUrl(c) && c != url.value.trim).foreach(c => clipOffer = Some(c))
    wasFocused = focused

  def looksLikeUrl(t: String): Boolean =
    val first = t.split("\\s+").head
    first.startsWith("http://") || first.startsWith("https://")

  // ---- actions ----

  def selectedFormat: Option[Format] =
    info.filter(_.url == url.value.trim).flatMap(_ => formatTable.selected)

  def detectTools(): Unit =
    val snapshot = s
    toolsBusy = true
    toolsFor = (snapshot.ytDlpPath, snapshot.ffmpegPath)
    val firstRun = !updatedOnce
    updatedOnce = true
    Sys.background("detect-tools") {
      val yt = YtDlp.locate(snapshot)
      if firstRun && snapshot.autoUpdate then yt.foreach(p => YtDlp.update(p, nightly = false))
      val version = yt.map(Tools.version(_))
      val helpText = yt.flatMap(p =>
        try Some(Sys.run(p, Seq("--help"))._2)
        catch case _: Exception => None)
      val ff = YtDlp.locateFfmpeg(snapshot)
      val ffVersion = ff.map(Tools.version(_, "-version"))
      val dn = YtDlp.locateDeno()
      val dnVersion = dn.map(Tools.version(_))
      post { _ =>
        toolsBusy = false
        ytDlp = yt
        ffmpeg = ff
        deno = dn
        helpText.foreach(t => help = Help.parse(t))
        version match
          case Some(Right(v)) => ytDlpStatus = s"yt-dlp $v"; ytDlpOk = true
          case Some(Left(e)) => ytDlpStatus = s"yt-dlp does not run: $e"; ytDlpOk = false
          case None =>
            ytDlpStatus =
              if snapshot.ytDlpPath.nonEmpty then s"yt-dlp not found at ${snapshot.ytDlpPath}"
              else "yt-dlp not found: download it in Settings"
            ytDlpOk = false
        ffmpegStatus = ffVersion.fold("Not found")(_.fold(e => s"Does not run: $e", v => v.split(" Copyright").head))
        denoStatus = dnVersion.fold("Not found")(_.fold(e => s"Does not run: $e", identity))
      }
    }

  def redetect(): Unit = toolsFor = ("\u0000", "\u0000")

  /** A search when the text is not a link. */
  def isSearchText(t: String): Boolean = !looksLikeUrl(t) && !t.contains("://")

  /** Reads the formats, items and chapters of the link, or searches when the text is not a link. */
  def fetch(): Unit =
    val text = url.value.trim
    if text.nonEmpty then
      programs match
        case None => page.value = Page.Settings
        case Some(p) =>
          val target = if isSearchText(text) then s"${s.search}25:$text" else text.split("\\s+").head
          fetchGen += 1
          val gen = fetchGen
          val o = opts
          fetching = true
          infoError = ""
          formatTable.selected = None
          Sys.background("fetch-info") {
            val result = YtDlp.fetchInfo(p, target, o)
            post { _ =>
              if gen == fetchGen then
                fetching = false
                result match
                  case Right(i) =>
                    info = Some(i.copy(url = text))
                    infoError = ""
                    pickedEntries.clear()
                    pickedChapters.clear()
                    trimFrom.value = ""
                    trimTo.value = ""
                    if !i.isSearch then pickedEntries ++= i.entries.map(_.index)
                    infoTab.value = if i.entries.nonEmpty then "Items" else "Formats"
                  case Left(e) => info = None; infoError = e
            }
          }

  /** Queues the links in the URL field, using the analyzed link's choices when it is the one in the field. */
  def download(): Unit =
    val text = url.value.trim
    if text.nonEmpty then
      programs match
        case None => page.value = Page.Settings
        case Some(p) =>
          val known = info.filter(_.url == text)
          if known.isEmpty && isSearchText(text) then fetch()
          else
            val problem = known.flatMap(i => queueAnalyzed(p, i))
            problem match
              case Some(e) => infoError = e
              case None =>
                if known.isEmpty then
                  for u <- text.split("\\s+").map(_.trim).filter(_.nonEmpty) do enqueue(p, u, u, "", None, Nil)
                url.value = ""
                clearInfo()

  /** Queues the analyzed link with the items, chapters and range picked for it. Returns a problem, if any. */
  private def queueAnalyzed(p: YtDlp.Programs, i: MediaInfo): Option[String] =
    if i.isSearch then
      val picked = i.entries.filter(e => pickedEntries(e.index))
      if picked.isEmpty then Some("Tick the results to download.")
      else
        picked.foreach(e => enqueue(p, e.url, e.title, e.thumbnail, None, Nil))
        None
    else if i.entries.nonEmpty && pickedEntries.isEmpty then Some("Tick at least one item.")
    else
      val extra = Seq.newBuilder[String]
      if i.entries.nonEmpty && pickedEntries.size != i.entries.size then
        extra ++= Seq("--yes-playlist", "-I", ranges(pickedEntries.toSeq.sorted))
      for c <- i.chapters.indices if pickedChapters(c) do
        val ch = i.chapters(c)
        extra ++= Seq("--download-sections", f"*${ch.start}%.2f-${ch.end}%.2f")
      if trimFrom.value.trim.nonEmpty || trimTo.value.trim.nonEmpty then
        val from = if trimFrom.value.trim.isEmpty then "0" else trimFrom.value.trim
        val to = if trimTo.value.trim.isEmpty then "inf" else trimTo.value.trim
        extra ++= Seq("--download-sections", s"*$from-$to")
      enqueue(p, i.url.split("\\s+").head, i.title, i.thumbnail, selectedFormat, extra.result())
      None

  def clearInfo(): Unit =
    info = None
    infoError = ""
    fetchGen += 1
    fetching = false
    formatTable.selected = None

  private def enqueue(p: YtDlp.Programs, u: String, title: String, thumb: String, fmt: Option[Format], extra: Seq[String]): Unit =
    new File(s.outputDir).mkdirs()
    jobs += new Job(nextJobId, u, YtDlp.downloadArgs(u, s, p, fmt, extra), p.ytDlp, title, thumb)
    nextJobId += 1

  /** 1,2,3,5,7,8 as 1-3,5,7-8. */
  private def ranges(xs: Seq[Int]): String =
    val out = mutable.ArrayBuffer.empty[String]
    var i = 0
    while i < xs.size do
      var j = i
      while j + 1 < xs.size && xs(j + 1) == xs(j) + 1 do j += 1
      out += (if j > i then s"${xs(i)}-${xs(j)}" else xs(i).toString)
      i = j + 1
    out.mkString(",")

  def pasteAndDownload(): Unit =
    Clipboard.readText().map(_.trim).filter(_.nonEmpty).foreach { t =>
      url.value = t
      page.value = Page.Download
      download()
    }

  def retry(job: Job): Unit =
    val i = jobs.indexOf(job)
    val again = new Job(nextJobId, job.url, job.args, ytDlp.getOrElse(job.program), job.title, job.thumbnail)
    nextJobId += 1
    if i >= 0 then jobs(i) = again else jobs += again

  /** Downloads a history entry again with the current options. */
  def downloadAgain(e: HistoryEntry): Unit =
    programs.foreach(p => enqueue(p, e.url, e.title, e.thumbnail, None, Nil))
    page.value = Page.Download

  /** Reads links from a text file (one or more per line), or from an internet shortcut (.url, .webloc). */
  def importFile(path: String): Unit =
    val text = Sys.readFile(new File(path)).getOrElse("")
    val links = text.linesIterator.map(_.trim).flatMap { l =>
      if l.startsWith("URL=") then Some(l.drop(4))
      else if l.contains("<string>http") then Some(l.substring(l.indexOf("<string>") + 8).takeWhile(_ != '<'))
      else if l.startsWith("#") || l.startsWith(";") then None
      else l.split("[\\s,;\"]+").find(looksLikeUrl)
    }.toSeq.distinct
    if links.nonEmpty then
      url.value = (url.value.trim.split("\\s+").filter(_.nonEmpty).toSeq ++ links).distinct.mkString(" ")
      page.value = Page.Download
      clearInfo()

  def importList(): Unit = chooseFile("Import URLs from a file")(importFile)

  def chooseFolder(title: String)(set: String => Unit): Unit =
    if Sys.isLinux then { dialogTarget = set; folderDialog.show() }
    else Dialogs.openDirectory(title).foreach(p => set(Sys.fromNative(p.toString)))

  def chooseFile(title: String)(set: String => Unit): Unit =
    if Sys.isLinux then { dialogTarget = set; fileDialog.show() }
    else Dialogs.openFile(title).foreach(p => set(Sys.fromNative(p.toString)))

  def install(what: String)(body: => Either[String, String]): Unit =
    installing = what
    Sys.background("install") {
      val r = body
      post { ctx =>
        installing = ""
        r match
          case Right(path) => ctx.toast(s"$what is ready: $path", ToastKind.Success, 6)
          case Left(e) => ctx.toast(s"$what: $e", ToastKind.Error, 10)
        redetect()
      }
    }

  def updateYtDlp(nightly: Boolean): Unit =
    ytDlp match
      case None => install("yt-dlp")(Tools.installYtDlp())
      case Some(program) =>
        installing = "yt-dlp"
        Sys.background("update") {
          val msg = YtDlp.update(program, nightly)
          post { ctx =>
            installing = ""
            ctx.toast(if msg.isEmpty then "yt-dlp is up to date" else msg, ToastKind.Info, 8)
            redetect()
          }
        }

  def requestThumb(src: String): Unit =
    if src.nonEmpty && !thumbsRequested.contains(src) then
      thumbsRequested += src
      Sys.background("thumbnail") {
        val img =
          try Tools.fetchBytes(src).map(scalaui.codecs.Image.decode)
          catch case _: Exception => None
        img.foreach(i => post(ctx => thumbs(src) = ctx.texture(i)))
      }

  // ---- shared widgets ----

  def thumbnail(ui: Ui, src: String, w: Double, h: Double): Unit =
    val st = ui.style
    requestThumb(src)
    thumbs.get(src) match
      case Some(tex) =>
        val aspect = tex.width.toDouble / tex.height.max(1)
        ui.custom(w, h, drag = false) { (canvas, rect, _) =>
          canvas.fillRoundedRect(rect, 6, st.background)
          val (dw, dh) = if aspect > w / h then (w, w / aspect) else (h * aspect, h)
          val r = Rect(rect.center.x - dw / 2, rect.center.y - dh / 2, rect.center.x + dw / 2, rect.center.y + dh / 2)
          canvas.drawImage(tex, r)
        }
      case None =>
        ui.custom(w, h, drag = false) { (canvas, rect, _) =>
          canvas.fillRoundedRect(rect, 6, st.background)
          val icon = (w / 4).min(24)
          ui.ctx.paintIcon(Icons.image, Rect(rect.center.x - icon / 2, rect.center.y - icon / 2, rect.center.x + icon / 2,
            rect.center.y + icon / 2), st.textWeak)
        }

  /** A one-line label cut to `width` with an ellipsis; the whole text shows as a tooltip when cut. */
  def fitted(ui: Ui, text: String, width: Double, color: Color, size: Double = 0, weight: Weight = Weight.Regular): Response =
    val sz = if size > 0 then size else ui.style.fontSize
    def w(t: String) = ui.ctx.layout(t, sz, false, Double.PositiveInfinity, weight).width
    if w(text) <= width then ui.label(text, color, sz, weight)
    else
      var lo = 0
      var hi = text.length
      while lo < hi do
        val mid = (lo + hi + 1) / 2
        if w(text.take(mid) + "…") <= width then lo = mid else hi = mid - 1
      val r = ui.label(text.take(lo).trim + "…", color, sz, weight)
      ui.tooltip(r, text)
      r

  /** A paragraph that wraps. */
  def paragraph(ui: Ui, text: String, color: Color, size: Double = 0): Response =
    ui.richText(Seq(ui.span(text, color = color, size = if size > 0 then size else ui.style.captionSize)))

  def shortPath(p: String): String =
    val shown = if p.startsWith(Sys.home) then "~" + p.substring(Sys.home.length) else p
    if shown.length > 60 then "…" + shown.takeRight(59) else shown

  /** Stops every running download (when the window closes). */
  def shutdown(): Unit = jobs.foreach(j => if j.active then j.cancel())

  /** Fills the window with sample content, for screenshots. */
  def demo(which: String, helpText: String): Unit =
    persist = false
    settings.value = Settings().copy(outputDir = "/home/you/Downloads")
    savedSettings = settings.value
    ytDlp = Some("yt-dlp"); ytDlpOk = true; ytDlpStatus = "yt-dlp 2026.12.12"; ffmpeg = Some("ffmpeg"); deno = Some("deno")
    ffmpegStatus = "ffmpeg version 8.0"; denoStatus = "deno 2.6.0"
    toolsFor = (s.ytDlpPath, s.ffmpegPath)
    lastClip = Some("")
    help = Help.parse(helpText)
    url.value = "https://www.youtube.com/watch?v=jNQXAC9IVRw"
    def f(id: String, ext: String, res: String, h: Int, v: String, a: String, size: Long, tbr: Double, note: String) =
      Format(id, ext, res, h, if h > 0 then 30 else 0, v, a, size, false, tbr, note)
    info = Some(MediaInfo(url.value, "Me at the zoo", "jawed", 19, "", false, 0, "Youtube", Vector(
      f("18", "mp4", "320x240", 240, "avc1.42001E", "mp4a.40.2", 791_000, 330, "240p"),
      f("134", "mp4", "480x360", 360, "avc1.4D401E", "none", 402_000, 168, "360p"),
      f("133", "mp4", "320x240", 240, "avc1.4D4015", "none", 223_779, 93, "240p"),
      f("140", "m4a", "audio only", 0, "none", "mp4a.40.2", 309_000, 129, "medium"),
      f("251", "webm", "audio only", 0, "none", "opus", 252_182, 105, "medium")),
      chapters = Vector(Chapter("Intro", 0, 5), Chapter("Elephants", 5, 15), Chapter("Outro", 15, 19)),
      subtitles = Vector(SubLang("en", "English", false), SubLang("de", "German", true)),
      uploadDate = "2005-04-24", views = 380_000_000))
    formatTable.selected = info.get.formats.find(_.id == "134")
    clipOffer = Some("https://www.youtube.com/playlist?list=PL0123456789")
    def job(title: String, state: JobState, phase: String, fraction: Double, detail: String) =
      val j = new Job(nextJobId, "https://example.com", Nil, "yt-dlp", title, "")
      nextJobId += 1
      j.state = state; j.phase = phase; j.fraction = fraction; j.detail = detail; j.recorded = true
      j
    jobs += job("Big Buck Bunny 60fps 4K", JobState.Done, "Done", 1, "")
    jobs += job("Sintel – Open Movie by Blender Foundation", JobState.Failed, "", -1, "")
    jobs.last.error = "Unable to download webpage: HTTP Error 403: Forbidden"
    jobs += job("Tears of Steel", JobState.Running, "Merging video and audio", -1, "")
    jobs += job("Cosmos Laundromat – First Cycle", JobState.Running, "Downloading", 0.42,
      "312.4 MiB of 743.9 MiB · 8.2 MiB/s · ETA 0:52")
    history = Vector(
      HistoryEntry(1765800000000L, "Big Buck Bunny 60fps 4K", "https://example.com/bbb", "/tmp/bbb.mp4", ""),
      HistoryEntry(1765900000000L, "Elephants Dream", "https://example.com/ed", "/tmp/ed.mkv", ""))
    which match
      case "options" => page.value = Page.Options
      case "sponsorblock" => page.value = Page.Options; section.value = "Chapters & SponsorBlock"
      case "all" => page.value = Page.AllOptions
      case "history" => page.value = Page.History
      case "settings" => page.value = Page.Settings
      case "chapters" => infoTab.value = "Chapters"
      case _ => infoTab.value = "Formats"
