// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

import java.io.{BufferedReader, File, InputStreamReader}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.scalanative.meta.LinktimeInfo
import scala.scalanative.runtime.Platform

/** OS facts and helpers. A single-file (Cosmopolitan) build is one executable for every OS, so everything here is
  * decided at run time.
  *
  * On Windows, Cosmopolitan presents paths the Unix way (`/c/Users/me`). The app keeps paths in that form and converts
  * them with [[toNative]] only where a Windows program reads them (yt-dlp's arguments), and with [[fromNative]] where a
  * Windows program wrote them (yt-dlp's output, environment variables).
  */
object Sys:
  val isWindows: Boolean = Platform.isWindows()
  val isMac: Boolean = !isWindows && Platform.isMac()
  val isLinux: Boolean = !isWindows && !isMac

  /** The CPU this half of the executable was built for (the x86_64 half also runs on Windows on ARM). */
  val arch: String = LinktimeInfo.target.arch

  val osName: String = if isWindows then "Windows" else if isMac then "macOS" else "Linux"

  private val UnixDrive = "^/([A-Za-z])(/.*)?$".r
  private val DosDrive = "^([A-Za-z]):[\\\\/]?(.*)$".r

  /** `/c/Users/me` to `C:\Users\me` on Windows; unchanged elsewhere. */
  def toNative(p: String): String =
    if !isWindows then p
    else
      p match
        case UnixDrive(d, rest) => s"${d.toUpperCase}:" + (if rest == null then "\\" else rest.replace('/', '\\'))
        case _ => p.replace('/', '\\')

  /** `C:\Users\me` to `/c/Users/me` on Windows; unchanged elsewhere. */
  def fromNative(p: String): String =
    if !isWindows then p
    else
      p match
        case DosDrive(d, rest) => s"/${d.toLowerCase}/" + rest.replace('\\', '/')
        case _ => p.replace('\\', '/')

  def env(name: String): Option[String] = Option(System.getenv(name)).filter(_.nonEmpty)

  lazy val home: String =
    if isWindows then env("USERPROFILE").map(fromNative).orElse(env("HOME")).getOrElse("/c/")
    else env("HOME").orElse(Option(System.getProperty("user.home"))).getOrElse("/")

  def defaultDownloadDir: String =
    val d = new File(home, "Downloads")
    if d.isDirectory then d.getPath else home

  /** Where settings and a downloaded yt-dlp live. */
  lazy val dataDir: File =
    val dir =
      if isWindows then new File(env("APPDATA").map(fromNative).getOrElse(home + "/AppData/Roaming"), "yt-dlp-gui")
      else if isMac then new File(home, "Library/Application Support/yt-dlp-gui")
      else new File(env("XDG_CONFIG_HOME").getOrElse(home + "/.config"), "yt-dlp-gui")
    dir.mkdirs()
    dir

  def exe(name: String): String = if isWindows then name + ".exe" else name

  /** Directories a program launched from the Finder or a desktop menu may miss in its PATH. */
  private def extraDirs: Seq[String] =
    val local = Seq(new File(dataDir, "bin").getPath, home + "/.local/bin", home + "/bin")
    if isMac then local ++ Seq("/opt/homebrew/bin", "/usr/local/bin", "/opt/local/bin", "/usr/bin")
    else if isLinux then local ++ Seq("/usr/local/bin", "/usr/bin", "/snap/bin", "/var/lib/flatpak/exports/bin")
    else
      Seq(new File(dataDir, "bin").getPath) ++
        env("LOCALAPPDATA").map(fromNative).toSeq.flatMap(l =>
          Seq(l + "/Microsoft/WinGet/Links", l + "/Programs/yt-dlp")) ++
        Seq(home + "/scoop/shims", "/c/ProgramData/chocolatey/bin")

  /** The PATH entries, in whichever form the environment has them (Cosmopolitan rewrites PATH to `/c/...:/d/...`). */
  def pathDirs: Seq[String] =
    val raw = env("PATH").getOrElse("")
    val parts =
      if isWindows && raw.contains(';') then raw.split(';').toSeq.map(fromNative)
      else raw.split(':').toSeq
    parts.filter(_.nonEmpty)

  /** The PATH given to child processes: the inherited one plus [[extraDirs]], so yt-dlp finds ffmpeg installed with
    * Homebrew even when the app was started from the Finder. Windows keeps its own. */
  def childPath: Option[String] =
    if isWindows then None
    else Some((pathDirs ++ extraDirs.filterNot(pathDirs.contains)).distinct.mkString(":"))

  /** Looks a program up in the PATH and the usual install directories. */
  def which(program: String): Option[String] =
    val name = exe(program)
    (pathDirs ++ extraDirs).distinct.iterator
      .map(d => new File(d, name))
      .find(f => f.isFile && (isWindows || f.canExecute))
      .map(_.getPath)

  /** Starts a program with `args`. The output is merged into one stream; Python is told to write UTF-8. */
  def start(program: String, args: Seq[String]): Process =
    val pb = new ProcessBuilder((program +: args)*)
    pb.redirectErrorStream(true)
    val env = pb.environment()
    env.put("PYTHONIOENCODING", "utf-8")
    env.put("PYTHONUTF8", "1")
    env.put("NO_COLOR", "1")
    childPath.foreach(p => env.put("PATH", p))
    pb.start()

  /** Runs a program to completion and returns its exit code and merged output. Blocks: call from a worker thread. */
  def run(program: String, args: Seq[String]): (Int, String) =
    val p = start(program, args)
    val out = readAll(p)
    (p.waitFor(), out)

  def readAll(p: Process): String =
    val r = new BufferedReader(new InputStreamReader(p.getInputStream, StandardCharsets.UTF_8))
    val sb = new java.lang.StringBuilder
    val buf = new Array[Char](65536)
    var n = r.read(buf)
    while n >= 0 do
      sb.append(buf, 0, n)
      n = r.read(buf)
    sb.toString

  /** Opens a file or folder with the default application. */
  def open(path: String): Unit =
    scalaui.window.Platform.openUrl(toNative(path))

  /** Shows a file in the file manager, selected where the OS allows it. */
  def reveal(path: String): Unit =
    val f = new File(path)
    try
      if isMac then start("/usr/bin/open", Seq("-R", path))
      else if isWindows then open(Option(f.getParentFile).map(_.getPath).getOrElse(path))
      else open(if f.isDirectory then path else Option(f.getParentFile).map(_.getPath).getOrElse(path))
    catch case _: Exception => ()

  /** A desktop notification (macOS and Linux with notify-send; Windows has no command-line way). */
  def notify(title: String, body: String): Unit =
    def as(t: String) = "\"" + t.replace("\\", "\\\\").replace("\"", "\\\"") + "\""
    background("notify") {
      try
        if isMac then run("/usr/bin/osascript", Seq("-e", s"display notification ${as(body)} with title ${as(title)}"))
        else if isLinux then which("notify-send").foreach(n => run(n, Seq("-a", "yt-dlp GUI", title, body)))
      catch case _: Exception => ()
    }

  /** Runs `body` on a new daemon thread. */
  def background(name: String)(body: => Unit): Unit =
    val t = new Thread(() => body, name)
    t.setDaemon(true)
    t.start()

  /** Splits a command line the way a POSIX shell would, without expansions: quotes group, backslash escapes. */
  def splitArgs(s: String): Seq[String] =
    val out = scala.collection.mutable.ArrayBuffer.empty[String]
    val cur = new StringBuilder
    var inArg = false
    var quote = 0.toChar
    var i = 0
    while i < s.length do
      val c = s.charAt(i)
      if quote != 0 then
        if c == quote then quote = 0
        else if c == '\\' && quote == '"' && i + 1 < s.length then { i += 1; cur += s.charAt(i) }
        else cur += c
      else if c == '"' || c == '\'' then { quote = c; inArg = true }
      else if c == '\\' && i + 1 < s.length then { i += 1; cur += s.charAt(i); inArg = true }
      else if c.isWhitespace then
        if inArg then { out += cur.toString; cur.clear(); inArg = false }
      else { cur += c; inArg = true }
      i += 1
    if inArg then out += cur.toString
    out.toSeq

  def readFile(f: File): Option[String] =
    try if f.isFile then Some(new String(Files.readAllBytes(f.toPath), StandardCharsets.UTF_8)) else None
    catch case _: Exception => None

  def writeFile(f: File, text: String): Unit =
    try
      f.getParentFile.mkdirs()
      Files.write(f.toPath, text.getBytes(StandardCharsets.UTF_8))
    catch case _: Exception => ()
