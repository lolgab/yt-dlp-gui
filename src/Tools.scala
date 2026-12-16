// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

import java.io.File
import java.nio.file.{Files, StandardCopyOption}

/** Downloads yt-dlp, ffmpeg and Deno into the app's `bin` folder with the system's curl and tar. */
object Tools:
  def binDir: File = new File(Sys.dataDir, "bin")
  def installed(name: String): File = new File(binDir, Sys.exe(name))

  private def ytDlpAsset: String =
    if Sys.isWindows then "yt-dlp.exe"
    else if Sys.isMac then "yt-dlp_macos"
    else if Sys.arch == "aarch64" then "yt-dlp_linux_aarch64"
    else "yt-dlp_linux"

  private def ffmpegUrls: Seq[String] =
    val builds = "https://github.com/yt-dlp/FFmpeg-Builds/releases/download/latest/"
    if Sys.isWindows then Seq(builds + "ffmpeg-master-latest-win64-gpl.zip")
    else if Sys.isMac then
      val a = if Sys.arch == "aarch64" then "arm64" else "amd64"
      Seq("ffmpeg", "ffprobe").map(p => s"https://ffmpeg.martin-riedl.de/redirect/latest/macos/$a/release/$p.zip")
    else if Sys.arch == "aarch64" then Seq(builds + "ffmpeg-master-latest-linuxarm64-gpl.tar.xz")
    else Seq(builds + "ffmpeg-master-latest-linux64-gpl.tar.xz")

  private def denoUrl: String =
    val triple =
      if Sys.isWindows then "x86_64-pc-windows-msvc"
      else if Sys.isMac then (if Sys.arch == "aarch64" then "aarch64" else "x86_64") + "-apple-darwin"
      else (if Sys.arch == "aarch64" then "aarch64" else "x86_64") + "-unknown-linux-gnu"
    s"https://github.com/denoland/deno/releases/latest/download/deno-$triple.zip"

  /** Fetches `url` into `target`. */
  private def fetch(url: String, target: File): Either[String, File] =
    Sys.which("curl") match
      case None => Left("curl was not found.")
      case Some(curl) =>
        target.getParentFile.mkdirs()
        val (code, out) = Sys.run(curl, Seq("-L", "--fail", "-sS", "--retry", "2", "-o", Sys.toNative(target.getPath), url))
        if code == 0 && target.isFile then Right(target) else Left(s"Download failed: ${out.trim}")

  /** Unpacks a .zip or .tar.xz with tar (bsdtar on macOS and Windows reads zip), or unzip. */
  private def unpack(archive: File, into: File): Either[String, Unit] =
    into.mkdirs()
    val zip = archive.getName.endsWith(".zip")
    val tool =
      if zip && Sys.isLinux then Sys.which("unzip").map(u => u -> Seq("-o", "-q", archive.getPath, "-d", into.getPath))
        .orElse(Sys.which("bsdtar").map(t => t -> Seq("-xf", archive.getPath, "-C", into.getPath)))
      else Sys.which("tar").map(t => t -> Seq("-xf", Sys.toNative(archive.getPath), "-C", Sys.toNative(into.getPath)))
    tool match
      case None => Left(if zip then "unzip was not found." else "tar was not found.")
      case Some((program, args)) =>
        val (code, out) = Sys.run(program, args)
        if code == 0 then Right(()) else Left(s"Could not unpack ${archive.getName}: ${out.trim}")

  /** Moves the first file called `name` under `dir` into the bin folder. */
  private def take(dir: File, name: String): Either[String, File] =
    def find(f: File): Option[File] =
      if f.isFile && f.getName == name then Some(f)
      else Option(f.listFiles()).toSeq.flatten.iterator.map(find).collectFirst { case Some(x) => x }
    find(dir) match
      case None => Left(s"$name was not in the download.")
      case Some(f) =>
        val target = new File(binDir, name)
        Files.move(f.toPath, target.toPath, StandardCopyOption.REPLACE_EXISTING)
        target.setExecutable(true)
        Right(target)

  private def deleteTree(f: File): Unit =
    Option(f.listFiles()).toSeq.flatten.foreach(deleteTree)
    f.delete()

  private def guarded(body: => Either[String, String]): Either[String, String] =
    try body
    catch case e: Exception => Left(Option(e.getMessage).getOrElse(e.toString))

  /** The latest yt-dlp release binary. Blocks. */
  def installYtDlp(): Either[String, String] = guarded {
    val target = installed("yt-dlp")
    val tmp = new File(target.getPath + ".download")
    fetch(s"https://github.com/yt-dlp/yt-dlp/releases/latest/download/$ytDlpAsset", tmp).map { f =>
      Files.move(f.toPath, target.toPath, StandardCopyOption.REPLACE_EXISTING)
      target.setExecutable(true)
      target.getPath
    }
  }

  /** A static ffmpeg and ffprobe. Blocks. */
  def installFfmpeg(): Either[String, String] = guarded {
    val work = new File(binDir, "ffmpeg-download")
    deleteTree(work)
    try
      ffmpegUrls.foldLeft[Either[String, Unit]](Right(())) { (acc, url) =>
        acc.flatMap { _ =>
          val archive = new File(work, url.substring(url.lastIndexOf('/') + 1))
          fetch(url, archive).flatMap(a => unpack(a, new File(work, "x")))
        }
      }.flatMap { _ =>
        val x = new File(work, "x")
        for
          ff <- take(x, Sys.exe("ffmpeg"))
          _ <- take(x, Sys.exe("ffprobe"))
        yield ff.getPath
      }
    finally deleteTree(work)
  }

  /** Deno, the JavaScript runtime yt-dlp uses for YouTube. Blocks. */
  def installDeno(): Either[String, String] = guarded {
    val work = new File(binDir, "deno-download")
    deleteTree(work)
    try
      for
        a <- fetch(denoUrl, new File(work, "deno.zip"))
        _ <- unpack(a, new File(work, "x"))
        d <- take(new File(work, "x"), Sys.exe("deno"))
      yield d.getPath
    finally deleteTree(work)
  }

  /** The first line a program prints for its version, or an error. Blocks. */
  def version(program: String, arg: String = "--version"): Either[String, String] =
    try
      val (code, out) = Sys.run(program, Seq(arg))
      val lines = out.trim.linesIterator.toSeq
      if code == 0 then Right(lines.headOption.getOrElse("?")) else Left(lines.lastOption.getOrElse(s"exit code $code"))
    catch case e: Exception => Left(Option(e.getMessage).getOrElse(e.toString))

  /** Downloads a small file with curl, for thumbnails. Blocks. */
  def fetchBytes(url: String): Option[Array[Byte]] =
    try
      val tmp = File.createTempFile("ytdlpgui", ".img")
      try
        Sys.which("curl").flatMap { curl =>
          val (code, _) = Sys.run(curl, Seq("-L", "--fail", "-sS", "--max-time", "20", "-o", Sys.toNative(tmp.getPath), url))
          if code == 0 then Some(Files.readAllBytes(tmp.toPath)) else None
        }
      finally tmp.delete()
    catch case _: Exception => None
