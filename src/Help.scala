// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

/** One option from `yt-dlp --help`. */
final case class HelpOpt(flags: Seq[String], metavar: String, help: String):
  /** The long name, the one the app stores and passes. */
  def flag: String = flags.find(_.startsWith("--")).getOrElse(flags.head)

final case class HelpGroup(title: String, opts: Vector[HelpOpt])

/** Reads `yt-dlp --help`, so the All options list matches the installed version. */
object Help:
  def parse(text: String): Vector[HelpGroup] =
    val groups = Vector.newBuilder[HelpGroup]
    var title = ""
    var opts = Vector.newBuilder[HelpOpt]
    var cur: Option[HelpOpt] = None
    def flushOpt(): Unit = { cur.foreach(opts += _); cur = None }
    def flushGroup(): Unit =
      flushOpt()
      val v = opts.result()
      if title.nonEmpty && v.nonEmpty then groups += HelpGroup(title, v)
      opts = Vector.newBuilder[HelpOpt]
    for line <- text.linesIterator do
      if line.startsWith("  ") && !line.startsWith("   ") && line.trim.endsWith(":") then
        flushGroup()
        title = line.trim.stripSuffix(":")
      else if line.startsWith("    -") then
        flushOpt()
        val body = line.substring(4)
        val gap = body.indexOf("  ")
        val (head, desc) = if gap < 0 then (body.trim, "") else (body.substring(0, gap), body.substring(gap).trim)
        val parts = head.split(", ").toSeq
        val last = parts.last
        val sp = last.indexOf(' ')
        val flags = parts.init :+ (if sp < 0 then last else last.substring(0, sp))
        val metavar = if sp < 0 then "" else last.substring(sp + 1).trim
        cur = Some(HelpOpt(flags.map(_.trim), metavar, desc))
      else if line.startsWith("          ") && cur.nonEmpty then
        cur = cur.map(o => o.copy(help = (o.help + " " + line.trim).trim))
    flushGroup()
    groups.result()
