// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

import java.io.File

/** A finished download. */
final case class HistoryEntry(time: Long, title: String, url: String, file: String, thumbnail: String)

/** Finished downloads, one tab-separated line each in the data directory. */
object History:
  private val Max = 5000
  def file: File = new File(Sys.dataDir, "history.tsv")

  def load(): Vector[HistoryEntry] =
    Sys.readFile(file).toVector.flatMap(_.linesIterator).flatMap { line =>
      line.split("\t", -1).map(Settings.unescape) match
        case Array(t, title, url, f, thumb) => t.toLongOption.map(HistoryEntry(_, title, url, f, thumb))
        case _ => None
    }

  def save(entries: Seq[HistoryEntry]): Unit =
    Sys.writeFile(file, entries.takeRight(Max).map { e =>
      Seq(e.time.toString, e.title, e.url, e.file, e.thumbnail).map(Settings.escape).mkString("\t")
    }.mkString("", "\n", if entries.isEmpty then "" else "\n"))
