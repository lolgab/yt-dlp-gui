// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

import java.io.File
import scalaui.clipboard.Clipboard
import scalaui.ui.*

/** The History page: every finished download, searchable. */
trait HistoryView:
  self: Gui =>

  private val historyQuery = Var("")
  private val historyTable = TableState[HistoryEntry]()

  def historyPage(w: Ui): Unit =
    val st = w.style
    val q = historyQuery.value.trim.toLowerCase
    val rows = history.reverse.filter(e => q.isEmpty || e.title.toLowerCase.contains(q) || e.url.toLowerCase.contains(q) ||
      e.file.toLowerCase.contains(q))
    w.card() { c =>
      c.horizontal { h =>
        h.icon(Icons.clock, 18, st.accent)
        h.label("History", st.textStrong, size = 16, weight = Weight.SemiBold)
        h.caption(s"${history.size} downloads")
        h.trailing { r =>
          r.searchBox(historyQuery, "Search titles, links, files", 260)
          r.disabled(history.isEmpty) { d =>
            if d.button("Clear", ButtonKind.Subtle).clicked then
              history = Vector.empty
              History.save(history)
          }
        }
      }
      c.horizontal { h =>
        val sel = historyTable.selected.filter(rows.contains)
        h.disabled(sel.isEmpty) { d =>
          val e = sel.orNull
          val exists = e != null && e.file.nonEmpty && new File(e.file).exists
          d.disabled(!exists) { dd =>
            if dd.button("Open", icon = Icons.play).clicked then Sys.open(e.file)
            if dd.button("Show in folder", icon = Icons.folderOpen).clicked then Sys.reveal(e.file)
          }
          if d.button("Download again", icon = Icons.download).clicked then downloadAgain(e)
          if d.button("Copy link", icon = Icons.copy).clicked then
            Clipboard.writeText(e.url)
            d.ctx.toast("Link copied", ToastKind.Success)
          if d.button("Open link", icon = Icons.externalLink).clicked then Sys.open(e.url)
          if d.button("Remove", ButtonKind.Subtle).clicked then
            history = history.filterNot(_ == e)
            History.save(history)
            historyTable.selected = None
        }
      }
    }
    if rows.isEmpty then w.weak(if history.isEmpty then "Finished downloads show up here." else "No matches.")
    else
      val cols = Seq(
        Column[HistoryEntry]("Date", 130)((e, c) => c.label(Fmt.date(e.time), c.style.textWeak)).sortBy(_.time),
        Column[HistoryEntry]("", 76)((e, c) => thumbnail(c, e.thumbnail, 64, 36)),
        Column[HistoryEntry]("Title", 330)((e, c) => c.label(e.title)).sortBy(_.title.toLowerCase),
        Column[HistoryEntry]("File", 220)((e, c) =>
          c.label(if e.file.isEmpty then "" else new File(e.file).getName,
            if e.file.nonEmpty && !new File(e.file).exists then c.style.danger else c.style.textWeak)),
        Column[HistoryEntry]("Link", 220)((e, c) => c.label(e.url, c.style.textWeak)).sortBy(_.url))
      w.table(rows, cols, historyTable, height = w.availableHeight.max(160), rowHeight = 42)
