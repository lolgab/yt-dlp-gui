// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

import java.io.File
import scalaui.clipboard.Clipboard
import scalaui.ui.*
import scalaui.window.Key

/** The Downloads page: the link field, what is known about the link, and the queue. */
trait DownloadView:
  self: Gui =>

  private val queueFilter = Var("All")
  private val entryTable = TableState[Entry]()

  def downloadPage(w: Ui): Unit =
    w.scrollArea(w.availableHeight.max(200)) { sc =>
      clipboardOffer(sc)
      addCard(sc)
      infoCard(sc)
      queueList(sc)
    }

  private def clipboardOffer(w: Ui): Unit =
    clipOffer.foreach { link =>
      val st = w.style
      w.card() { c =>
        c.horizontal { h =>
          h.icon(Icons.paste, 16, st.accent)
          h.label("Link on the clipboard:", st.textWeak)
          fitted(h, link, (h.availableWidth - 260).max(120), st.text)
          h.trailing { r =>
            if r.primaryButton("Download", Icons.download).clicked then
              url.value = link; clipOffer = None; download()
            if r.button("Analyze").clicked then
              url.value = link; clipOffer = None; fetch()
            if r.iconButton(Icons.close, "Dismiss", size = 22).clicked then clipOffer = None
          }
        }
      }
    }

  private def addCard(w: Ui): Unit =
    val st = w.style
    w.card() { c =>
      c.horizontal { h =>
        val search = url.value.trim.nonEmpty && isSearchText(url.value.trim)
        val field = h.textEdit(url, width = (h.availableWidth - 330).max(220),
          hint = "Paste links (several are fine) or type words to search")
        if field.focused && h.ctx.input.keys.exists(_.key == Key.Enter) then download()
        if h.button("Paste", icon = Icons.paste).clicked then
          Clipboard.readText().foreach(t => url.value = t.trim)
          fetch()
        h.disabled(url.value.trim.isEmpty || fetching) { d =>
          if d.button(if search then "Search" else "Analyze", icon = Icons.search).clicked then fetch()
        }
        h.disabled(url.value.trim.isEmpty) { d =>
          if d.primaryButton("Download", Icons.download).clicked then download()
        }
      }
      c.space(2)
      c.horizontal { h =>
        h.label("Profile", st.textWeak)
        profileCombo(h, 200)
        h.space(6)
        h.segmented(opt("mode"), Seq("video", "audio"), m => if m == "video" then "Video" else "Audio")
        h.disabled(selectedFormat.nonEmpty || opts("customFormat").nonEmpty) { d =>
          if opts.video then
            choice(d, "res", Options.resolutions, 150)
            choice(d, "container", Options.containers, 120)
          else
            choice(d, "afmt", Options.audioFormats, 170)
            if opts("afmt") != "best" then choice(d, "aq", Options.audioQualities, 130)
        }
      }
      c.horizontal { h =>
        h.checkbox(flag("playlist"), "Whole playlist")
        h.checkbox(flag("subs"), "Subtitles")
        h.checkbox(flag("embedThumb"), "Cover art")
        val sb = settings.zoom(_.opts("sbRemove").nonEmpty)((x, v) =>
          x.copy(opts = x.opts.set("sbRemove", if v then "sponsor,selfpromo,interaction" else "")))
        h.tooltip(h.checkbox(sb, "Skip sponsors"), "Cut sponsor segments out with SponsorBlock")
        h.tooltip(h.checkbox(flag("archive"), "Skip downloaded"), "Skip items downloaded before (download archive)")
        h.trailing { r =>
          val folder = r.button(shortPath(s.outputDir), icon = Icons.folder)
          r.tooltip(folder, s"Save to ${s.outputDir}")
          if folder.clicked then chooseFolder("Save downloads to")(p => settings.update(_.copy(outputDir = p)))
        }
      }
      if ffmpeg.isEmpty && !toolsBusy && Options.needsFfmpeg(opts, selectedFormat) then
        c.horizontal { h =>
          h.icon(Icons.warning, 14, st.warning)
          h.label("This needs ffmpeg, which was not found.", st.warning)
          if h.button("Install ffmpeg", ButtonKind.Subtle).clicked then page.value = Page.Settings
        }
    }

  private def choice(ui: Ui, key: String, choices: Seq[(String, String)], width: Double): Unit =
    val v = opt(key)
    val keys = choices.map(_._1)
    val shown = if keys.contains(v.value) then keys else keys :+ v.value
    ui.comboBox(v, shown, width, k => choices.find(_._1 == k).fold(k)(_._2))

  private def infoCard(w: Ui): Unit =
    val st = w.style
    if fetching then
      w.card() { c =>
        c.horizontal { h =>
          h.spinner()
          h.label(if isSearchText(url.value.trim) then "Searching…" else "Reading the link…", st.textWeak)
        }
      }
    else if infoError.nonEmpty then
      w.card() { c =>
        c.horizontal { h =>
          h.icon(Icons.error, 16, st.danger)
          h.vertical(v => paragraph(v, infoError, st.danger, st.fontSize))
          h.trailing(r => if r.iconButton(Icons.close, "Dismiss", size = 22).clicked then infoError = "")
        }
      }
    else
      info.foreach { i =>
        w.card() { c =>
          c.horizontal { h =>
            thumbnail(h, i.thumbnail, 160, 90)
            h.space(6)
            val textWidth = (h.availableWidth - 48).max(160)
            h.vertical { v =>
              fitted(v, if i.isSearch then s"Search results for “${url.value.trim}”" else i.title, textWidth, st.textStrong, 16,
                Weight.SemiBold)
              val meta = Seq(
                i.uploader,
                if i.duration > 0 then Fmt.duration(i.duration) else "",
                i.uploadDate,
                if i.views >= 0 then f"${i.views}%,d views" else "",
                if i.entries.nonEmpty && !i.isSearch then s"${i.count} items" else "",
                if i.isLive then "LIVE" else "",
                i.extractor).filter(_.nonEmpty)
              fitted(v, meta.mkString(" · "), textWidth, st.textWeak)
              v.space(4)
              selectedFormat match
                case Some(f) =>
                  v.horizontal { r =>
                    r.badge(s"Format ${f.describe}")
                    if r.button("Use the profile's choice", ButtonKind.Subtle).clicked then formatTable.selected = None
                  }
                case None if i.isSearch => v.caption("Tick the results to download, then press Download.")
                case None if i.entries.nonEmpty =>
                  v.caption(s"${pickedEntries.size} of ${i.entries.size} items will be downloaded.")
                case None => v.caption(s"Will download: ${Options.summary(opts)}. Pick a format below to choose exactly.")
            }
            h.trailing(r => if r.iconButton(Icons.close, "Dismiss", size = 22).clicked then clearInfo())
          }
          val tabs = Seq(
            "Items" -> i.entries.nonEmpty,
            "Formats" -> i.formats.nonEmpty,
            "Chapters" -> i.chapters.nonEmpty,
            "Trim" -> (i.entries.isEmpty && !i.isLive),
            "Subtitles" -> i.subtitles.nonEmpty,
            "Details" -> i.description.nonEmpty).collect { case (t, true) => t }
          if tabs.nonEmpty then
            if !tabs.contains(infoTab.value) then infoTab.value = tabs.head
            c.space(4)
            c.tabBar(infoTab, tabs, t => t match
              case "Chapters" if pickedChapters.nonEmpty => s"Chapters (${pickedChapters.size})"
              case "Trim" if trimFrom.value.nonEmpty || trimTo.value.nonEmpty => "Trim •"
              case _ => t)
            c.space(4)
            infoTab.value match
              case "Items" => itemsTab(c, i)
              case "Formats" =>
                c.table(i.formats, formatColumns, formatTable, height = (i.formats.size.min(8) * 26 + 32).toDouble, rowHeight = 26)
              case "Chapters" => chaptersTab(c, i)
              case "Trim" => trimTab(c, i)
              case "Subtitles" => subtitlesTab(c, i)
              case _ =>
                c.scrollArea(160)(sc => paragraph(sc, i.description, st.text, st.fontSize))
        }
      }

  private def itemsTab(c: Ui, i: MediaInfo): Unit =
    val st = c.style
    c.horizontal { h =>
      if h.button("All", ButtonKind.Subtle).clicked then pickedEntries ++= i.entries.map(_.index)
      if h.button("None", ButtonKind.Subtle).clicked then pickedEntries.clear()
      if h.button("Invert", ButtonKind.Subtle).clicked then
        val now = pickedEntries.toSet
        pickedEntries.clear()
        pickedEntries ++= i.entries.map(_.index).filterNot(now)
      val total = i.entries.filter(e => pickedEntries(e.index)).map(_.duration).sum
      h.caption(s"${pickedEntries.size} ticked" + (if total > 0 then s" · ${Fmt.duration(total)}" else ""))
    }
    val cols = Seq(
      Column[Entry]("", 36) { (e, cell) =>
        val v = Var(pickedEntries(e.index))
        cell.checkbox(v, "")
        if v.value != pickedEntries(e.index) then
          if v.value then pickedEntries += e.index else pickedEntries -= e.index
      },
      Column[Entry]("#", 44)((e, cell) => cell.label(e.index.toString, st.textWeak)).sortBy(_.index),
      Column[Entry]("", 76)((e, cell) => thumbnail(cell, e.thumbnail, 64, 36)),
      Column[Entry]("Title", 360)((e, cell) => cell.label(e.title)).sortBy(_.title),
      Column[Entry]("Channel", 150)((e, cell) => cell.label(e.uploader, st.textWeak)).sortBy(_.uploader),
      Column[Entry]("Length", 70)((e, cell) =>
        cell.trailing(_.label(if e.duration > 0 then Fmt.duration(e.duration) else ""))).sortBy(_.duration))
    c.table(i.entries, cols, entryTable, height = (i.entries.size.min(6) * 42 + 32).toDouble, rowHeight = 42)

  private def chaptersTab(c: Ui, i: MediaInfo): Unit =
    c.caption("Tick chapters to download only those parts. Nothing ticked downloads everything.")
    c.grid { g =>
      for (ch, n) <- i.chapters.zipWithIndex do
        val v = Var(pickedChapters(n))
        g.row(
          _.checkbox(v, ch.title),
          _.caption(s"${Fmt.duration(ch.start)} – ${Fmt.duration(ch.end)}"))
        if v.value != pickedChapters(n) then
          if v.value then pickedChapters += n else pickedChapters -= n
    }
    c.checkbox(flag("keyframes"), "Precise cuts (re-encodes around the cut points)")

  private def trimTab(c: Ui, i: MediaInfo): Unit =
    c.horizontal { h =>
      h.label("From")
      h.textEdit(trimFrom, 100, hint = "0:00")
      h.label("to")
      h.textEdit(trimTo, 100, hint = if i.duration > 0 then Fmt.duration(i.duration) else "end")
      if (trimFrom.value.nonEmpty || trimTo.value.nonEmpty) && h.button("Clear", ButtonKind.Subtle).clicked then
        trimFrom.value = ""; trimTo.value = ""
    }
    c.caption("Times as 1:30, 1:02:03 or seconds. Leave both empty for the whole video. Needs ffmpeg.")
    c.checkbox(flag("keyframes"), "Precise cuts (re-encodes around the cut points)")

  private def subtitlesTab(c: Ui, i: MediaInfo): Unit =
    val st = c.style
    val langs = opts("subLangs").split(",").map(_.trim).filter(_.nonEmpty).toSeq
    c.horizontal { h =>
      h.checkbox(flag("subs"), "Download subtitles")
      h.checkbox(flag("autoSubs"), "Include automatic")
      h.checkbox(flag("embedSubs"), "Embed")
      h.caption(s"Languages: ${if langs.isEmpty then "none" else langs.mkString(", ")}")
    }
    c.caption("Click a language to add or remove it.")
    c.scrollArea(130) { sc =>
      sc.grid { g =>
        for row <- i.subtitles.grouped(4) do
          g.row(row.map { l => (cell: Ui) =>
            val on = langs.contains(l.code)
            val r = cell.selectableLabel(on, s"${l.name} (${l.code})" + (if l.auto then " · auto" else ""))
            if r.clicked then
              val next = if on then langs.filterNot(_ == l.code) else langs :+ l.code
              updateOpts(o => o.set("subLangs", next.mkString(","))
                .set(if l.auto then "autoSubs" else "subs", if on then o(if l.auto then "autoSubs" else "subs") else "true"))
          }*)
      }
    }
    if i.subtitles.isEmpty then c.label("No subtitles.", st.textWeak)

  private val formatColumns = Seq(
    Column[Format]("ID", 70)((f, c) => c.monospace(f.id)).sortBy(_.id),
    Column[Format]("Kind", 100)((f, c) => c.label(f.kind, if f.hasVideo && f.hasAudio then c.style.success else c.style.text)).sortBy(_.kind),
    Column[Format]("Resolution", 90)((f, c) => c.label(if f.hasVideo then f.resolution else "")).sortBy(_.height),
    Column[Format]("FPS", 44)((f, c) => c.label(if f.fps > 0 then f.fps.round.toString else "")).sortBy(_.fps),
    Column[Format]("Ext", 50)((f, c) => c.label(f.ext)).sortBy(_.ext),
    Column[Format]("Video", 110)((f, c) => c.label(if f.hasVideo then f.vcodec else "", c.style.textWeak)),
    Column[Format]("Audio", 90)((f, c) => c.label(if f.hasAudio then f.acodec else "", c.style.textWeak)),
    Column[Format]("Size", 84)((f, c) =>
      c.trailing(_.label(if f.size > 0 then (if f.approx then "≈ " else "") + Fmt.bytes(f.size.toDouble) else ""))).sortBy(_.size),
    Column[Format]("Bitrate", 70)((f, c) => c.trailing(_.label(if f.tbr > 0 then f"${f.tbr}%.0f k" else ""))).sortBy(_.tbr),
    Column[Format]("Note", 120)((f, c) => c.label(f.note, c.style.textWeak)))

  private def queueList(w: Ui): Unit =
    val st = w.style
    w.space(6)
    w.horizontal { h =>
      h.label("Queue", st.textStrong, size = 15, weight = Weight.SemiBold)
      h.space(8)
      h.segmented(queueFilter, Seq("All", "Active", "Done", "Failed"))
      h.trailing { r =>
        r.disabled(!jobs.exists(_.active)) { d =>
          if d.button("Stop all", ButtonKind.Subtle).clicked then jobs.foreach(j => if j.active then j.cancel())
        }
        r.disabled(!jobs.exists(!_.active)) { d =>
          if d.button("Clear finished", ButtonKind.Subtle).clicked then jobs.filterInPlace(_.active)
        }
      }
    }
    val shown = jobs.reverseIterator.filter { j =>
      queueFilter.value match
        case "Active" => j.active
        case "Done" => j.state == JobState.Done
        case "Failed" => j.state == JobState.Failed || j.state == JobState.Cancelled
        case _ => true
    }.toSeq
    if shown.isEmpty then
      w.space(8)
      w.weak(if jobs.isEmpty then "Nothing yet. Paste a link above and press Download, or drop a text file of links here."
        else "Nothing here.")
    else
      var remove: Option[Job] = None
      for job <- shown do w.id(job.id)(row => if jobRow(row, job) then remove = Some(job))
      remove.foreach(jobs -= _)

  /** One download. Returns true when the user removed it. */
  private def jobRow(ui: Ui, job: Job): Boolean =
    val st = ui.style
    var removed = false
    ui.card() { c =>
      c.horizontal { h =>
        thumbnail(h, job.thumbnail, 112, 63)
        h.space(4)
        val textWidth = (h.availableWidth - (if job.state == JobState.Done then 130 else 160)).max(160)
        h.vertical { v =>
          fitted(v, job.title, textWidth, st.textStrong)
          v.horizontal { r =>
            val (text, color) = job.state match
              case JobState.Queued => ("Queued", st.textWeak)
              case JobState.Running => (job.phase, st.info)
              case JobState.Done => ("Done", st.success)
              case JobState.Failed => ("Failed", st.danger)
              case JobState.Cancelled => ("Stopped", st.warning)
            r.badge(text, color)
            if job.item.nonEmpty then r.caption(s"Item ${job.item}")
            if job.state == JobState.Running && job.detail.nonEmpty then r.caption(job.detail)
            if job.state == JobState.Done then job.files.lastOption.foreach(f => r.caption(new File(f).getName))
          }
          job.state match
            case JobState.Running =>
              if job.fraction >= 0 then v.progressBar(job.fraction, textWidth) else v.progressIndeterminate(textWidth)
            case JobState.Failed if job.error.nonEmpty => fitted(v, YtDlp.explain(job.error), textWidth, st.danger)
            case _ => ()
        }
        h.trailing { r =>
          job.state match
            case JobState.Queued | JobState.Running =>
              if r.button("Stop", icon = Icons.stop).clicked then job.cancel()
            case JobState.Done =>
              val file = job.files.lastOption
              if r.iconButton(Icons.play, "Open").clicked then file.foreach(Sys.open)
              if r.iconButton(Icons.folderOpen, "Show in folder").clicked then file.fold(Sys.open(s.outputDir))(Sys.reveal)
              if r.iconButton(Icons.close, "Remove from the list").clicked then removed = true
            case JobState.Failed | JobState.Cancelled =>
              val label = if job.state == JobState.Cancelled then "Resume" else "Retry"
              if r.button(label, icon = Icons.refresh).clicked then retry(job)
              if r.iconButton(Icons.close, "Remove from the list").clicked then removed = true
        }
      }
      if !job.active || job.log.nonEmpty then
        c.collapsing("Details") { l =>
          l.horizontal { h =>
            h.caption(job.url)
            h.trailing { r =>
              if r.button("Copy command", ButtonKind.Subtle, Icons.copy).clicked then
                Clipboard.writeText(YtDlp.commandLine(job.program, job.args))
                r.ctx.toast("Command copied", ToastKind.Success)
            }
          }
          val text = Var(job.log.mkString("\n"))
          l.textArea(text, rows = 4, maxRows = 12, mono = true, wrap = false)
        }
    }
    removed
