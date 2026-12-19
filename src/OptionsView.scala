// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

import scalaui.clipboard.Clipboard
import scalaui.ui.*

/** The Options pages: curated sections, every option of `yt-dlp --help`, profiles and the command preview. */
trait OptionsView:
  self: Gui =>

  private val newProfile = Var("")
  private val helpQuery = Var("")

  // ---- profiles ----

  /** Options that describe the machine or the account rather than what to download; profiles leave them alone. */
  private val envSections = Set("Download", "Network", "Sign in")
  private def isEnv(key: String): Boolean =
    key == "profile" || key == "tempDir" || key == "archiveFile" ||
      Options.sections.exists(s => envSections(s.title) && s.opts.exists(_.key == key))

  private def profiles: Seq[(String, Opts)] = Settings.builtIn ++ Settings.userProfiles()
  private def ownPart(o: Opts): Map[String, String] = o.values.filterNot((k, _) => isEnv(k))

  def applyProfile(name: String): Unit =
    profiles.find(_._1 == name).foreach { (_, p) =>
      updateOpts(o => Opts(o.values.filter((k, _) => isEnv(k)) ++ ownPart(p) + ("profile" -> name)))
    }

  def profileCombo(ui: Ui, width: Double): Unit =
    val all = profiles
    val current = opts("profile")
    val edited = all.find(_._1 == current).forall(p => ownPart(p._2) != ownPart(opts))
    val names = all.map(_._1)
    val baseline = if names.contains(current) && !edited then current else ""
    val sel = Var(baseline)
    ui.comboBox(sel, ("" +: names).distinct, width, n =>
      if n.isEmpty then (if current.isEmpty then "Custom" else s"$current (edited)") else n)
    if sel.value != baseline && sel.value.nonEmpty then applyProfile(sel.value)

  private def profileBar(ui: Ui): Unit =
    ui.card() { c =>
      c.horizontal { h =>
        h.label("Profile", h.style.textWeak)
        profileCombo(h, 220)
        h.space(10)
        h.textEdit(newProfile, 180, hint = "New profile name")
        h.disabled(newProfile.value.trim.isEmpty) { d =>
          if d.button("Save as profile", icon = Icons.save).clicked then
            val name = Settings.safeName(newProfile.value)
            Settings.saveProfile(name, Opts(ownPart(opts)))
            updateOpts(_.set("profile", name))
            newProfile.value = ""
            h.ctx.toast(s"Saved profile “$name”", ToastKind.Success)
        }
        val user = Settings.userProfiles().map(_._1)
        if user.contains(opts("profile")) then
          if h.button("Update", ButtonKind.Subtle).clicked then Settings.saveProfile(opts("profile"), Opts(ownPart(opts)))
          if h.button("Delete", ButtonKind.Subtle).clicked then
            Settings.deleteProfile(opts("profile"))
            updateOpts(_.remove("profile"))
      }
    }

  // ---- curated sections ----

  def optionsPage(w: Ui): Unit =
    val st = w.style
    val sec = Options.sections.find(_.title == section.value).getOrElse(Options.sections.head)
    w.scrollArea(w.availableHeight.max(200)) { sc =>
      profileBar(sc)
      sc.card() { c =>
        c.horizontal { h =>
          h.icon(sec.icon, 18, st.accent)
          h.label(sec.title, st.textStrong, size = 16, weight = Weight.SemiBold)
          h.trailing { r =>
            val changed = sec.opts.exists(o => opts.has(o.key))
            r.disabled(!changed) { d =>
              if d.button("Reset this page", ButtonKind.Subtle).clicked then
                updateOpts(o => sec.opts.foldLeft(o)((acc, x) => acc.remove(x.key)))
            }
          }
        }
        paragraph(c, sec.intro, st.textWeak, st.fontSize)
        c.space(6)
        c.grid { g =>
          for o <- sec.opts if o.when(opts) do optionRow(g, o)
        }
        if sec.title == "Files" then templateHelp(c)
      }
      commandPreview(sc)
    }

  private def optionRow(g: Grid, o: Opt): Unit =
    val missingFfmpeg = o.ffmpeg && ffmpeg.isEmpty
    val flagName = o.kind match
      case Kind.Flag(f) => f
      case Kind.Text(f, _, _, _, _) => f
      case Kind.Choice(f, _) => f
      case Kind.PathField(f, _, _) => f
      case Kind.Multi(f, _) => f
    val tip = Seq(o.help, if flagName.nonEmpty then s"yt-dlp $flagName" else "",
      if missingFfmpeg then "Needs ffmpeg, which was not found." else "").filter(_.nonEmpty).mkString("\n")
    def withTip(r: Response, ui: Ui) = if tip.nonEmpty then ui.tooltip(r, tip)
    def label(ui: Ui) =
      ui.horizontal { h =>
        val r = h.label(o.label, if missingFfmpeg then h.style.textWeak else h.style.text)
        withTip(r, h)
        if missingFfmpeg then h.icon(Icons.warning, 12, h.style.warning)
      }
    o.kind match
      case Kind.Flag(_) =>
        g.row(_ => (), cell => cell.horizontal { h =>
          withTip(h.checkbox(flag(o.key), o.label), h)
          if missingFfmpeg then h.icon(Icons.warning, 12, h.style.warning)
          if o.help.nonEmpty then h.caption(o.help.takeWhile(_ != '.'))
        })
      case Kind.Text(_, hint, width, mono, secret) =>
        g.row(label, cell => withTip(if secret then cell.passwordEdit(opt(o.key), width, hint) else cell.textEdit(opt(o.key), width, mono, hint), cell))
      case Kind.Choice(_, choices) =>
        g.row(label, cell =>
          val v = opt(o.key)
          val keys = choices.map(_._1)
          withTip(cell.comboBox(v, if keys.contains(v.value) then keys else keys :+ v.value, 240,
            k => choices.find(_._1 == k).fold(k)(_._2)), cell))
      case Kind.PathField(_, folder, hint) =>
        g.row(label, cell => cell.horizontal { h =>
          withTip(h.textEdit(opt(o.key), 300, hint = hint), h)
          if h.button("Choose…").clicked then
            if folder then chooseFolder(o.label)(p => updateOpts(_.set(o.key, p)))
            else chooseFile(o.label)(p => updateOpts(_.set(o.key, p)))
          if opts(o.key).nonEmpty && h.iconButton(Icons.close, "Clear", size = 22).clicked then updateOpts(_.remove(o.key))
        })
      case Kind.Multi(_, choices) =>
        g.row(label, cell => cell.vertical { v =>
          val picked = opts(o.key).split(",").map(_.trim).filter(_.nonEmpty).toSet
          for row <- choices.grouped(3) do
            v.horizontal { h =>
              for (value, text) <- row do
                val b = Var(picked(value))
                h.checkbox(b, text)
                if b.value != picked(value) then
                  val next = choices.map(_._1).filter(k => if k == value then b.value else picked(k))
                  updateOpts(_.set(o.key, next.mkString(",")))
            }
        })

  private def templateHelp(c: Ui): Unit =
    val st = c.style
    c.space(6)
    c.separatorLabel("File name templates")
    c.grid { g =>
      for (t, label) <- Options.templates do
        g.row(
          cell => if cell.button(label, ButtonKind.Subtle).clicked then updateOpts(_.set("template", t)),
          _.monospace(t, st.textWeak))
    }
    c.horizontal { h =>
      h.caption("Fields: title, id, uploader, upload_date, playlist_title, playlist_index, ext, resolution… ")
      h.hyperlink("All fields", "https://github.com/yt-dlp/yt-dlp#output-template")
    }

  /** The command these options run, for a sample link. */
  private def commandPreview(w: Ui): Unit =
    val st = w.style
    w.card() { c =>
      c.horizontal { h =>
        h.label("Command", st.textStrong, weight = Weight.SemiBold)
        h.caption("what a download runs with these options")
        h.trailing { r =>
          if r.button("Copy", ButtonKind.Subtle, icon = Icons.copy).clicked then
            Clipboard.writeText(command)
            r.ctx.toast("Command copied", ToastKind.Success)
        }
      }
      val text = Var(command)
      c.textArea(text, rows = 2, maxRows = 6, mono = true)
    }

  private def command: String =
    val p = programs.getOrElse(YtDlp.Programs("yt-dlp", ffmpeg, deno))
    val args = YtDlp.downloadArgs("URL", s, p, None, Nil)
    // leave out the progress plumbing; it is the same for every download
    val shown = args.dropWhile(_ != "-P")
    YtDlp.commandLine("yt-dlp", shown)

  // ---- every option from yt-dlp --help ----

  def allOptionsPage(w: Ui): Unit =
    val st = w.style
    w.card() { c =>
      c.horizontal { h =>
        h.icon(Icons.terminal, 18, st.accent)
        h.label("All yt-dlp options", st.textStrong, size = 16, weight = Weight.SemiBold)
        h.trailing { r =>
          r.searchBox(helpQuery, "Search options", 240)
          r.disabled(opts.raw.isEmpty) { d =>
            if d.button("Turn all off", ButtonKind.Subtle).clicked then
              updateOpts(o => Opts(o.values.filterNot(_._1.startsWith("raw:"))))
          }
        }
      }
      paragraph(c, "Every option of the installed yt-dlp, read from its --help. Ticked options are added to each " +
        "download after the ones from the other pages. Options the app manages itself (output, progress, printing) are " +
        "hidden.", st.textWeak, st.fontSize)
      if opts.raw.nonEmpty then
        c.horizontal { h =>
          h.caption("On:")
          for (f, v) <- opts.raw.take(8) do h.badge(if v.isEmpty then f else s"$f $v")
          if opts.raw.size > 8 then h.caption(s"and ${opts.raw.size - 8} more")
        }
    }
    if help.isEmpty then
      w.weak(if toolsBusy then "Reading yt-dlp's options…" else "yt-dlp was not found. Set it up in Settings.")
    else
      val q = helpQuery.value.trim.toLowerCase
      w.scrollArea(w.availableHeight.max(200)) { sc =>
        for g <- help do
          val shown = g.opts.filter(o => !Options.managed(o.flag) &&
            (q.isEmpty || o.flags.exists(_.toLowerCase.contains(q)) || o.help.toLowerCase.contains(q)))
          if shown.nonEmpty then
            val on = shown.count(o => opts.has("raw:" + o.flag))
            val title = s"${g.title} (${shown.size})" + (if on > 0 then s" · $on on" else "")
            // searching opens every group: a new id gives a fresh collapsing state
            sc.id(if q.isEmpty then g.title else g.title + "?") { gi =>
              gi.collapsing(title, defaultOpen = q.nonEmpty) { cc =>
                for o <- shown do cc.id(o.flag)(row => helpRow(row, o))
              }
            }
      }

  private def helpRow(ui: Ui, o: HelpOpt): Unit =
    val st = ui.style
    val key = "raw:" + o.flag
    ui.horizontal { h =>
      val enabled = Var(opts.has(key))
      h.checkbox(enabled, "")
      if enabled.value != opts.has(key) then
        updateOpts(x => if enabled.value then x.set(key, "") else x.remove(key))
      h.monospace(o.flags.mkString(", "), if enabled.value then st.accent else st.textStrong)
      if o.metavar.nonEmpty then
        if enabled.value then h.textEdit(opt(key), 220, mono = true, hint = o.metavar)
        else h.caption(o.metavar)
    }
    ui.indent(i => paragraph(i, o.help, st.textWeak))
