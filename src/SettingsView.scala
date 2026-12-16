// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

import scalaui.ui.*

/** The Settings page: the programs the app runs and how the app behaves. */
trait SettingsView:
  self: Gui =>

  def settingsPage(w: Ui): Unit =
    val st = w.style
    w.scrollArea(w.availableHeight.max(200)) { sc =>
      sc.card() { c =>
        c.label("Programs", st.textStrong, size = 16, weight = Weight.SemiBold)
        paragraph(c, "yt-dlp does the downloading. ffmpeg merges video and audio, converts and cuts. Deno solves " +
          "YouTube's JavaScript challenges. Leave a path empty to find the program automatically; the buttons download " +
          s"official builds into ${shortPath(Tools.binDir.getPath)}.", st.textWeak, st.fontSize)
        c.space(4)
        c.grid { g =>
          g.row(_.label("yt-dlp"), programField(_, field(_.ytDlpPath)((x, v) => x.copy(ytDlpPath = v)), ytDlp))
          g.row(_ => (), status(_, ytDlpOk, ytDlpStatus))
          g.row(_ => (), _.horizontal { h =>
            h.disabled(installing.nonEmpty) { d =>
              if d.button("Download latest", icon = Icons.download).clicked then install("yt-dlp")(Tools.installYtDlp())
              if d.button("Update", icon = Icons.refresh).clicked then updateYtDlp(nightly = false)
              if d.button("Switch to nightly", ButtonKind.Subtle).clicked then updateYtDlp(nightly = true)
            }
            if installing == "yt-dlp" then h.spinner(14)
          })
          g.row(_.label("ffmpeg"), programField(_, field(_.ffmpegPath)((x, v) => x.copy(ffmpegPath = v)), ffmpeg))
          g.row(_ => (), status(_, ffmpeg.nonEmpty, if ffmpeg.isEmpty then "Not found: merging, converting and cutting are off"
            else ffmpegStatus))
          g.row(_ => (), _.horizontal { h =>
            h.disabled(installing.nonEmpty) { d =>
              if d.button(if ffmpeg.isEmpty then "Download ffmpeg" else "Download again", icon = Icons.download).clicked then
                install("ffmpeg")(Tools.installFfmpeg())
            }
            if installing == "ffmpeg" then h.spinner(14)
          })
          g.row(_.label("Deno"), _.horizontal { h =>
            h.label(deno.fold("not found")(shortPath), if deno.isEmpty then st.textWeak else st.text)
          })
          g.row(_ => (), status(_, deno.nonEmpty, if deno.isEmpty then "Not found: YouTube may offer few or no formats"
            else denoStatus))
          g.row(_ => (), _.horizontal { h =>
            h.disabled(installing.nonEmpty) { d =>
              if d.button(if deno.isEmpty then "Download Deno" else "Download again", icon = Icons.download).clicked then
                install("Deno")(Tools.installDeno())
            }
            if installing == "Deno" then h.spinner(14)
            if h.button("Check again", ButtonKind.Subtle).clicked then redetect()
          })
        }
      }
      sc.card() { c =>
        c.label("Downloads", st.textStrong, size = 16, weight = Weight.SemiBold)
        c.grid { g =>
          g.row(_.label("Save to"), _.horizontal { h =>
            h.label(shortPath(s.outputDir))
            if h.button("Choose…").clicked then chooseFolder("Save downloads to")(p => settings.update(_.copy(outputDir = p)))
            if h.button("Open", ButtonKind.Subtle).clicked then Sys.open(s.outputDir)
          })
          g.row(_.label("At once"), _.comboBox(field(_.maxParallel)((x, v) => x.copy(maxParallel = v)), 1 to 8, 80))
          g.row(_.label("Search on"), _.comboBox(field(_.search)((x, v) => x.copy(search = v)),
            Seq("ytsearch", "ytsearchdate", "scsearch", "bilisearch", "nicosearch"), 200, {
              case "ytsearch" => "YouTube"
              case "ytsearchdate" => "YouTube, newest first"
              case "scsearch" => "SoundCloud"
              case "bilisearch" => "Bilibili"
              case "nicosearch" => "Niconico"
              case x => x
            }))
          g.row(_.label("Extra options"), _.textEdit(field(_.extraArgs)((x, v) => x.copy(extraArgs = v)), 380, mono = true,
            hint = "--some-option value"))
        }
        c.caption("Extra options are added to every download as written, after everything else.")
      }
      sc.card() { c =>
        c.label("App", st.textStrong, size = 16, weight = Weight.SemiBold)
        c.toggleSwitch(field(_.watchClipboard)((x, v) => x.copy(watchClipboard = v)), "Offer links found on the clipboard")
        c.toggleSwitch(field(_.notifications)((x, v) => x.copy(notifications = v)), "Notify when a download ends while the window is in the background")
        c.toggleSwitch(field(_.autoUpdate)((x, v) => x.copy(autoUpdate = v)), "Update yt-dlp when the app starts")
        c.toggleSwitch(field(_.darkTheme)((x, v) => x.copy(darkTheme = v)), "Dark theme")
        c.horizontal { h =>
          h.caption(s"Settings, profiles and history are in ${shortPath(Sys.dataDir.getPath)}")
          if h.button("Open", ButtonKind.Subtle).clicked then Sys.open(Sys.dataDir.getPath)
        }
      }
      sc.card() { c =>
        c.label("About", st.textStrong, size = 16, weight = Weight.SemiBold)
        paragraph(c, s"yt-dlp GUI ${BuildInfo.version}. Free software under the GNU General Public License, version 3 or later. " +
          "It runs yt-dlp (Unlicense), ffmpeg (LGPL/GPL) and Deno (MIT), which are separate programs.", st.textWeak, st.fontSize)
        c.horizontal { h =>
          h.hyperlink("Source code", BuildInfo.homepage)
          h.hyperlink("Report a problem", BuildInfo.homepage + "/issues")
          h.hyperlink("yt-dlp", "https://github.com/yt-dlp/yt-dlp")
        }
      }
    }

  private def status(ui: Ui, ok: Boolean, text: String): Unit =
    val st = ui.style
    ui.horizontal { h =>
      if toolsBusy then h.spinner(12)
      else h.icon(if ok then Icons.checkCircle else Icons.warning, 14, if ok then st.success else st.warning)
      h.caption(text)
    }

  private def programField(c: Ui, path: Var[String], found: Option[String]): Unit =
    c.horizontal { h =>
      h.textEdit(path, 380, hint = found.fold("not found")(p => s"automatic: ${shortPath(p)}"))
      if h.button("Choose…").clicked then chooseFile("Choose a program")(p => path.value = p)
      if path.value.nonEmpty && h.iconButton(Icons.close, "Find automatically", size = 22).clicked then path.value = ""
    }
