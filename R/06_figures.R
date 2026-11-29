# Figures: grayscale, Arial, white background; TIFF (LZW) for submission and PNG previews.

FONT_FIG <- "Arial"
nfmt <- function(x) format(x, big.mark = ",", trim = TRUE)

save_fig <- function(p, dir, name, width_mm, height_mm, dpi = 600) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  ragg::agg_tiff(file.path(dir, paste0(name, ".tif")), width = width_mm, height = height_mm, units = "mm",
                 res = dpi, compression = "lzw", background = "white")
  if (inherits(p, "function")) p() else print(p)
  grDevices::dev.off()
  ragg::agg_png(file.path(dir, paste0(name, ".png")), width = width_mm, height = height_mm, units = "mm",
                res = 300, background = "white")
  if (inherits(p, "function")) p() else print(p)
  grDevices::dev.off()
}

# Figure 1: cohort flowchart, one column per database. Arrowheads stop short of every box.
flow_panel <- function(fl, title, n1, n0, e1, e0, x0) {
  gap <- grid::unit(1.2, "mm")
  box <- function(x, y, w, h, lab, cex = 1, bold = FALSE, just = "centre") {
    grid::grid.rect(x, y, w, h, gp = grid::gpar(col = "black", fill = "white", lwd = 0.8))
    tx <- if (just == "left") x - w / 2 + grid::unit(1.6, "mm") else x
    grid::grid.text(lab, tx, y, just = just,
                    gp = grid::gpar(fontfamily = FONT_FIG, fontsize = 6.6 * cex, fontface = if (bold) "bold" else "plain", lineheight = 1.05))
  }
  arrow_v <- function(x, y_from, y_to) {
    grid::grid.segments(x, y_from, x, y_to + gap, arrow = grid::arrow(length = grid::unit(1.5, "mm"), type = "closed"),
                        gp = grid::gpar(col = "black", fill = "black", lwd = 0.8))
  }
  arrow_h <- function(x_from, x_to, y) {
    grid::grid.segments(x_from, y, x_to - gap, y, arrow = grid::arrow(length = grid::unit(1.5, "mm"), type = "closed"),
                        gp = grid::gpar(col = "black", fill = "black", lwd = 0.8))
  }
  u <- function(v) grid::unit(v, "mm")
  cx <- x0 + 24; bw <- 42; ex <- x0 + 66; ew <- 37
  grid::grid.text(title, u(x0 + 43), u(166), gp = grid::gpar(fontfamily = FONT_FIG, fontsize = 8, fontface = "bold"))
  ys <- c(152, 124, 96, 68, 40)
  hs <- c(13, 11, 13, 11, 11)
  labs <- c(sprintf("Adults with acute stroke at\nfirst ICU admission\nn = %s", nfmt(fl$stroke)),
            sprintf("Alive and in the ICU at 6 h\nn = %s", nfmt(fl$landmark)),
            sprintf("Sodium measured before 6 h,\nall values 135\u2013145 mmol/L\nn = %s", nfmt(fl$baseline_normal)),
            sprintf("\u2265 1 sodium after 6 h\nthrough 48 h in the ICU\nn = %s", nfmt(fl$repeat_n)),
            sprintf("Analyzed\nn = %s%s", nfmt(n1 + n0), if (!is.null(fl$sites_label)) paste0("\n", fl$sites_label) else ""))
  for (i in seq_along(ys)) box(u(cx), u(ys[i]), u(bw), u(hs[i]), labs[i])
  for (i in 1:4) arrow_v(u(cx), u(ys[i] - hs[i] / 2), u(ys[i + 1] + hs[i + 1] / 2))
  exc <- list(c(138, 8, sprintf("Died or left the ICU by 6 h\n(n = %s)", nfmt(fl$early_exit))),
              c(110, 12, sprintf("No sodium before 6 h (n = %s)\nAny value < 135 or > 145\nmmol/L by 6 h (n = %s)", nfmt(fl$no_na0), nfmt(fl$abnormal_na0))),
              c(82, 8, sprintf("No sodium after 6 h\n(n = %s)", nfmt(fl$no_repeat))),
              if (fl$separated > 0) c(54, 11, sprintf("No vital signs or motor\nscore charted by 6 h\n(n = %s)", nfmt(fl$separated))))
  exc <- Filter(Negate(is.null), exc)
  for (e in exc) {
    y <- as.numeric(e[1]); h <- as.numeric(e[2])
    grid::grid.segments(u(cx), u(y), u(ex - ew / 2) - gap, u(y), arrow = grid::arrow(length = grid::unit(1.5, "mm"), type = "closed"),
                        gp = grid::gpar(col = "black", fill = "black", lwd = 0.8))
    box(u(ex), u(y), u(ew), u(h), e[3], cex = 0.95)
  }
  # final split
  yb <- 14; hb <- 13
  xl <- x0 + 19; xr <- x0 + 57; wb <- 33
  grid::grid.segments(u(cx), u(ys[5] - hs[5] / 2), u(cx), u(26), gp = grid::gpar(lwd = 0.8))
  grid::grid.segments(u(xl), u(26), u(xr), u(26), gp = grid::gpar(lwd = 0.8))
  arrow_v(u(xl), u(26), u(yb + hb / 2)); arrow_v(u(xr), u(26), u(yb + hb / 2))
  box(u(xl), u(yb), u(wb), u(hb), sprintf("Early invasive airway\nn = %s\nNa > 145: %s (%.1f%%)", nfmt(n1), nfmt(e1), 100 * e1 / n1), cex = 0.95)
  box(u(xr), u(yb), u(wb), u(hb), sprintf("No documented airway\nn = %s\nNa > 145: %s (%.1f%%)", nfmt(n0), nfmt(e0), 100 * e0 / n0), cex = 0.95)
}

figure1 <- function(res) {
  function() {
    grid::grid.newpage()
    for (s in c("mimic", "eicu")) {
      fl <- res$flows[[s]]; fl$separated <- res$describe[[s]]$separated
      fl$sites_label <- if (s == "eicu") sprintf("(%d hospitals)", res$describe[[s]]$sites) else NULL
      pr <- res$estimates[res$estimates$source == s & res$estimates$key == "primary", ]
      flow_panel(fl, if (s == "mimic") "A  MIMIC-IV 3.1" else "B  eICU-CRD 2.0",
                 pr$n_x1, pr$n_x0, pr$events_x1, pr$events_x0, if (s == "mimic") 1 else 88)
    }
  }
}

theme_pub <- function(base = 8) {
  theme_classic(base_size = base, base_family = FONT_FIG) +
    theme(axis.text = element_text(color = "black"), axis.line = element_line(linewidth = 0.4),
          axis.ticks = element_line(linewidth = 0.4), legend.position = "top",
          legend.title = element_blank(), strip.background = element_blank(),
          strip.text = element_text(face = "bold"), plot.tag = element_text(face = "bold"))
}

figure2 <- function(res) {
  obs <- do.call(rbind, lapply(c("mimic", "eicu"), function(s) {
    o <- res$describe[[s]]$outcomes
    do.call(rbind, lapply(c(1, 0), function(a) {
      r <- o[o$x == a, ]
      do.call(rbind, lapply(c("y", "y150"), function(k) {
        bt <- stats::binom.test(r[[k]], r$n)
        data.frame(db = s, x = a, outcome = k, p = r[[k]] / r$n, lo = bt$conf.int[1], hi = bt$conf.int[2], k = r[[k]], n = r$n)
      }))
    }))
  }))
  lab_db <- c(mimic = "MIMIC-IV", eicu = "eICU-CRD")
  obs$db <- factor(lab_db[obs$db], levels = lab_db)
  obs$grp <- factor(ifelse(obs$x == 1, "Early invasive airway", "No documented airway"),
                    levels = c("No documented airway", "Early invasive airway"))
  obs$outcome <- factor(ifelse(obs$outcome == "y", "Sodium > 145 mmol/L", "Sodium > 150 mmol/L"),
                        levels = c("Sodium > 145 mmol/L", "Sodium > 150 mmol/L"))
  pd <- position_dodge(width = 0.75)
  pa <- ggplot(obs, aes(outcome, 100 * p, fill = grp)) +
    geom_col(position = pd, width = 0.7, color = "black", linewidth = 0.3) +
    geom_errorbar(aes(ymin = 100 * lo, ymax = 100 * hi), position = pd, width = 0.18, linewidth = 0.35) +
    geom_text(aes(y = 100 * hi + 1.5, label = sprintf("%d/%d", k, n)), position = pd, size = 2.1, family = FONT_FIG, vjust = 0) +
    facet_wrap(~db) + scale_fill_manual(values = c("grey85", "grey35")) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08)), limits = c(0, 45)) +
    labs(x = NULL, y = "Patients with the outcome (%)", tag = "A") + theme_pub()

  std <- do.call(rbind, lapply(c("mimic", "eicu"), function(s) {
    a <- res$describe[[s]]$arms
    rd <- res$estimates[res$estimates$source == s & res$estimates$key == "standardized_rd", ]
    data.frame(db = lab_db[[s]], grp = c("Early invasive airway", "No documented airway"),
               risk = a[, "risk"], lo = a[, "low"], hi = a[, "high"],
               rd = sprintf("Difference %.1f percentage points\n(95%% CI %.1f\u2013%.1f)", rd$effect, rd$low, rd$high))
  }))
  std$db <- factor(std$db, levels = lab_db)
  std$grp <- factor(std$grp, levels = c("No documented airway", "Early invasive airway"))
  lab <- unique(std[, c("db", "rd")])
  pb <- ggplot(std, aes(grp, 100 * risk, shape = grp)) +
    geom_errorbar(aes(ymin = 100 * lo, ymax = 100 * hi), width = 0.15, linewidth = 0.4) +
    geom_point(size = 2.2, fill = "white") +
    geom_text(data = lab, aes(x = 1.5, y = 40, label = rd), inherit.aes = FALSE, size = 2.3, family = FONT_FIG) +
    facet_wrap(~db) + scale_shape_manual(values = c(21, 16)) +
    scale_y_continuous(limits = c(0, 45), expand = expansion(mult = c(0, 0.02))) +
    labs(x = NULL, y = "Standardized risk of sodium > 145 mmol/L (%)", tag = "B") +
    theme_pub() + theme(legend.position = "none", axis.text.x = element_text(size = 6.5))
  pa / pb + plot_layout(heights = c(1, 1))
}

FOREST_ROWS <- list(
  "Primary outcome" = c("primary"),
  "Confounding control and functional form" = c("model1", "model2", "motor_linear", "motor_worst", "flexible", "osmo6_adjusted"),
  "Missing data" = c("complete_case", "multiple_imputation"),
  "Detection and selection" = c("first_repeat", "test_count", "ipw_retest", "untested_as_normal"),
  "Follow-up and competing exits" = c("icu48", "fu_adjusted"),
  "Osmotic therapy" = c("no_osmo48"),
  "Exposure and cohort definition" = c("ett_only", "pre_icu_baseline", "high_capture", "dx_by_6h"),
  "Secondary outcome" = c("above150"))

forest_data <- function(res) {
  est <- res$estimates; rows <- list(); y <- 0
  for (sec in names(FOREST_ROWS)) {
    y <- y + 1; rows[[length(rows) + 1]] <- data.frame(y = y, label = sec, header = TRUE, db = NA, effect = NA, low = NA, high = NA, txt = "")
    for (k in FOREST_ROWS[[sec]]) {
      y <- y + 1
      lab <- est$label[est$key == k][1]
      for (s in c("mimic", "eicu")) {
        r <- est[est$source == s & est$key == k, ]
        rows[[length(rows) + 1]] <- if (nrow(r)) data.frame(y = y, label = lab, header = FALSE, db = s, effect = r$effect,
                                                           low = r$low, high = r$high, txt = ci_txt(r$effect, r$low, r$high))
                                    else data.frame(y = y, label = lab, header = FALSE, db = s, effect = NA, low = NA, high = NA,
                                                    txt = if (k == "ett_only") "No record" else "Not applicable")
      }
    }
  }
  do.call(rbind, rows)
}

figure3 <- function(res) {
  fd <- forest_data(res)
  ymax <- max(fd$y)
  fd$yy <- ymax - fd$y + 1
  fd$off <- ifelse(is.na(fd$db), 0, ifelse(fd$db == "mimic", 0.17, -0.17))
  lab_db <- c(mimic = "MIMIC-IV", eicu = "eICU-CRD")
  pts <- fd[!fd$header & !is.na(fd$effect), ]
  pts$dbl <- factor(lab_db[pts$db], levels = lab_db)
  lim <- c(min(0.4, min(pts$low) * 0.9), max(12, max(pts$high) * 1.1))
  labs_df <- unique(fd[, c("yy", "label", "header")])
  txt <- fd[!fd$header, ]
  p_lab <- ggplot(labs_df) +
    geom_text(aes(x = 0, y = yy, label = ifelse(header, label, paste0("   ", label)), fontface = ifelse(header, "bold", "plain")),
              hjust = 0, size = 2.35, family = FONT_FIG) +
    scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + scale_y_continuous(limits = c(0.4, ymax + 1.2), expand = c(0, 0)) +
    theme_void()
  p_txt <- function(s, title) {
    ggplot(txt[txt$db == s, ]) + geom_text(aes(x = 0.5, y = yy, label = txt), size = 2.3, family = FONT_FIG) +
      annotate("text", x = 0.5, y = ymax + 0.8, label = title, size = 2.4, fontface = "bold", family = FONT_FIG) +
      scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + scale_y_continuous(limits = c(0.4, ymax + 1.2), expand = c(0, 0)) + theme_void()
  }
  p_plot <- ggplot(pts, aes(effect, yy + off, shape = dbl)) +
    geom_vline(xintercept = 1, linetype = "dashed", linewidth = 0.35) +
    geom_errorbar(aes(xmin = low, xmax = high), width = 0, linewidth = 0.4, orientation = "y") +
    geom_point(size = 1.8, fill = "white") +
    scale_shape_manual(values = c(16, 24)) +
    scale_x_log10(limits = lim, breaks = c(0.5, 1, 2, 4, 8)) +
    scale_y_continuous(limits = c(0.4, ymax + 1.2), expand = c(0, 0)) +
    labs(x = "Odds ratio (log scale)", y = NULL) +
    theme_pub(7.5) + theme(axis.line.y = element_blank(), axis.text.y = element_blank(), axis.ticks.y = element_blank(),
                           legend.position = c(0.82, 0.97), legend.background = element_blank(), legend.key.height = grid::unit(3, "mm"))
  p_lab + p_txt("mimic", "MIMIC-IV, OR (95% CI)") + p_txt("eicu", "eICU-CRD, OR (95% CI)") + p_plot +
    plot_layout(widths = c(2.25, 1.15, 1.15, 1.9))
}

figureA1 <- function(res) {
  sg <- do.call(rbind, lapply(c("mimic", "eicu"), function(s) { t <- res$describe[[s]]$subgroups; t$db <- s; t }))
  sg$mod <- c(stroke = "Stroke type", motor_grp = "First motor GCS", motorw_grp = "Lowest motor GCS", age_grp = "Age", sex_grp = "Sex")[sg$modifier]
  rows <- list(); y <- 0
  for (m in unique(sg$mod)) {
    y <- y + 1; rows[[length(rows) + 1]] <- data.frame(y = y, label = m, header = TRUE, db = NA, effect = NA, low = NA, high = NA, txt = "")
    for (lv in unique(sg$level[sg$mod == m])) {
      y <- y + 1
      for (s in c("mimic", "eicu")) {
        r <- sg[sg$mod == m & sg$level == lv & sg$db == s, ]
        rows[[length(rows) + 1]] <- data.frame(y = y, label = lv, header = FALSE, db = s, effect = r$effect, low = r$low, high = r$high,
                                               txt = sprintf("%s  %s", ci_txt(r$effect, r$low, r$high), if (lv == sg$level[sg$mod == m][1]) ifelse(r$p_int < 0.001, "P < 0.001", paste0("P = ", p_txt(r$p_int))) else ""))
      }
    }
  }
  fd <- do.call(rbind, rows)
  res2 <- res; fd$yy <- max(fd$y) - fd$y + 1
  fd$off <- ifelse(is.na(fd$db), 0, ifelse(fd$db == "mimic", 0.17, -0.17))
  ymax <- max(fd$y)
  lab_db <- c(mimic = "MIMIC-IV", eicu = "eICU-CRD")
  pts <- fd[!fd$header, ]; pts$dbl <- factor(lab_db[pts$db], levels = lab_db)
  lim <- c(min(0.3, min(pts$low) * 0.9), max(20, max(pts$high) * 1.1))
  labs_df <- unique(fd[, c("yy", "label", "header")])
  p_lab <- ggplot(labs_df) + geom_text(aes(x = 0, y = yy, label = ifelse(header, label, paste0("   ", label)), fontface = ifelse(header, "bold", "plain")),
                                       hjust = 0, size = 2.35, family = FONT_FIG) +
    scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + scale_y_continuous(limits = c(0.4, ymax + 1.2), expand = c(0, 0)) + theme_void()
  p_txt <- function(s, title) ggplot(pts[pts$db == s, ]) + geom_text(aes(x = 0.5, y = yy, label = txt), size = 2.2, family = FONT_FIG) +
    annotate("text", x = 0.5, y = ymax + 0.8, label = title, size = 2.4, fontface = "bold", family = FONT_FIG) +
    scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + scale_y_continuous(limits = c(0.4, ymax + 1.2), expand = c(0, 0)) + theme_void()
  p_plot <- ggplot(pts, aes(effect, yy + off, shape = dbl)) + geom_vline(xintercept = 1, linetype = "dashed", linewidth = 0.35) +
    geom_errorbar(aes(xmin = low, xmax = high), width = 0, linewidth = 0.4, orientation = "y") + geom_point(size = 1.8, fill = "white") +
    scale_shape_manual(values = c(16, 24)) + scale_x_log10(limits = lim, breaks = c(0.5, 1, 2, 4, 8, 16)) +
    scale_y_continuous(limits = c(0.4, ymax + 1.2), expand = c(0, 0)) + labs(x = "Odds ratio (log scale)", y = NULL) +
    theme_pub(7.5) + theme(axis.line.y = element_blank(), axis.text.y = element_blank(), axis.ticks.y = element_blank(),
                           legend.position = c(0.82, 0.97), legend.background = element_blank(), legend.key.height = grid::unit(3, "mm"))
  p_lab + p_txt("mimic", "MIMIC-IV, OR (95% CI), P int.") + p_txt("eicu", "eICU-CRD, OR (95% CI), P int.") + p_plot +
    plot_layout(widths = c(1.6, 1.5, 1.5, 1.8))
}

make_figures <- function(res, dir) {
  save_fig(figure1(res), dir, "Figure_1", 174, 172, dpi = 1000)
  save_fig(figure2(res), dir, "Figure_2", 174, 150)
  save_fig(figure3(res), dir, "Figure_3", 174, 140)
  save_fig(figureA1(res), dir, "Figure_S1", 174, 100)
}
