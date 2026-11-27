# Fig. 1 participant flow (line art, 1000 dpi), Fig. 2 observed and standardized mortality,
# Fig. 3 adjusted odds ratios across analyses.

fig_font <- "Arial"
col_db <- c("MIMIC-IV" = "#0072B2", "eICU-CRD" = "#D55E00")
shape_db <- c("MIMIC-IV" = 16, "eICU-CRD" = 17)

theme_paper <- function(base = 8) {
  ggplot2::theme_classic(base_size = base, base_family = fig_font) +
    ggplot2::theme(axis.text = ggplot2::element_text(colour = "black"),
                   axis.line = ggplot2::element_line(linewidth = 0.35),
                   axis.ticks = ggplot2::element_line(linewidth = 0.35),
                   legend.title = ggplot2::element_blank(),
                   legend.background = ggplot2::element_blank(),
                   legend.key.height = grid::unit(3, "mm"),
                   plot.tag = ggplot2::element_text(face = "bold", size = base + 2))
}

save_fig <- function(file_stem, width_mm, height_mm, draw, res = 600) {
  ragg::agg_tiff(paste0(file_stem, ".tif"), width = width_mm, height = height_mm, units = "mm",
                 res = res, compression = "lzw", background = "white")
  draw(); grDevices::dev.off()
  ragg::agg_png(paste0(file_stem, ".png"), width = width_mm, height = height_mm, units = "mm",
                res = 300, background = "white")
  draw(); grDevices::dev.off()
  grDevices::cairo_pdf(paste0(file_stem, ".pdf"), width = width_mm / 25.4, height = height_mm / 25.4,
                       family = fig_font)
  draw(); grDevices::dev.off()
  invisible(file_stem)
}

# Flow chart drawn with grid. Every arrow head stops 1.2 mm short of the box it points to.
flow_column <- function(f, title, entry) {
  gp_txt <- grid::gpar(fontfamily = fig_font, fontsize = 7, lineheight = 1.15)
  gp_box <- grid::gpar(col = "black", fill = "white", lwd = 0.8)
  gap <- grid::unit(1.2, "mm")
  arr <- grid::arrow(length = grid::unit(1.6, "mm"), type = "closed", angle = 22)
  gp_arr <- grid::gpar(col = "black", fill = "black", lwd = 0.8)
  n <- function(x) format(x, big.mark = ",", trim = TRUE)
  box <- function(x, y, w, h, label, left = FALSE) {
    grid::grid.rect(x, y, w, h, default.units = "npc", gp = gp_box)
    if (left) grid::grid.text(label, x - w / 2 + 0.02, y, just = c("left", "centre"), default.units = "npc", gp = gp_txt)
    else grid::grid.text(label, x, y, default.units = "npc", gp = gp_txt)
  }
  down <- function(x, y_from, y_to) grid::grid.segments(grid::unit(x, "npc"), grid::unit(y_from, "npc"),
    grid::unit(x, "npc"), grid::unit(y_to, "npc") + gap, arrow = arr, gp = gp_arr)
  right <- function(x_from, x_to, y) grid::grid.segments(grid::unit(x_from, "npc"), grid::unit(y, "npc"),
    grid::unit(x_to, "npc") - gap, grid::unit(y, "npc"), arrow = arr, gp = gp_arr)
  xm <- 0.285; w <- 0.53; xe <- 0.795; we <- 0.39
  grid::grid.text(title, 0.5, 0.975, default.units = "npc",
                  gp = grid::gpar(fontfamily = fig_font, fontsize = 8.5, fontface = "bold"))
  y0 <- 0.895; h0 <- 0.07
  box(xm, y0, w, h0, paste0("ICU stays in the database\nn = ", n(f$icu_stays)))
  y1 <- 0.735; h1 <- 0.145
  box(xm, y1, w, h1, paste0(entry, "\nn = ", n(f$index)))
  down(xm, y0 - h0 / 2, y1 + h1 / 2)
  y2 <- 0.43; h2 <- 0.10
  y_ex <- 0.585; h_ex <- 0.20
  box(xe, y_ex, we, h_ex, left = TRUE, paste0(
    "Excluded, n = ", n(f$index - f$analysed), "\n",
    "\u2022 Died or left ICU or hospital\n   by hour 12: ", n(f$not_at12), "\n   (died: ", n(f$died_by12), ")\n",
    "\u2022 <4 h with SpO\u2082 \u226594%\n   and recorded RR: ", n(f$few_hours)))
  box(xm, y2, w, h2, paste0("Analyzed at the 12-hour landmark\nn = ", n(f$analysed),
                            if (f$sites > 1) paste0(" (", f$sites, " hospitals)") else ""))
  down(xm, y1 - h1 / 2, y2 + h2 / 2)
  right(xm, xe - we / 2, y_ex)
  y4 <- 0.115; h4 <- 0.14; wb <- 0.29
  xs <- c(0.17, 0.5, 0.83)
  ymid <- (y2 - h2 / 2 + y4 + h4 / 2) / 2
  grid::grid.segments(grid::unit(xm, "npc"), grid::unit(y2 - h2 / 2, "npc"), grid::unit(xm, "npc"), grid::unit(ymid, "npc"), gp = gp_arr)
  grid::grid.segments(grid::unit(xs[1], "npc"), grid::unit(ymid, "npc"), grid::unit(xs[3], "npc"), grid::unit(ymid, "npc"), gp = gp_arr)
  labs <- c("RR \u226522/min in\n0% of hours", "RR \u226522/min in\n>0\u201325% of hours", "RR \u226522/min in\n>25% of hours")
  ns <- unlist(f$groups[c("0%", ">0-25%", ">25%")])
  for (k in 1:3) {
    down(xs[k], ymid, y4 + h4 / 2)
    box(xs[k], y4, wb, h4, paste0(labs[k], "\nn = ", n(ns[k])))
  }
}

draw_flow <- function(flows) {
  entries <- c(mimic = "Adults with a principal diagnosis\nof acute ischemic stroke;\nfirst ICU stay, one per patient",
               eicu = "Adults admitted for stroke, ischemic\nstroke coded by hour 24, no ICH/SAH;\nfirst unit stay, one per patient")
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(col = NA, fill = "white"))
  for (k in 1:2) {
    s <- c("mimic", "eicu")[k]
    grid::pushViewport(grid::viewport(x = (k - 0.5) / 2, width = 0.485, height = 0.98))
    flow_column(flows[[s]], c("MIMIC-IV v3.1 (one center)", "eICU-CRD v2.0 (multicenter)")[k], entries[[s]])
    grid::popViewport()
  }
  grid::grid.segments(grid::unit(0.5, "npc"), grid::unit(0.03, "npc"), grid::unit(0.5, "npc"), grid::unit(0.95, "npc"),
                      gp = grid::gpar(col = "grey70", lty = 2, lwd = 0.6))
}

fig_mortality <- function(res) {
  lab <- c(mimic = "MIMIC-IV", eicu = "eICU-CRD")
  g <- do.call(rbind, lapply(names(lab), function(s) {
    x <- res$describe[[s]]$groups; x$cohort <- lab[[s]]; x }))
  g$risk <- 100 * g$deaths / g$n
  g$lo <- 100 * mapply(function(k, n) stats::binom.test(k, n)$conf.int[1], g$deaths, g$n)
  g$hi <- 100 * mapply(function(k, n) stats::binom.test(k, n)$conf.int[2], g$deaths, g$n)
  g$group <- factor(g$group, levels = c("0%", ">0-25%", ">25%"), labels = c("0%", ">0\u201325%", ">25%"))
  g$cohort <- factor(g$cohort, levels = lab)
  g$label <- sprintf("%.1f", g$risk)
  pd <- ggplot2::position_dodge(0.75)
  pa <- ggplot2::ggplot(g, ggplot2::aes(group, risk, fill = cohort)) +
    ggplot2::geom_col(position = pd, width = 0.7, colour = "black", linewidth = 0.25) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), position = pd, width = 0.18, linewidth = 0.3) +
    ggplot2::geom_text(ggplot2::aes(y = hi, label = label), position = pd, vjust = -0.6, size = 2.4, family = fig_font) +
    ggplot2::scale_fill_manual(values = col_db) +
    ggplot2::scale_y_continuous(limits = c(0, 30), breaks = seq(0, 30, 5), expand = c(0, 0)) +
    ggplot2::labs(x = "Share of preserved-saturation hours with RR \u226522/min",
                  y = "Observed in-hospital mortality, %", tag = "A") +
    theme_paper() + ggplot2::theme(legend.position = "inside", legend.position.inside = c(0.22, 0.9))
  cur <- do.call(rbind, lapply(names(lab), function(s) {
    x <- res$describe[[s]]$curve; x$cohort <- lab[[s]]; x }))
  cur$cohort <- factor(cur$cohort, levels = lab)
  pb <- ggplot2::ggplot(cur, ggplot2::aes(25 * x, 100 * risk, colour = cohort, fill = cohort)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = 100 * lo, ymax = 100 * hi), alpha = 0.15, colour = NA) +
    ggplot2::geom_line(ggplot2::aes(linetype = cohort), linewidth = 0.6) +
    ggplot2::scale_colour_manual(values = col_db) + ggplot2::scale_fill_manual(values = col_db) +
    ggplot2::scale_linetype_manual(values = c("solid", "22")) +
    ggplot2::scale_x_continuous(breaks = seq(0, 100, 25), expand = c(0.01, 0)) +
    ggplot2::scale_y_continuous(breaks = seq(0, 50, 10), expand = c(0, 0)) +
    ggplot2::coord_cartesian(ylim = c(0, 50)) +
    ggplot2::labs(x = "Share of preserved-saturation hours with RR \u226522/min, %",
                  y = "Standardized in-hospital mortality, %", tag = "B") +
    theme_paper() + ggplot2::theme(legend.position = "inside", legend.position.inside = c(0.22, 0.9))
  patchwork::wrap_plots(pa, pb, ncol = 2, widths = c(1, 1))
}

forest_spec <- list(
  list("Primary analysis", list(c("primary", "death", "In-hospital death"))),
  list("Secondary outcomes", list(c("secondary", "unitdeath", "Death in the index ICU stay"),
                                  c("secondary", "death7", "In-hospital death within 7 days"))),
  list("Confounding control", list(c("crude", "death", "Unadjusted"), c("age_sex", "death", "Age and sex"),
                                   c("HR_SBP", "death", "+ heart rate and SBP, 0\u20132 h"),
                                   c("HR_SBP_history", "death", "+ chronic conditions"),
                                   c("site_intercepts", "death", "Hospital fixed intercepts"),
                                   c("apache_adjusted", "death", "+ APACHE IV score"))),
  list("Sensitivity analyses", list(c("complete_motor", "death", "Recorded motor GCS only"),
                                    c("eight_hours", "death", "\u22658 qualifying hours"),
                                    c("all_paired_hours_preserved", "death", "SpO\u2082 \u226594% in every paired hour"),
                                    c("RR24", "death", "Threshold RR \u226524/min"),
                                    c("observation_density_oxygen", "death", "+ hour counts and mean SpO\u2082"),
                                    c("motor_imputed", "death", "Motor GCS multiply imputed"),
                                    c("room_air_or_nasal_cannula", "death", "Room air or nasal cannula only"),
                                    c("no_care_limitation", "death", "No DNR, DNI or comfort measures"),
                                    c("dx_by_12h", "death", "Stroke documented by hour 12"),
                                    c("expanded_airway", "death", "Broad airway definition"))),
  list("Invasive airway, 0\u201312 h (broad definition)", list(c("strata1", "death", "No documented airway"),
                                            c("strata2", "death", "Documented airway"))))

fig_forest <- function(res) {
  est <- res$estimates
  pick <- function(s, an, ep) {
    if (an %in% c("strata1", "strata2")) {
      x <- res$describe[[s]]$strata_broad[if (an == "strata1") 1 else 2, ]
      return(c(x$effect, x$low, x$high))
    }
    r <- est[est$source == s & est$analysis == an & est$endpoint == ep, ]
    if (nrow(r) == 0) return(c(NA, NA, NA))
    c(r$effect, r$low, r$high)
  }
  rows <- list(); heads <- list(); y <- 0
  for (blk in rev(forest_spec)) {
    for (it in rev(blk[[2]])) {
      y <- y + 1
      for (s in c("mimic", "eicu")) {
        v <- pick(s, it[1], it[2])
        rows[[length(rows) + 1]] <- data.frame(y = y, label = it[3], cohort = if (s == "mimic") "MIMIC-IV" else "eICU-CRD",
          est = v[1], lo = v[2], hi = v[3],
          txt = if (is.na(v[1])) "Not applicable" else sprintf("%.2f (%.2f\u2013%.2f)", v[1], v[2], v[3]))
      }
    }
    y <- y + 1
    heads[[length(heads) + 1]] <- data.frame(y = y, label = blk[[1]])
    y <- y + 0.4
  }
  d <- do.call(rbind, rows); h <- do.call(rbind, heads)
  d$cohort <- factor(d$cohort, levels = names(col_db))
  d$yy <- d$y + ifelse(d$cohort == "MIMIC-IV", 0.18, -0.18)
  ylim <- c(0.4, max(h$y) + 0.6)
  ul <- unique(d[, c("y", "label")])
  labs_df <- rbind(data.frame(y = ul$y, label = ul$label, face = "plain", x = 0.05),
                   data.frame(y = h$y, label = h$label, face = "bold", x = 0))
  pl <- ggplot2::ggplot(labs_df, ggplot2::aes(x, y, label = label, fontface = face)) +
    ggplot2::geom_text(hjust = 0, size = 2.5, family = fig_font) +
    ggplot2::scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) + ggplot2::theme_void()
  dm <- d[!is.na(d$est), ]
  pm <- ggplot2::ggplot(dm, ggplot2::aes(est, yy, colour = cohort, shape = cohort)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed", colour = "grey55", linewidth = 0.35) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi), width = 0, linewidth = 0.45, orientation = "y") +
    ggplot2::geom_point(size = 1.5) +
    ggplot2::scale_colour_manual(values = col_db) + ggplot2::scale_shape_manual(values = shape_db) +
    ggplot2::scale_x_log10(breaks = c(0.8, 1, 1.25, 1.5, 2), limits = c(0.75, 2.2)) +
    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) +
    ggplot2::labs(x = "Odds ratio per 25 percentage points (log scale)", y = NULL) +
    theme_paper() + ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(),
                                   axis.line.y = ggplot2::element_blank(), legend.position = "top",
                                   legend.margin = ggplot2::margin(0, 0, 0, 0))
  tx <- d; tx$x <- ifelse(tx$cohort == "MIMIC-IV", 0, 1)
  hdr <- data.frame(x = c(0, 1), y = max(h$y), label = c("MIMIC-IV", "eICU-CRD"))
  pt <- ggplot2::ggplot(tx, ggplot2::aes(x, y, label = txt)) +
    ggplot2::geom_text(size = 2.3, family = fig_font, hjust = 0.5) +
    ggplot2::geom_text(data = hdr, ggplot2::aes(x, y, label = label), fontface = "bold", size = 2.4, family = fig_font) +
    ggplot2::scale_x_continuous(limits = c(-0.55, 1.55), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) + ggplot2::theme_void()
  patchwork::wrap_plots(pl, pm, pt, nrow = 1, widths = c(1.0, 1.15, 1.05))
}

make_figures <- function(res, out_dir) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  save_fig(file.path(out_dir, "Figure_1"), 174, 120, function() draw_flow(res$flows), res = 1000)
  p2 <- fig_mortality(res)
  save_fig(file.path(out_dir, "Figure_2"), 174, 80, function() print(p2))
  p3 <- fig_forest(res)
  save_fig(file.path(out_dir, "Figure_3"), 174, 150, function() print(p3))
  invisible(out_dir)
}
