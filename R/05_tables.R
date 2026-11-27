# Tables built with flextable from aggregate results.

fmt_ci <- function(e, lo, hi, d = 2) sprintf(paste0("%.", d, "f (%.", d, "f\u2013%.", d, "f)"), e, lo, hi)
fmt_p <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)
fmt_ev <- function(k, n) sprintf("%s/%s (%.1f)", fmt_n(k), fmt_n(n), 100 * k / n)
src_lab <- c(mimic = "MIMIC-IV", eicu = "eICU-CRD")

style_table <- function(ft, font = "Times New Roman", size = 8, widths = NULL) {
  ft <- flextable::font(ft, fontname = font, part = "all")
  ft <- flextable::fontsize(ft, size = size, part = "all")
  ft <- flextable::border_remove(ft)
  b <- officer::fp_border(width = 0.75)
  ft <- flextable::hline_top(ft, border = b, part = "header")
  ft <- flextable::hline_bottom(ft, border = b, part = "header")
  ft <- flextable::hline_bottom(ft, border = b, part = "body")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  ft <- flextable::align(ft, j = -1, align = "center", part = "all")
  ft <- flextable::valign(ft, valign = "center", part = "all")
  ft <- flextable::padding(ft, padding.top = 1, padding.bottom = 1, padding.left = 2, padding.right = 2, part = "all")
  ft <- flextable::line_spacing(ft, space = 1, part = "all")
  if (!is.null(widths)) {
    ft <- flextable::width(ft, j = seq_along(widths), width = widths)
    ft <- flextable::set_table_properties(ft, layout = "fixed")
  } else ft <- flextable::set_table_properties(ft, layout = "autofit", width = 1)
  ft
}

get_est <- function(est, source, analysis, endpoint = "death") {
  r <- est[est$source == source & est$analysis == analysis & est$endpoint == endpoint, ]
  if (nrow(r) != 1) stop(paste("missing estimate", source, analysis, endpoint))
  r
}

table_baseline <- function(res) {
  parts <- lapply(c("mimic", "eicu"), function(s) {
    b <- res$baseline[[s]]
    tb <- b$table
    tb$p <- fmt_p(tb$p)
    head <- data.frame(variable = src_lab[[s]], Overall = "", `0%` = "", `>0-25%` = "", `>25%` = "", p = "", check.names = FALSE)
    nrow_ <- data.frame(variable = "Patients, n", Overall = fmt_n(b$n[["Overall"]]), `0%` = fmt_n(b$n[["0%"]]),
                        `>0-25%` = fmt_n(b$n[[">0-25%"]]), `>25%` = fmt_n(b$n[[">25%"]]), p = "", check.names = FALSE)
    rbind(head, nrow_, tb)
  })
  d <- do.call(rbind, parts)
  ft <- flextable::flextable(d)
  ft <- flextable::set_header_labels(ft, variable = "Characteristic", Overall = "Overall",
    `0%` = "0%", `>0-25%` = ">0\u201325%", `>25%` = ">25%", p = "P")
  ft <- flextable::add_header_row(ft, values = c("", "Share of preserved-saturation hours with respiratory rate \u226522/min", ""),
                                  colwidths = c(2, 3, 1))
  hrows <- which(d$Overall == "")
  ft <- flextable::bold(ft, i = hrows, part = "body")
  ft <- flextable::merge_h_range(ft, i = hrows, j1 = 1, j2 = 6)
  ft <- flextable::hline(ft, i = hrows[2] - 1, border = officer::fp_border(width = 0.5))
  style_table(ft, size = 7.5, widths = c(2.25, 0.85, 0.85, 0.85, 0.85, 0.5))
}

table_outcomes <- function(res) {
  est <- res$estimates
  cell <- function(s, an, ep = "death", d = 2) {
    r <- get_est(est, s, an, ep)
    p <- fmt_p(r$p)
    if (!is.na(r$p_holm)) p <- sprintf("%s (%s)", p, fmt_p(r$p_holm))
    c(fmt_ci(r$effect, r$low, r$high, d), p)
  }
  grp <- function(s, g) { x <- res$describe[[s]]$groups; x <- x[x$group == g, ]; fmt_ev(x$deaths, x$n) }
  tot <- function(s, k) { x <- res$describe[[s]]; fmt_ev(x[[k]], x$n) }
  row <- function(label, f) {
    a <- f("mimic"); b <- f("eicu")
    data.frame(label = label, m1 = a[1], m2 = a[2], m3 = a[3], e1 = b[1], e2 = b[2], e3 = b[3])
  }
  sec <- function(t) data.frame(label = t, m1 = "", m2 = "", m3 = "", e1 = "", e2 = "", e3 = "")
  d <- rbind(
    sec("Primary outcome: in-hospital death after hour 12"),
    row("Adjusted OR per 25 percentage points", function(s) c(tot(s, "events"), cell(s, "primary"))),
    row("Adjusted risk ratio per 25 percentage points", function(s) c("", cell(s, "risk_ratio"))),
    row("E-value for the adjusted risk ratio (CI limit)", function(s) c("", sprintf("%.2f (%.2f)", res$describe[[s]]$evalue[["point"]], res$describe[[s]]$evalue[["lower"]]), "")),
    row("Standardized risk difference, 0% vs 25%, percentage points", function(s) c("", cell(s, "risk_difference"))),
    sec("Exposure groups (adjusted OR vs 0%)"),
    row("0%", function(s) c(grp(s, "0%"), "1 (reference)", "")),
    row(">0\u201325%", function(s) c(grp(s, ">0-25%"), cell(s, "middle_vs_zero"))),
    row(">25%", function(s) c(grp(s, ">25%"), cell(s, "upper_vs_zero"))),
    row("Change in slope above 25% (ratio of ORs)", function(s) c("", cell(s, "change_of_slope_at_25"))),
    sec("Secondary outcomes (adjusted OR per 25 percentage points)"),
    row("Death in the index ICU stay", function(s) c(tot(s, "unitdeaths"), cell(s, "secondary", "unitdeath"))),
    row("In-hospital death within 7 days of hour 12", function(s) c(tot(s, "deaths7"), cell(s, "secondary", "death7"))))
  ft <- flextable::flextable(d)
  ft <- flextable::set_header_labels(ft, label = "Outcome and measure", m1 = "Events/N (%)", m2 = "Estimate (95% CI)",
                                     m3 = "P", e1 = "Events/N (%)", e2 = "Estimate (95% CI)", e3 = "P")
  ft <- flextable::add_header_row(ft, values = c("", "MIMIC-IV", "eICU-CRD"), colwidths = c(1, 3, 3))
  hrows <- which(d$m1 == "" & d$m2 == "")
  ft <- flextable::bold(ft, i = hrows, part = "body")
  ft <- flextable::merge_h_range(ft, i = hrows, j1 = 1, j2 = 7)
  style_table(ft, size = 7.5, widths = c(1.6, 0.76, 0.92, 0.62, 0.76, 0.92, 0.62))
}

sens_labels <- c(
  primary = "Primary model", crude = "Unadjusted", age_sex = "Age and sex only",
  same_sample = "Primary model, sample with early HR and SBP",
  HR_SBP = "+ heart rate and SBP, 0\u20132 h", HR_SBP_history = "+ heart rate, SBP and chronic conditions",
  site_intercepts = "Hospital fixed intercepts",
  complete_motor = "Recorded motor GCS score only", eight_hours = "\u22658 qualifying hours",
  all_paired_hours_preserved = "SpO\u2082 \u226594% in every paired hour", RR24 = "Tachypnea threshold \u226524/min",
  no_documented_airway = "No documented invasive airway, 0\u201312 h",
  observation_density_oxygen = "+ hour counts and mean SpO\u2082",
  room_air_or_nasal_cannula = "Room air or nasal cannula only, 0\u201312 h",
  no_care_limitation = "No DNR, DNI or comfort measures by hour 12",
  motor_imputed = "Motor GCS score multiply imputed",
  apache_sample = "Primary model, sample with APACHE IV score",
  apache_adjusted = "+ APACHE IV score",
  dx_by_12h = "Stroke documented by hour 12", expanded_airway = "Broad airway definition as covariate",
  airway_interaction = "Exposure \u00d7 documented airway, primary definition (ratio of ORs)")

table_sensitivity <- function(res) {
  est <- res$estimates
  keys <- c("primary", "crude", "age_sex", "same_sample", "HR_SBP", "HR_SBP_history", "site_intercepts",
            "apache_sample", "apache_adjusted",
            "complete_motor", "motor_imputed", "eight_hours", "all_paired_hours_preserved", "RR24", "no_documented_airway",
            "observation_density_oxygen", "room_air_or_nasal_cannula", "no_care_limitation", "dx_by_12h", "expanded_airway",
            "airway_interaction")
  d <- do.call(rbind, lapply(keys, function(k) {
    v <- lapply(c("mimic", "eicu"), function(s) {
      r <- est[est$source == s & est$analysis == k & est$endpoint == "death", ]
      if (nrow(r) == 0) return(c("Not applicable", "", ""))
      c(fmt_ev(r$events, r$n), fmt_ci(r$effect, r$low, r$high), fmt_p(r$p))
    })
    data.frame(label = sens_labels[[k]], m1 = v[[1]][1], m2 = v[[1]][2], m3 = v[[1]][3],
               e1 = v[[2]][1], e2 = v[[2]][2], e3 = v[[2]][3])
  }))
  ft <- flextable::flextable(d)
  ft <- flextable::set_header_labels(ft, label = "Analysis", m1 = "Deaths/N (%)", m2 = "OR (95% CI)", m3 = "P",
                                     e1 = "Deaths/N (%)", e2 = "OR (95% CI)", e3 = "P")
  ft <- flextable::add_header_row(ft, values = c("", "MIMIC-IV", "eICU-CRD"), colwidths = c(1, 3, 3))
  style_table(ft, size = 7.5, widths = c(1.75, 0.8, 0.92, 0.5, 0.8, 0.92, 0.5))
}

table_strata <- function(res) {
  rows <- list()
  for (s in c("mimic", "eicu")) {
    ds <- res$describe[[s]]
    defs <- if (s == "mimic") list(list(ds$strata, ds$inter, "Primary (identical to broad)")) else
      list(list(ds$strata, ds$inter, "Primary"), list(ds$strata_broad, ds$inter_broad, "Broad"))
    for (df in defs) {
      x <- df[[1]]; it <- df[[2]]
      rows[[length(rows) + 1]] <- data.frame(cohort = src_lab[[s]], def = df[[3]], stratum = x$stratum,
        ev = fmt_ev(x$events, x$n), or = fmt_ci(x$effect, x$low, x$high), p = fmt_p(x$p),
        inter = c(sprintf("%s; P = %s", fmt_ci(it[["effect"]], it[["low"]], it[["high"]]), fmt_p(it[["p"]])), ""))
    }
  }
  d <- do.call(rbind, rows)
  ft <- flextable::flextable(d)
  ft <- flextable::set_header_labels(ft, cohort = "Cohort", def = "Airway definition", stratum = "Stratum",
                                     ev = "Deaths/N (%)", or = "OR per 25 points (95% CI)", p = "P",
                                     inter = "Ratio of ORs (95% CI)")
  ft <- flextable::merge_v(ft, j = c(1, 2))
  style_table(ft, size = 7.5, widths = c(0.65, 0.9, 1.35, 0.85, 1.05, 0.45, 1.0))
}

make_tables <- function(res, file) {
  doc <- officer::read_docx()
  add <- function(doc, cap, ft) {
    doc <- officer::body_add_par(doc, cap)
    flextable::body_add_flextable(doc, ft)
  }
  doc <- add(doc, "Table 1. Baseline characteristics", table_baseline(res))
  doc <- add(doc, "Table 2. Primary and secondary outcomes", table_outcomes(res))
  doc <- add(doc, "Table A.2. Confounding control and sensitivity analyses", table_sensitivity(res))
  doc <- add(doc, "Table A.3. Airway strata and E-values", table_strata(res))
  print(doc, target = file)
  invisible(file)
}
