# Primary, secondary, confounding-control and sensitivity analyses, run separately in each database.
# The prespecified rule: continue only if the adjusted primary OR is above 1 with two-sided P < 0.05
# in both databases.

primary_gate <- function(cohorts) {
  rows <- lapply(names(cohorts), function(s) estimate(cohorts[[s]], s, "primary", "primary"))
  rows <- do.call(rbind, rows)
  list(rows = rows, passed = all(rows$low > 1 & rows$p < 0.05))
}

site_dummies <- function(sub) {
  lev <- sort(unique(sub$site))
  M <- sapply(lev[-1], function(l) as.numeric(sub$site == l))
  colnames(M) <- paste0("hospital_", lev[-1])
  M
}

analyse_source <- function(d, src) {
  out <- list()
  add <- function(label, section, sub = d, ...) out[[length(out) + 1]] <<- estimate(sub, src, label, section, ...)
  # confounding control
  add("crude", "control", cov = character(0))
  add("age_sex", "control", cov = c("age10", "male"))
  # effect measures and shape
  add("risk_ratio", "measure", scale = "RR")
  add("risk_difference", "measure", scale = "RD")
  add("middle_vs_zero", "shape", term = "middle", cov = c(BASE, "upper"))
  add("upper_vs_zero", "shape", term = "upper", cov = c(BASE, "middle"))
  add("change_of_slope_at_25", "shape", cov = c(BASE, "x"), term = "hinge")
  # secondary outcomes, Holm-corrected within database
  sec <- rbind(estimate(d, src, "secondary", "secondary", endpoint = "unitdeath"),
               estimate(d, src, "secondary", "secondary", endpoint = "death7"))
  sec$p_holm <- stats::p.adjust(sec$p, method = "holm")
  out[[length(out) + 1]] <- sec
  # sensitivity analyses
  add("complete_motor", "sensitivity", d[!is.na(d$gcs), ])
  add("eight_hours", "sensitivity", d[d$n >= 8, ])
  add("all_paired_hours_preserved", "sensitivity", d[d$paired == d$n, ])
  add("RR24", "sensitivity", term = "x24")
  add("no_documented_airway", "sensitivity", d[d$broad_air == 0, ])
  add("observation_density_oxygen", "sensitivity", cov = c(BASE, "n", "paired", "spo"))
  phys <- d[!is.na(d$hr) & !is.na(d$bp), ]
  add("same_sample", "control", phys)
  add("HR_SBP", "control", phys, cov = c(BASE, "hr", "bp"))
  add("airway_interaction", "interaction", term = "interaction", cov = c(BASE, "x"))
  if (src == "eicu") {
    add("dx_by_12h", "sensitivity", d[!is.na(d$dxminute) & d$dxminute <= 720, ])
    add("expanded_airway", "sensitivity", cov = c(setdiff(BASE, "air"), "broad_air"))
    nun <- stats::ave(d$death, d$site, FUN = function(v) length(unique(v)))
    sub <- d[nun == 2, ]
    add("site_intercepts", "control", sub, extra = site_dummies(sub))
  }
  # supplementary adjustment for documented chronic conditions (physiology sample)
  add("HR_SBP_history", "control", phys, cov = c(BASE, "hr", "bp", "copd", "hf", "af", "dm"))
  # additional sensitivity analyses: oxygen support, limitation of treatment, severity, missing motor score
  if (src == "mimic") add("room_air_or_nasal_cannula", "sensitivity", d[d$o2doc == 1 & !is.na(d$o2high) & d$o2high == 0, ])
  add("no_care_limitation", "sensitivity", d[d$limit_care == 0, ])
  if (src == "eicu") {
    add("apache_sample", "control", d[!is.na(d$apache), ])
    add("apache_adjusted", "control", d[!is.na(d$apache), ], cov = c(BASE, "apache10"))
  }
  out[[length(out) + 1]] <- mi_estimate(d, src)
  do.call(rbind, out)
}

# Multiple imputation of the first motor GCS score (predictive mean matching, 20 data sets),
# primary model refitted in each data set and combined with Rubin's rules.
mi_estimate <- function(d, src, m = 20) {
  vars <- d[, c("gcs", "age", "male", "air", "broad_air", "x", "death", "hr", "bp", "spo", "n", "copd", "hf", "af", "dm")]
  meth <- mice::make.method(vars)
  meth[] <- ""
  meth[c("gcs", "hr", "bp")] <- "pmm"
  imp <- mice::mice(vars, m = m, method = meth, seed = 20261127, printFlag = FALSE)
  fits <- lapply(seq_len(m), function(i) {
    di <- d
    di$motor <- mice::complete(imp, i)$gcs
    fm <- fit_one(di, src, cov = c("age10", "male", "motor", "air"))
    c(b = unname(fm$b["x"]), v = fm$V["x", "x"], G = fm$G)
  })
  f <- do.call(rbind, fits)
  qbar <- mean(f[, "b"]); U <- mean(f[, "v"]); B <- stats::var(f[, "b"])
  se <- sqrt(U + (1 + 1 / m) * B)
  q <- if (src == "eicu") stats::qt(0.975, f[1, "G"] - 1) else stats::qnorm(0.975)
  p <- if (src == "eicu") 2 * stats::pt(-abs(qbar / se), f[1, "G"] - 1) else 2 * stats::pnorm(-abs(qbar / se))
  data.frame(source = src, section = "sensitivity", analysis = "motor_imputed", endpoint = "death", measure = "OR",
             n = nrow(d), events = sum(d$death), sites = f[1, "G"], effect = exp(qbar),
             low = exp(qbar - q * se), high = exp(qbar + q * se), p = p, p_holm = NA_real_, stringsAsFactors = FALSE)
}

# Post hoc descriptions: airway strata, E-values, standardized risk curve, observed risk by group.
describe_source <- function(d, src, est) {
  fm <- fit_one(d, src, cov = c(BASE, "x"), term = "interaction")
  strata <- rbind(
    cbind(stratum = "No documented invasive airway", t(lincom(fm, list(x = 1)))),
    cbind(stratum = "Documented invasive airway", t(lincom(fm, list(x = 1, interaction = 1)))))
  strata <- data.frame(strata, stringsAsFactors = FALSE)
  for (k in c("effect", "low", "high", "p")) strata[[k]] <- as.numeric(strata[[k]])
  strata$n <- c(sum(d$air == 0), sum(d$air == 1))
  strata$events <- c(sum(d$death[d$air == 0]), sum(d$death[d$air == 1]))
  strata$definition <- "Primary"
  inter <- lincom(fm, list(interaction = 1))
  fb <- fit_one(d, src, cov = c(setdiff(BASE, "air"), "broad_air", "x"), term = "broad_interaction")
  sb <- rbind(
    cbind(stratum = "No documented invasive airway", t(lincom(fb, list(x = 1)))),
    cbind(stratum = "Documented invasive airway", t(lincom(fb, list(x = 1, broad_interaction = 1)))))
  sb <- data.frame(sb, stringsAsFactors = FALSE)
  for (k in c("effect", "low", "high", "p")) sb[[k]] <- as.numeric(sb[[k]])
  sb$n <- c(sum(d$broad_air == 0), sum(d$broad_air == 1))
  sb$events <- c(sum(d$death[d$broad_air == 0]), sum(d$death[d$broad_air == 1]))
  sb$definition <- "Broad"
  inter_b <- lincom(fb, list(broad_interaction = 1))
  noair <- d[d$air == 0, ]
  noair_groups <- do.call(rbind, lapply(levels(d$group), function(g) {
    k <- noair$group == g; data.frame(group = g, n = sum(k), deaths = sum(noair$death[k])) }))
  airway_by_group <- tapply(d$air, d$group, mean)
  kp <- d$paired == d$n
  paired <- list(n_in = sum(kp), air_in = mean(d$air[kp]), n_out = sum(!kp), air_out = mean(d$air[!kp]),
                 death_noair_in = mean(d$death[kp & d$air == 0]), death_noair_out = mean(d$death[!kp & d$air == 0]))
  rr <- est[est$source == src & est$analysis == "risk_ratio", ]
  ev <- c(point = e_value(rr$effect), lower = e_value(rr$low))
  fp <- fit_one(d, src)
  curve <- standardised_curve(fp, "x", seq(0, 4, by = 0.05))
  r0 <- standardised_risk(fp, "x", 0)$risk; r1 <- standardised_risk(fp, "x", 1)$risk
  r4 <- standardised_risk(fp, "x", 4)$risk
  groups <- do.call(rbind, lapply(levels(d$group), function(g) {
    k <- d$group == g
    data.frame(group = g, n = sum(k), deaths = sum(d$death[k]), unit = sum(d$unitdeath[k]),
               death7 = sum(d$death7[k]))
  }))
  list(strata = strata, strata_broad = sb, inter = inter, inter_broad = inter_b, noair_groups = noair_groups,
       airway_by_group = airway_by_group, paired = paired, air_deaths = c(n = sum(d$air), deaths = sum(d$death[d$air == 1])),
       broad_deaths = c(n = sum(d$broad_air), deaths = sum(d$death[d$broad_air == 1])), evalue = ev, curve = curve, std = c(r0 = r0, r25 = r1, r100 = r4), groups = groups,
       events = sum(d$death), n = nrow(d), unitdeaths = sum(d$unitdeath), deaths7 = sum(d$death7))
}

# Baseline characteristics by exposure group.
baseline_table <- function(d) {
  grp <- list(Overall = rep(TRUE, nrow(d)))
  for (g in levels(d$group)) grp[[g]] <- d$group == g
  med <- function(v, digits = 0) {
    f <- paste0("%.", digits, "f")
    sprintf(paste0(f, " (", f, "\u2013", f, ")"), stats::median(v, na.rm = TRUE),
            stats::quantile(v, 0.25, na.rm = TRUE), stats::quantile(v, 0.75, na.rm = TRUE))
  }
  allna <- function(v) all(is.na(v))
  o2sup <- as.integer(!is.na(d$o2high) & d$o2high == 1)
  npct <- function(v) sprintf("%s (%.1f)", format(sum(v, na.rm = TRUE), big.mark = ","), 100 * mean(v, na.rm = TRUE))
  kw <- function(v) stats::kruskal.test(v ~ d$group)$p.value
  cs <- function(v) {
    tb <- table(d$group, v)
    if (ncol(tb) < 2) return(NA_real_)
    e <- suppressWarnings(stats::chisq.test(tb))$expected
    if (any(e < 5)) stats::fisher.test(tb, simulate.p.value = TRUE, B = 1e5)$p.value else stats::chisq.test(tb)$p.value
  }
  rows <- list(
    list("Age, years", function(k) med(d$age[k]), kw(d$age)),
    list("Male sex", function(k) npct(d$male[k]), cs(d$male)),
    list("First motor GCS score, 0\u20136 h, recorded values", function(k) med(d$gcs[k]), kw(d$gcs)),
    list("Motor GCS score not recorded, 0\u20136 h", function(k) npct(is.na(d$gcs[k])), cs(is.na(d$gcs))),
    list("Documented invasive airway, 0\u201312 h, primary definition", function(k) npct(d$air[k]), cs(d$air)),
    list("Documented invasive airway, 0\u201312 h, broad definition", function(k) npct(d$broad_air[k]), cs(d$broad_air)),
    list("Oxygen support beyond nasal cannula, 0\u201312 h", function(k) if (allna(d$o2high)) "Not recorded" else npct(o2sup[k]), if (allna(d$o2high)) NA else cs(o2sup)),
    list("DNR, DNI or comfort measures by hour 12", function(k) npct(d$limit_care[k]), cs(d$limit_care)),
    list("APACHE IV score", function(k) if (allna(d$apache)) "Not recorded" else med(d$apache[k]), if (allna(d$apache)) NA else kw(d$apache)),
    list("Heart rate, 0\u20132 h, /min", function(k) med(d$hr[k]), kw(d$hr)),
    list("Systolic blood pressure, 0\u20132 h, mmHg", function(k) med(d$bp[k]), kw(d$bp)),
    list("Chronic obstructive pulmonary disease", function(k) npct(d$copd[k]), cs(d$copd)),
    list("Heart failure", function(k) npct(d$hf[k]), cs(d$hf)),
    list("Atrial fibrillation", function(k) npct(d$af[k]), cs(d$af)),
    list("Diabetes mellitus", function(k) npct(d$dm[k]), cs(d$dm)),
    list("Hours with SpO\u2082 \u226594% and recorded RR", function(k) med(d$n[k]), kw(d$n)),
    list("Mean SpO\u2082 in those hours, %", function(k) med(d$spo[k], 1), kw(d$spo)),
    list("Median hourly RR in those hours, /min", function(k) med(d$rrmed[k], 1), kw(d$rrmed)),
    list("ICU length of stay, days", function(k) med(d$los[k] / 24, 1), kw(d$los)))
  tab <- do.call(rbind, lapply(rows, function(r) {
    vals <- vapply(grp, r[[2]], character(1))
    data.frame(variable = r[[1]], t(vals), p = r[[3]], check.names = FALSE, stringsAsFactors = FALSE)
  }))
  missing <- c(hr = sum(is.na(d$hr)), bp = sum(is.na(d$bp)), hr_or_bp = sum(is.na(d$hr) | is.na(d$bp)),
               gcs = sum(is.na(d$gcs)), apache = sum(is.na(d$apache)), o2doc = sum(d$o2doc == 0))
  list(table = tab, n = vapply(grp, sum, numeric(1)), missing = missing)
}

run_analysis <- function(cohorts) {
  gate <- primary_gate(cohorts)
  if (!gate$passed) return(list(estimates = gate$rows, gate = FALSE))
  est <- rbind(gate$rows, do.call(rbind, lapply(names(cohorts), function(s) analyse_source(cohorts[[s]], s))))
  desc <- lapply(stats::setNames(names(cohorts), names(cohorts)), function(s) describe_source(cohorts[[s]], s, est))
  base <- lapply(cohorts, baseline_table)
  list(estimates = est, gate = TRUE, describe = desc, baseline = base)
}
