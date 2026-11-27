# Logistic and modified Poisson models with robust variance.
# MIMIC-IV (one hospital): HC0 sandwich variance, normal reference distribution.
# eICU-CRD: hospital-clustered sandwich variance with small-sample correction
# G/(G-1) x (N-1)/(N-K) and t(G-1) reference distribution.

BASE <- c("age10", "male", "motor", "missing_motor", "air")

fit_one <- function(d, source, cov = BASE, endpoint = "death", term = "x",
                    family = c("binomial", "poisson"), extra = NULL) {
  family <- match.arg(family)
  fields <- unique(c(endpoint, "site", term, cov))
  ok <- stats::complete.cases(d[, fields, drop = FALSE])
  s <- d[ok, , drop = FALSE]
  keep <- setdiff(cov, term)
  keep <- keep[vapply(keep, function(k) length(unique(s[[k]])) > 1, logical(1))]
  X <- s[, c(term, keep), drop = FALSE]
  if (!is.null(extra)) X <- cbind(X, extra[ok, , drop = FALSE])
  dat <- cbind(.y = as.numeric(s[[endpoint]]), X)
  fam <- if (family == "poisson") stats::poisson() else stats::binomial()
  m <- stats::glm(.y ~ ., data = dat, family = fam,
                  control = stats::glm.control(epsilon = 1e-12, maxit = 100))
  if (!m$converged || anyNA(stats::coef(m))) stop(sprintf("unstable fit: %s %s", source, term))
  if (source == "eicu") {
    G <- length(unique(s$site))
    V <- sandwich::vcovCL(m, cluster = s$site, type = "HC1", cadjust = TRUE)
  } else {
    G <- 1
    V <- sandwich::vcovHC(m, type = "HC0")
  }
  list(m = m, b = stats::coef(m), V = V, G = G, s = s, source = source,
       endpoint = endpoint, family = family)
}

crit_q <- function(fm) if (fm$source == "eicu") stats::qt(0.975, fm$G - 1) else stats::qnorm(0.975)
p_ref <- function(fm, z) if (fm$source == "eicu") 2 * stats::pt(-abs(z), fm$G - 1) else 2 * stats::pnorm(-abs(z))

# Linear combination of coefficients, reported on the exponential or identity scale.
lincom <- function(fm, weights, exp_scale = TRUE, scale = 1) {
  g <- stats::setNames(rep(0, length(fm$b)), names(fm$b))
  g[names(weights)] <- unlist(weights)
  est <- sum(g * fm$b)
  se <- sqrt(as.numeric(t(g) %*% fm$V %*% g))
  if (!is.finite(se) || se <= 0) stop("variance unavailable")
  q <- crit_q(fm)
  v <- scale * c(est, est - q * se, est + q * se)
  if (exp_scale) v <- exp(v)
  c(effect = v[1], low = v[2], high = v[3], p = p_ref(fm, est / se))
}

result_row <- function(fm, label, term, measure, v, section) {
  data.frame(source = fm$source, section = section, analysis = label, endpoint = fm$endpoint,
             measure = measure, n = nrow(fm$s), events = sum(fm$s[[fm$endpoint]]), sites = fm$G,
             effect = v[["effect"]], low = v[["low"]], high = v[["high"]], p = v[["p"]],
             p_holm = NA_real_, stringsAsFactors = FALSE)
}

estimate <- function(d, source, label, section, cov = BASE, endpoint = "death", term = "x",
                     scale = c("OR", "RR", "RD"), extra = NULL) {
  scale <- match.arg(scale)
  fm <- fit_one(d, source, cov, endpoint, term, if (scale == "RR") "poisson" else "binomial", extra)
  v <- if (scale == "RD") standardised_difference(fm, term) else lincom(fm, stats::setNames(list(1), term))
  result_row(fm, label, term, scale, v, section)
}

# Marginal risk difference (percentage points) between term = 1 and term = 0, delta-method variance.
standardised_risk <- function(fm, term, value) {
  X <- stats::model.matrix(fm$m)
  X[, term] <- value
  pr <- stats::plogis(as.vector(X %*% fm$b))
  list(risk = mean(pr), grad = colMeans(X * (pr * (1 - pr))))
}

standardised_difference <- function(fm, term, hi = 1, lo = 0) {
  r1 <- standardised_risk(fm, term, hi); r0 <- standardised_risk(fm, term, lo)
  est <- 100 * (r1$risk - r0$risk); g <- 100 * (r1$grad - r0$grad)
  se <- sqrt(as.numeric(t(g) %*% fm$V %*% g)); q <- crit_q(fm)
  c(effect = est, low = est - q * se, high = est + q * se, p = p_ref(fm, est / se))
}

standardised_curve <- function(fm, term, grid) {
  do.call(rbind, lapply(grid, function(v) {
    r <- standardised_risk(fm, term, v)
    lg <- stats::qlogis(r$risk); g <- r$grad / (r$risk * (1 - r$risk))
    se <- sqrt(as.numeric(t(g) %*% fm$V %*% g)); q <- crit_q(fm)
    data.frame(x = v, risk = r$risk, lo = stats::plogis(lg - q * se), hi = stats::plogis(lg + q * se))
  }))
}

# E-value for a risk ratio above 1 (VanderWeele and Ding, 2017).
e_value <- function(rr) ifelse(rr <= 1, 1, rr + sqrt(rr * (rr - 1)))
