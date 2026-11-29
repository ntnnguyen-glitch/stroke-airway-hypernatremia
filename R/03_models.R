# Regression helpers.
# MIMIC-IV (one hospital): HC1 sandwich variance, normal reference distribution.
# eICU-CRD: hospital-clustered sandwich variance with the correction G/(G-1) x (N-1)/(N-K)
# and a t(G-1) reference distribution.

PRIMARY_LINEAR <- c("age", "male", "ich", "sah", "na0", "glu0", "logcr", "motor", "hr0", "bp0")
DEMOGRAPHIC <- c("age", "male", "ich", "sah")
# Fixed values for missing covariates; a missing-value indicator enters the model alongside.
FILL <- c(motor = 6, hr0 = 80, bp0 = 120, glu0 = 110, logcr = 0, motor_min = 6, motor_last = 6,
          mc5 = 0, mc4 = 0, mc3 = 0, mc12 = 0, mw5 = 0, mw4 = 0, mw3 = 0, mw12 = 0)
MOTOR_CAT <- c("mc5", "mc4", "mc3", "mc12")
# Primary adjustment set: first motor GCS before 6 h entered as categories (6 = reference; 5; 4; 3; 1-2).
PRIMARY <- c("age", "male", "ich", "sah", "na0", "glu0", "logcr", MOTOR_CAT, "hr0", "bp0")

prep_design <- function(d, cov, outcome = "y", term = "x", drop_separated = TRUE) {
  d <- d[!is.na(d[[outcome]]) & !is.na(d[[term]]) & !is.na(d$site), , drop = FALSE]
  n0 <- nrow(d)
  cols <- term
  for (v in cov) {
    if (anyNA(d[[v]])) {
      if (!v %in% names(FILL)) stop("unexpected missing values in ", v)
      flag <- paste0(v, "_missing")
      d[[flag]] <- as.numeric(is.na(d[[v]]))
      d[[v]][is.na(d[[v]])] <- FILL[[v]]
      if (length(unique(d[[flag]])) > 1) cols <- c(cols, flag)
    }
    if (length(unique(d[[v]])) > 1) cols <- c(cols, v)
  }
  # Patients in a missing-indicator stratum whose outcome does not vary carry an infinite
  # indicator coefficient and no information on the exposure; they are set aside.
  if (drop_separated) repeat {
    removed <- FALSE
    for (flag in grep("_missing$", cols, value = TRUE)) {
      g <- d[[flag]] == 1
      if (any(g) && any(!g) && length(unique(d[[outcome]][g])) == 1) {
        d <- d[!g, , drop = FALSE]; removed <- TRUE
      }
    }
    if (!removed) break
  }
  cols <- cols[cols == term | vapply(cols, function(v) length(unique(d[[v]])) > 1, logical(1))]
  keep <- character(0)
  for (v in cols) {
    X <- cbind(1, as.matrix(d[, c(keep, v), drop = FALSE]))
    if (qr(X)$rank == length(keep) + 2) keep <- c(keep, v)
  }
  list(d = d, cols = keep, n0 = n0)
}

robust_vcov <- function(m, source, site) {
  if (source == "eicu") sandwich::vcovCL(m, cluster = site, type = "HC1", cadjust = TRUE)
  else sandwich::vcovHC(m, type = "HC1")
}

fit_model <- function(d, source, cov = PRIMARY, outcome = "y", term = "x",
                      family = c("binomial", "poisson", "gaussian"), weights = NULL,
                      drop_separated = TRUE, extra_terms = NULL) {
  family <- match.arg(family)
  if (!is.null(weights)) d$.w <- weights
  pd <- prep_design(d, cov, outcome, term, drop_separated && family != "gaussian")
  s <- pd$d
  dat <- data.frame(.y = as.numeric(s[[outcome]]), s[, pd$cols, drop = FALSE])
  if (!is.null(extra_terms)) for (nm in names(extra_terms)) dat[[nm]] <- extra_terms[[nm]](s)
  w <- if (!is.null(weights)) s$.w else NULL
  if (family == "gaussian") {
    m <- stats::lm(.y ~ ., data = dat)
  } else {
    fam <- if (family == "poisson") stats::poisson() else if (is.null(w)) stats::binomial() else stats::quasibinomial()
    m <- stats::glm(.y ~ ., data = dat, family = fam, weights = w,
                    control = stats::glm.control(epsilon = 1e-11, maxit = 120))
    if (!m$converged) stop(sprintf("model did not converge: %s", source))
  }
  if (anyNA(stats::coef(m))) stop(sprintf("aliased coefficients: %s", source))
  G <- length(unique(s$site))
  list(m = m, b = stats::coef(m), V = robust_vcov(m, source, s$site), G = G, s = s,
       n0 = pd$n0, source = source, outcome = outcome, family = family, cols = pd$cols)
}

crit_q <- function(fm) if (fm$source == "eicu") stats::qt(0.975, fm$G - 1) else stats::qnorm(0.975)
p_ref <- function(fm, z) if (fm$source == "eicu") 2 * stats::pt(-abs(z), fm$G - 1) else 2 * stats::pnorm(-abs(z))

lincom <- function(fm, weights, exp_scale = TRUE) {
  g <- stats::setNames(rep(0, length(fm$b)), names(fm$b))
  g[names(weights)] <- unlist(weights)
  est <- sum(g * fm$b)
  se <- sqrt(as.numeric(t(g) %*% fm$V %*% g))
  if (!is.finite(se) || se <= 0) stop("variance unavailable")
  q <- crit_q(fm)
  v <- c(est, est - q * se, est + q * se)
  if (exp_scale) v <- exp(v)
  c(effect = v[1], low = v[2], high = v[3], p = p_ref(fm, est / se), se = se)
}

group_counts <- function(fm, term = "x") {
  s <- fm$s; y <- s[[fm$outcome]]
  if (fm$family == "gaussian") return(c(n1 = sum(s[[term]] == 1), e1 = NA, n0 = sum(s[[term]] == 0), e0 = NA))
  c(n1 = sum(s[[term]] == 1), e1 = sum(y[s[[term]] == 1]), n0 = sum(s[[term]] == 0), e0 = sum(y[s[[term]] == 0]))
}

result_row <- function(fm, key, label, section, measure, v, term = "x") {
  gc <- group_counts(fm, term)
  data.frame(source = fm$source, key = key, label = label, section = section, outcome = fm$outcome,
             measure = measure, n_initial = fm$n0, n = nrow(fm$s),
             events = if (fm$family == "gaussian") NA else sum(fm$s[[fm$outcome]]),
             n_x1 = gc[["n1"]], events_x1 = gc[["e1"]], n_x0 = gc[["n0"]], events_x0 = gc[["e0"]],
             sites = fm$G, effect = v[["effect"]], low = v[["low"]], high = v[["high"]], p = v[["p"]],
             p_holm = NA_real_, stringsAsFactors = FALSE)
}

estimate <- function(d, source, key, label, section, cov = PRIMARY, outcome = "y",
                     measure = c("OR", "RR", "MD"), weights = NULL, ...) {
  measure <- match.arg(measure)
  family <- switch(measure, OR = "binomial", RR = "poisson", MD = "gaussian")
  fm <- fit_model(d, source, cov, outcome, "x", family, weights, ...)
  v <- lincom(fm, list(x = 1), exp_scale = measure != "MD")
  list(row = result_row(fm, key, label, section, measure, v), fm = fm)
}

# Covariate-standardized risks (g-computation) with delta-method variance.
standardised_risk <- function(fm, term, value) {
  X <- stats::model.matrix(fm$m)
  X[, term] <- value
  pr <- stats::plogis(as.vector(X %*% fm$b))
  list(risk = mean(pr), grad = colMeans(X * (pr * (1 - pr))))
}
standardised_arm <- function(fm, term, value) {
  r <- standardised_risk(fm, term, value)
  lg <- stats::qlogis(r$risk); g <- r$grad / (r$risk * (1 - r$risk))
  se <- sqrt(as.numeric(t(g) %*% fm$V %*% g)); q <- crit_q(fm)
  c(risk = r$risk, low = stats::plogis(lg - q * se), high = stats::plogis(lg + q * se))
}
standardised_difference <- function(fm, term = "x") {
  r1 <- standardised_risk(fm, term, 1); r0 <- standardised_risk(fm, term, 0)
  est <- 100 * (r1$risk - r0$risk); g <- 100 * (r1$grad - r0$grad)
  se <- sqrt(as.numeric(t(g) %*% fm$V %*% g)); q <- crit_q(fm)
  c(effect = est, low = est - q * se, high = est + q * se, p = p_ref(fm, est / se))
}

# Multiple imputation by chained equations (predictive mean matching). The imputation model
# contains the outcome, the exposure, all covariates and, in eICU-CRD, the hospital as a factor.
# Pooling uses Rubin's rules with Barnard-Rubin degrees of freedom.
mi_estimate <- function(d, source, m = 20, cov = PRIMARY, key = "multiple_imputation",
                        label = "Multiple imputation of missing covariates") {
  vars <- unique(c("y", "x", cov))
  dd <- d[, c(vars, "site")]
  imp_data <- dd[, vars]
  if (source == "eicu") imp_data$site_f <- factor(dd$site)
  imp <- mice::mice(imp_data, m = m, method = "pmm", maxit = 10, printFlag = FALSE, seed = 20261129)
  q <- u <- numeric(m); G <- length(unique(dd$site)); k <- NA
  for (j in seq_len(m)) {
    ck <- mice::complete(imp, j); ck$site <- dd$site
    fm <- fit_model(ck, source, cov, drop_separated = FALSE)
    q[j] <- fm$b[["x"]]; u[j] <- fm$V["x", "x"]; k <- length(fm$b)
  }
  qbar <- mean(q); ubar <- mean(u); bvar <- stats::var(q); tv <- ubar + (1 + 1 / m) * bvar; se <- sqrt(tv)
  lambda <- (1 + 1 / m) * bvar / tv
  dfcom <- if (source == "eicu") G - 1 else nrow(d) - k
  df_old <- (m - 1) / lambda^2
  df_obs <- (dfcom + 1) / (dfcom + 3) * dfcom * (1 - lambda)
  df <- 1 / (1 / df_old + 1 / df_obs)
  crit <- stats::qt(0.975, df); p <- 2 * stats::pt(-abs(qbar / se), df)
  data.frame(source = source, key = key, label = label,
             section = "Missing data", outcome = "y", measure = "OR", n_initial = nrow(d), n = nrow(d),
             events = sum(d$y), n_x1 = sum(d$x == 1), events_x1 = sum(d$y[d$x == 1]),
             n_x0 = sum(d$x == 0), events_x0 = sum(d$y[d$x == 0]), sites = G,
             effect = exp(qbar), low = exp(qbar - crit * se), high = exp(qbar + crit * se), p = p,
             p_holm = NA_real_, stringsAsFactors = FALSE)
}

# Exposure-by-modifier product terms; stratum odds ratios and a joint Wald test.
interaction_estimates <- function(d, source, modifier, levels, labels, cov = PRIMARY) {
  d <- d[!is.na(d[[modifier]]), , drop = FALSE]
  ids <- seq_along(levels)[-1]
  for (i in ids) d[[paste0("m_", i)]] <- as.numeric(d[[modifier]] == levels[i])
  extra <- lapply(ids, function(i) { force(i); function(s) s$x * s[[paste0("m_", i)]] })
  names(extra) <- paste0("xm_", ids)
  fm <- fit_model(d, source, unique(c(cov, paste0("m_", ids))), extra_terms = extra)
  pr <- paste0("xm_", ids)
  b <- fm$b[pr]; V <- fm$V[pr, pr, drop = FALSE]
  w <- as.numeric(t(b) %*% solve(V) %*% b)
  p_int <- if (source == "eicu") stats::pf(w / length(pr), length(pr), fm$G - 1, lower.tail = FALSE)
           else stats::pchisq(w, length(pr), lower.tail = FALSE)
  out <- lapply(seq_along(levels), function(i) {
    wts <- list(x = 1); if (i > 1) wts[[paste0("xm_", i)]] <- 1
    v <- lincom(fm, wts)
    s <- fm$s[fm$s[[modifier]] == levels[i], ]
    data.frame(source = source, modifier = modifier, level = labels[i], n = nrow(s), events = sum(s$y),
               n_x1 = sum(s$x == 1), events_x1 = sum(s$y[s$x == 1]),
               effect = v[["effect"]], low = v[["low"]], high = v[["high"]], p_int = p_int,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# E-value for a risk ratio above 1 (VanderWeele and Ding, 2017).
e_value <- function(rr) ifelse(rr <= 1, 1, rr + sqrt(rr * (rr - 1)))
