# All analyses. The primary criterion (adjusted OR > 1 with a 95% CI excluding 1 in both
# databases) is checked before any further analysis is run.

run_analysis <- function(cohorts) {
  rows <- list(); fits <- list(); describe <- list()
  add <- function(r) rows[[length(rows) + 1]] <<- r

  for (s in names(cohorts)) {
    pr <- estimate(cohorts[[s]]$data, s, "primary", "Model 3 (primary)", "Primary outcome")
    add(pr$row); fits[[s]] <- pr$fm
  }
  est <- do.call(rbind, rows)
  gate <- all(est$low > 1 & est$p < 0.05)
  if (!gate) return(list(estimates = est, gate = FALSE, flows = lapply(cohorts, `[[`, "flow")))

  # Patients set aside by the primary model (a missing-data stratum without outcome
  # variation) are removed from every analysis so that all models share one cohort.
  for (s in names(cohorts)) {
    d0 <- cohorts[[s]]$data; keep <- d0$id %in% fits[[s]]$s$id
    gone <- d0[!keep, PRIMARY, drop = FALSE]
    describe[[s]]$separated <- sum(!keep)
    describe[[s]]$separated_missing <- if (any(!keep)) colSums(is.na(gone)) else NULL
    describe[[s]]$separated_events <- sum(d0$y[!keep])
    cohorts[[s]]$data <- d0[keep, ]
  }
  for (s in names(cohorts)) {
    co <- cohorts[[s]]; d <- co$data; fm <- fits[[s]]
    # Primary outcome: sequential models, risk ratio, standardized risk difference.
    add(estimate(d, s, "model1", "Model 1 (unadjusted)", "Primary outcome", cov = character(0))$row)
    add(estimate(d, s, "model2", "Model 2 (age, sex, stroke type)", "Primary outcome", cov = DEMOGRAPHIC)$row)
    rr <- estimate(d, s, "adjusted_rr", "Adjusted risk ratio", "Primary outcome", measure = "RR")$row
    add(rr)
    rd <- standardised_difference(fm)
    add(result_row(fm, "standardized_rd", "Standardized risk difference (percentage points)",
                   "Primary outcome", "RD", rd))
    arm1 <- standardised_arm(fm, "x", 1); arm0 <- standardised_arm(fm, "x", 0)

    # Secondary outcomes.
    add(estimate(d, s, "above150", "Sodium > 150 mmol/L", "Secondary outcome", outcome = "y150")$row)
    cc <- d[stats::complete.cases(d[, PRIMARY]), ]
    add(estimate(cc, s, "peak_change", "Rise from baseline to peak sodium (mmol/L)", "Secondary outcome",
                 outcome = "change", measure = "MD")$row)

    # Confounding control.
    add(estimate(d, s, "osmo6_adjusted", "Model 3 + osmotic therapy by 6 h", "Confounding control",
                 cov = c(PRIMARY, "osmo6"))$row)
    add(estimate(cc, s, "complete_case", "Complete-case analysis", "Missing data")$row)
    add(mi_estimate(d, s))

    # Detection and selection.
    add(estimate(d, s, "first_repeat", "First follow-up sodium only", "Detection and selection",
                 outcome = "yfirst")$row)
    add(estimate(d, s, "test_count", "Model 3 + number of follow-up sodium tests", "Detection and selection",
                 cov = c(PRIMARY, "lognna"))$row)
    L <- co$landmark_normal
    wfit <- fit_model(L, s, PRIMARY, outcome = "retested", drop_separated = FALSE)
    p_rt <- stats::fitted(wfit$m)
    names(p_rt) <- wfit$s$id
    sw <- mean(L$retested) / p_rt[as.character(d$id)]
    add(estimate(d, s, "ipw_retest", "Weighted for the probability of retesting", "Detection and selection",
                 weights = as.numeric(sw), drop_separated = FALSE)$row)
    L$y_any <- ifelse(is.na(L$namax1), 0, as.numeric(L$namax1 > 145))
    add(estimate(L, s, "untested_as_normal", "Untested patients counted as normonatremic",
                 "Detection and selection", outcome = "y_any")$row)

    # Osmotic therapy as an explanation.
    add(estimate(d[d$osmo48 == 0, ], s, "no_osmo48", "No recorded osmotic therapy through 48 h",
                 "Osmotic therapy")$row)

    # Exposure and cohort definition (eICU-CRD only).
    if (s == "eicu") {
      g <- co$full[!is.na(co$full$ap_intubated) & co$full$ap_intubated == 1, ]
      cap <- aggregate(a24 ~ site, data = g, FUN = function(z) c(mean = mean(z), n = length(z)))
      cap <- data.frame(site = cap$site, mean = cap$a24[, "mean"], n = cap$a24[, "n"])
      hi <- cap$site[cap$mean >= 0.7 & cap$n >= 10]
      add(estimate(d[d$site %in% hi, ], s, "high_capture", "Hospitals with complete airway charting",
                   "Exposure and cohort definition")$row)
      add(estimate(d[!is.na(d$dxmin) & d$dxmin < 360, ], s, "dx_by_6h", "Stroke diagnosis entered by 6 h",
                   "Exposure and cohort definition")$row)
      describe[[s]]$capture <- list(hospitals = length(hi), all = length(unique(cap$site)))
    }

    # Functional form and timing of the motor score, flexible covariates.
    worst <- c(setdiff(PRIMARY, MOTOR_CAT), "mw5", "mw4", "mw3", "mw12")
    add(estimate(d, s, "motor_linear", "Model 3 with linear first motor GCS", "Functional form", cov = PRIMARY_LINEAR)$row)
    add(estimate(d, s, "motor_worst", "Model 3 with lowest motor GCS before 6 h", "Functional form", cov = worst)$row)
    sp <- function(v, nm) { b <- splines::ns(v, df = 3); colnames(b) <- paste0(nm, "_s", 1:3); as.data.frame(unclass(b)[, 1:3]) }
    d$glu0f <- ifelse(is.na(d$glu0), 110, d$glu0); d$glu0_na <- as.numeric(is.na(d$glu0))
    dfl <- cbind(d, sp(d$age, "age"), sp(d$glu0f, "glu"), sp(d$na0, "na"))
    flex <- c(paste0("age_s", 1:3), "male", "ich", "sah", paste0("na_s", 1:3), paste0("glu_s", 1:3), "glu0_na",
              "logcr", MOTOR_CAT, "hr0", "bp0")
    add(estimate(dfl, s, "flexible", "Natural splines for age, baseline sodium and glucose", "Functional form", cov = flex)$row)

    # Unequal follow-up and competing exits from the ICU.
    add(estimate(d[d$icu48 == 1, ], s, "icu48", "Alive and in the ICU through 48 h", "Follow-up and competing events")$row)
    d$logfu <- log(d$fu_h)
    add(estimate(d, s, "fu_adjusted", "Model 3 + log hours of follow-up", "Follow-up and competing events", cov = c(PRIMARY, "logfu"))$row)

    # Exposure definition and pre-ICU baseline sodium.
    if (sum(d$a6_trach) > 0)
      add(estimate(d[d$a6_trach == 0, ], s, "ett_only", "No tracheostomy record before 6 h", "Exposure and cohort definition")$row)
    add(estimate(co$data_pre, s, "pre_icu_baseline", "Baseline window from 6 h before ICU admission", "Exposure and cohort definition")$row)

    # Effect modification (nominal P values).
    d$stroke <- d$dx
    d$motor_grp <- ifelse(is.na(d$motor), NA, ifelse(d$motor >= 6, "6", "1-5"))
    d$age_grp <- ifelse(d$age >= 65, "65+", "<65")
    d$sex_grp <- ifelse(d$male == 1, "male", "female")
    d$osmo_grp <- ifelse(d$osmo6 == 1, "yes", "no")
    sub <- rbind(
      interaction_estimates(d, s, "stroke", c("AIS", "ICH", "SAH"),
                            c("Ischemic stroke", "Intracerebral hemorrhage", "Subarachnoid hemorrhage")),
      interaction_estimates(d, s, "motor_grp", c("6", "1-5"), c("Motor GCS 6", "Motor GCS 1\u20135")),
      interaction_estimates(transform(d, motorw_grp = ifelse(is.na(motor_min), NA, ifelse(motor_min >= 6, "6", "1-5"))),
                            s, "motorw_grp", c("6", "1-5"), c("Lowest motor GCS 6", "Lowest motor GCS 1\u20135"), cov = worst),
      interaction_estimates(d, s, "age_grp", c("<65", "65+"), c("Age < 65 years", "Age \u2265 65 years")),
      interaction_estimates(d, s, "sex_grp", c("female", "male"), c("Women", "Men")))

    describe[[s]] <- c(describe[[s]], list(
      n = nrow(fm$s), events = sum(fm$s$y), sites = fm$G,
      arms = rbind(x1 = arm1, x0 = arm0),
      evalue = c(point = e_value(rr$effect), ci = e_value(rr$low)),
      subgroups = sub,
      testing = testing_summary(L),
      outcomes = outcome_summary(d),
      missing = sapply(d[, c("glu0", "cr0", "motor", "hr0", "bp0", "motor_min")], function(z) sum(is.na(z))),
      crossover = c(unexposed_airway_6_48 = sum(d$x == 0 & (d$a24 == 1 | d$a48 == 1)), unexposed = sum(d$x == 0),
                    exposed_airway_24_48 = sum(d$x == 1 & d$a48 == 1), exposed = sum(d$x == 1),
                    exposed_trach = sum(d$x == 1 & d$a6_trach == 1), unexposed_trach = sum(d$x == 0 & d$a6_trach == 1)),
      followup = do.call(rbind, lapply(c(1, 0), function(a) { g <- d[d$x == a, ]
        data.frame(x = a, fu_med = stats::median(g$fu_h), fu_q1 = stats::quantile(g$fu_h, .25), fu_q3 = stats::quantile(g$fu_h, .75),
                   icu48 = sum(g$icu48), n = nrow(g)) })),
      pre_flow = c(baseline_normal_pre = co$flow$baseline_normal_pre, repeat_pre = co$flow$repeat_pre)))
  }
  est <- do.call(rbind, rows)
  for (s in names(cohorts)) {
    i <- est$source == s & est$key %in% c("above150", "peak_change")
    est$p_holm[i] <- stats::p.adjust(est$p[i], "holm")
  }
  baseline <- lapply(cohorts, function(co) baseline_table(co$data))
  list(estimates = est, gate = TRUE, describe = describe, baseline = baseline,
       flows = lapply(cohorts, `[[`, "flow"), osmo_items = cohorts$mimic$osmo_items)
}

testing_summary <- function(L) {
  do.call(rbind, lapply(c(1, 0), function(a) {
    g <- L[L$x == a, ]; r <- g[g$retested == 1, ]
    q <- stats::quantile(r$nna, c(0.25, 0.5, 0.75)); h <- stats::quantile(r$mfirst1 / 60, c(0.25, 0.5, 0.75))
    data.frame(x = a, n = nrow(g), retested = nrow(r), tests_med = q[[2]], tests_q1 = q[[1]], tests_q3 = q[[3]],
               first_h_med = h[[2]], first_h_q1 = h[[1]], first_h_q3 = h[[3]],
               osmo48 = sum(r$osmo48), osmo6 = sum(r$osmo6))
  }))
}

outcome_summary <- function(d) {
  do.call(rbind, lapply(c(1, 0), function(a) {
    g <- d[d$x == a, ]
    data.frame(x = a, n = nrow(g), y = sum(g$y), y150 = sum(g$y150), yfirst = sum(g$yfirst),
               peak_med = stats::median(g$namax1), died_unit = sum(g$died_unit), death = sum(g$death))
  }))
}

fmt_med <- function(z, d = 1) {
  q <- stats::quantile(z, c(0.25, 0.5, 0.75), na.rm = TRUE)
  sprintf(paste0("%.", d, "f (%.", d, "f\u2013%.", d, "f)"), q[2], q[1], q[3])
}
fmt_n <- function(k, m) sprintf("%d (%.1f)", k, 100 * k / m)

baseline_table <- function(d) {
  g1 <- d[d$x == 1, ]; g0 <- d[d$x == 0, ]
  cont <- function(v, lab, dig = 1) {
    p <- stats::wilcox.test(d[[v]] ~ d$x, exact = FALSE)$p.value
    data.frame(variable = lab, x1 = fmt_med(g1[[v]], dig), x0 = fmt_med(g0[[v]], dig), p = p)
  }
  bin <- function(z, lab) {
    tab <- table(factor(z, levels = c(0, 1)), d$x)
    p <- if (min(suppressWarnings(stats::chisq.test(tab)$expected)) < 5) stats::fisher.test(tab)$p.value
         else stats::chisq.test(tab, correct = FALSE)$p.value
    data.frame(variable = lab, x1 = fmt_n(sum(z[d$x == 1]), nrow(g1)), x0 = fmt_n(sum(z[d$x == 0]), nrow(g0)), p = p)
  }
  tp <- stats::chisq.test(table(d$dx, d$x), correct = FALSE)$p.value
  rbind(
    data.frame(variable = "Patients, n", x1 = as.character(nrow(g1)), x0 = as.character(nrow(g0)), p = NA),
    cont("age", "Age, years", 0),
    bin(1 - d$male, "Women"),
    data.frame(variable = "Stroke type", x1 = "", x0 = "", p = tp),
    bin(as.numeric(d$dx == "AIS"), "  Ischemic stroke"),
    bin(d$ich, "  Intracerebral hemorrhage"),
    bin(d$sah, "  Subarachnoid hemorrhage"),
    bin(d$copd, "Chronic obstructive pulmonary disease"),
    cont("motor", "First motor GCS score", 0),
    cont("hr0", "Heart rate, beats/min", 0),
    cont("bp0", "Systolic blood pressure, mmHg", 0),
    cont("na0", "Baseline sodium, mmol/L", 0),
    cont("glu0", "Glucose, mg/dL", 0),
    cont("cr0", "Creatinine, mg/dL", 2),
    cont("nna0", "Sodium tests before 6 h, n", 0),
    bin(d$osmo6, "Osmotic therapy by 6 h"),
    bin(d$osmo48, "Osmotic therapy by 48 h"),
    cont("nna", "Sodium tests after 6 h, n", 0),
    cont("los", "ICU length of stay, h", 0),
    cont("fu_h", "Hours of follow-up in the outcome window", 0),
    cont("namax1", "Peak follow-up sodium, mmol/L", 0),
    bin(d$y, "Any sodium > 145 mmol/L"),
    bin(d$y150, "Any sodium > 150 mmol/L"),
    bin(d$died_unit, "Death in the ICU"),
    bin(d$death, "In-hospital death"))
}
