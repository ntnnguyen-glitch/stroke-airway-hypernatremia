# Tables (flextable, Times New Roman, three-line style).

f2 <- function(x, d = 2) formatC(x, format = "f", digits = d)
ci_txt <- function(e, l, h, d = 2) sprintf("%s (%s\u2013%s)", f2(e, d), f2(l, d), f2(h, d))
p_txt <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
fmt_n <- function(k, m) sprintf("%d (%.1f)", as.integer(k), 100 * k / m)
get_row <- function(est, s, key) { r <- est[est$source == s & est$key == key, ]; if (nrow(r) == 1) r else NULL }

style_table <- function(ft, size = 8) {
  ft <- font(ft, fontname = "Times New Roman", part = "all")
  ft <- fontsize(ft, size = size, part = "all")
  ft <- border_remove(ft)
  b <- officer::fp_border(color = "black", width = 0.75)
  ft <- hline_top(ft, border = b, part = "header")
  ft <- hline_bottom(ft, border = b, part = "header")
  ft <- hline_bottom(ft, border = b, part = "body")
  ft <- padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  ft <- align(ft, j = 1, align = "left", part = "all")
  ft <- align(ft, j = seq(2, ncol_keys(ft)), align = "center", part = "all")
  ft <- valign(ft, valign = "center", part = "all")
  ft
}

table_baseline <- function(res) {
  m <- res$baseline$mimic; e <- res$baseline$eicu
  df <- data.frame(Characteristic = m$variable, m1 = m$x1, m0 = m$x0, mp = p_txt(m$p),
                   e1 = e$x1, e0 = e$x0, ep = p_txt(e$p), stringsAsFactors = FALSE)
  ft <- flextable(df)
  ft <- set_header_labels(ft, Characteristic = "Characteristic", m1 = "Airway", m0 = "No airway", mp = "P",
                          e1 = "Airway", e0 = "No airway", ep = "P")
  ft <- add_header_row(ft, values = c("", "MIMIC-IV", "eICU-CRD"), colwidths = c(1, 3, 3))
  ft <- style_table(ft)
  ft <- hline(ft, i = 1, j = 2:7, border = officer::fp_border(width = 0.5), part = "header")
  ft <- width(ft, j = 1, width = 1.75); ft <- width(ft, j = c(2, 3, 5, 6), width = 0.88); ft <- width(ft, j = c(4, 7), width = 0.5)
  ft
}

table_outcomes <- function(res) {
  est <- res$estimates
  line <- function(key, lab, d = 2, holm = FALSE) {
    v <- sapply(c("mimic", "eicu"), function(s) {
      r <- get_row(est, s, key)
      c(ci_txt(r$effect, r$low, r$high, d), p_txt(if (holm) r$p_holm else r$p),
        if (is.na(r$events)) as.character(r$n) else sprintf("%d/%d", as.integer(r$events), as.integer(r$n)))
    })
    data.frame(Analysis = lab, mn = v[3, 1], me = v[1, 1], mp = v[2, 1], en = v[3, 2], ee = v[1, 2], ep = v[2, 2])
  }
  ev <- function() {
    v <- sapply(c("mimic", "eicu"), function(s) { x <- res$describe[[s]]$evalue; sprintf("%s (%s)", f2(x[["point"]]), f2(x[["ci"]])) })
    data.frame(Analysis = "E-value for the adjusted risk ratio (CI limit)", mn = "", me = v[1], mp = "", en = "", ee = v[2], ep = "")
  }
  hdr <- function(t) data.frame(Analysis = t, mn = "", me = "", mp = "", en = "", ee = "", ep = "")
  df <- rbind(
    hdr("Primary outcome: any sodium > 145 mmol/L"),
    line("model1", "  Model 1, odds ratio"), line("model2", "  Model 2, odds ratio"),
    line("primary", "  Model 3 (primary), odds ratio"),
    line("complete_case", "  Model 3, complete cases, odds ratio"),
    line("multiple_imputation", "  Model 3, multiple imputation, odds ratio"),
    line("adjusted_rr", "  Model 3, risk ratio"),
    line("standardized_rd", "  Standardized risk difference, percentage points", 1),
    ev(),
    hdr("Secondary outcomes (Holm-adjusted P)"),
    line("above150", "  Any sodium > 150 mmol/L, odds ratio", holm = TRUE),
    line("peak_change", "  Rise to peak sodium, mean difference (mmol/L)", holm = TRUE))
  ft <- flextable(df)
  ft <- set_header_labels(ft, Analysis = "Outcome and measure", mn = "Events/N", me = "Estimate (95% CI)", mp = "P",
                          en = "Events/N", ee = "Estimate (95% CI)", ep = "P")
  ft <- add_header_row(ft, values = c("", "MIMIC-IV", "eICU-CRD"), colwidths = c(1, 3, 3))
  ft <- style_table(ft)
  ft <- bold(ft, i = c(1, 10), j = 1, part = "body")
  ft <- hline(ft, i = 1, j = 2:7, border = officer::fp_border(width = 0.5), part = "header")
  ft <- width(ft, j = 1, width = 1.95); ft <- width(ft, j = c(2, 5), width = 0.62); ft <- width(ft, j = c(3, 6), width = 1.04)
  ft <- width(ft, j = c(4, 7), width = 0.5)
  ft
}

SENS_ORDER <- list(
  "Confounding control and functional form" = c("model1", "model2", "primary", "motor_linear", "motor_worst", "flexible", "osmo6_adjusted"),
  "Missing data" = c("complete_case", "multiple_imputation"),
  "Detection and selection" = c("first_repeat", "test_count", "ipw_retest", "untested_as_normal"),
  "Follow-up and competing exits" = c("icu48", "fu_adjusted"),
  "Osmotic therapy" = c("no_osmo48"),
  "Exposure and cohort definition" = c("ett_only", "pre_icu_baseline", "high_capture", "dx_by_6h"))

table_sensitivity <- function(res) {
  est <- res$estimates
  out <- list()
  for (sec in names(SENS_ORDER)) {
    out[[length(out) + 1]] <- data.frame(Analysis = sec, mn = "", me = "", en = "", ee = "")
    for (k in SENS_ORDER[[sec]]) {
      lab <- est$label[est$key == k][1]
      v <- sapply(c("mimic", "eicu"), function(s) {
        r <- get_row(est, s, k)
        if (is.null(r)) c("", if (k == "ett_only") "No record" else "Not applicable")
        else c(sprintf("%d/%d", as.integer(r$events), as.integer(r$n)), ci_txt(r$effect, r$low, r$high))
      })
      out[[length(out) + 1]] <- data.frame(Analysis = paste0("  ", lab), mn = v[1, 1], me = v[2, 1], en = v[1, 2], ee = v[2, 2])
    }
  }
  df <- do.call(rbind, out)
  ft <- flextable(df)
  ft <- set_header_labels(ft, Analysis = "Analysis", mn = "Events/N", me = "OR (95% CI)", en = "Events/N", ee = "OR (95% CI)")
  ft <- add_header_row(ft, values = c("", "MIMIC-IV", "eICU-CRD"), colwidths = c(1, 2, 2))
  ft <- style_table(ft)
  ft <- bold(ft, i = which(df$mn == "" & df$me == "" & !startsWith(df$Analysis, " ")), j = 1, part = "body")
  ft <- hline(ft, i = 1, j = 2:5, border = officer::fp_border(width = 0.5), part = "header")
  ft <- width(ft, j = 1, width = 2.45); ft <- width(ft, j = c(2, 4), width = 0.72); ft <- width(ft, j = c(3, 5), width = 1.19)
  ft
}

table_testing <- function(res) {
  rows <- list()
  for (s in c("mimic", "eicu")) {
    t <- res$describe[[s]]$testing
    for (a in c(1, 0)) {
      r <- t[t$x == a, ]
      rows[[length(rows) + 1]] <- data.frame(
        Database = if (s == "mimic") "MIMIC-IV" else "eICU-CRD",
        Group = if (a == 1) "Airway" else "No airway",
        n = as.character(r$n), ret = fmt_n(r$retested, r$n),
        tests = sprintf("%.0f (%.0f\u2013%.0f)", r$tests_med, r$tests_q1, r$tests_q3),
        first = sprintf("%.1f (%.1f\u2013%.1f)", r$first_h_med, r$first_h_q1, r$first_h_q3),
        osmo = fmt_n(r$osmo48, r$retested))
    }
  }
  df <- do.call(rbind, rows)
  ft <- flextable(df)
  ft <- set_header_labels(ft, Database = "Database", Group = "Group", n = "Normal sodium at 6 h, n",
                          ret = "Retested after 6 h, n (%)", tests = "Follow-up tests, median (IQR)",
                          first = "Time to first follow-up test, h", osmo = "Osmotic therapy by 48 h, n (%)")
  ft <- style_table(ft); ft <- merge_v(ft, j = 1)
  ft <- width(ft, j = 1:7, width = c(0.75, 0.75, 0.85, 0.95, 0.95, 1.0, 1.0))
  ft
}

table_subgroups <- function(res) {
  rows <- list()
  for (s in c("mimic", "eicu")) {
    t <- res$describe[[s]]$subgroups
    t$Database <- if (s == "mimic") "MIMIC-IV" else "eICU-CRD"
    rows[[s]] <- data.frame(Database = t$Database, Subgroup = t$level,
                            ev = sprintf("%d/%d", as.integer(t$events), as.integer(t$n)),
                            or = ci_txt(t$effect, t$low, t$high), pint = p_txt(t$p_int))
  }
  df <- do.call(rbind, rows)
  ft <- flextable(df)
  ft <- set_header_labels(ft, Database = "Database", Subgroup = "Subgroup", ev = "Events/N",
                          or = "OR (95% CI)", pint = "P for interaction")
  ft <- style_table(ft); ft <- merge_v(ft, j = c(1, 5))
  ft <- width(ft, j = 1:5, width = c(0.9, 1.9, 0.9, 1.2, 0.9))
  ft
}

table_definitions <- function(res) {
  items <- res$osmo_items
  osmo_m <- if (!is.null(items)) paste(sprintf("%s (%s)", items$itemid, items$label), collapse = "; ") else ""
  df <- data.frame(
    Item = c("Population", "Time zero and landmark", "Exposure", "Primary outcome", "Secondary outcomes",
             "Sodium", "Glucose and creatinine", "Motor GCS", "Heart rate and systolic blood pressure",
             "Osmotic therapy", "Tracheostomy records", "Pre-ICU baseline window", "Hospital airway charting (eICU-CRD)", "Stroke diagnosis timing (eICU-CRD)"),
    MIMIC = c("First stroke-related ICU stay of adults; principal hospital diagnosis ICD-9 433.x1/434.x1, 430, 431 or ICD-10 I63, I60, I61 (diagnoses_icd, seq_num = 1)",
              "ICU admission (icustays.intime); landmark 6 h; alive and in the ICU and hospital beyond 6 h",
              "Endotracheal or tracheostomy tube documented in chartevents (226732, 223837, 225592, 225277, 223838) or invasive ventilation/intubation procedure (procedureevents 225792, 224385) overlapping [0, 6) h",
              "Any laboratory sodium > 145 mmol/L from 6 h to 48 h or ICU discharge",
              "Any sodium > 150 mmol/L in the same window; peak follow-up sodium minus first baseline sodium",
              "labevents 50983, 52623 (mEq/L or mmol/L, 105\u2013180); baseline is the first value in [0, 6 h); every value in [0, 6 h) within 135\u2013145",
              "labevents 50931, 52569 (glucose, mg/dL) and 50912, 52546 (creatinine, mg/dL); first value before 6 h",
              "chartevents 223901, first value before 6 h, categories 6, 5, 4, 3, 1\u20132; lowest value before 6 h in a sensitivity analysis",
              "chartevents 220045; 220050 or 220179; mean of hourly medians in hours 0\u20135",
              paste0("inputevents, amount > 0, start before 48 h: ", osmo_m),
              "chartevents 226732 values naming a tracheostomy tube or mask before 6 h",
              "labevents from 6 h before ICU admission to 6 h after it",
              "Not applicable",
              "Not applicable"),
    eICU = c("First stroke-related unit stay of adults; APACHE admission diagnosis of stroke, hemorrhage or SAH confirmed by diagnosis table entries within 12 h",
             "Unit admission (offset 0); landmark 6 h; alive and in the unit and hospital beyond 6 h",
             "respiratoryCare airway type (oral or nasal ETT, tracheostomy, double-lumen tube, cricothyrotomy), respiratoryCharting tube position or device entries, carePlanGeneral 'Intubated', or treatment 'endotracheal intubation' within [0, 6) h",
             "Same definition, lab table sodium",
             "Same definitions",
             "lab table 'sodium' (mmol/L, 105\u2013180); revised results replace originals",
             "lab table 'glucose' and 'creatinine' (mg/dL); first value before 6 h",
             "nurseCharting Glasgow coma score, Motor; first value before 6 h",
             "vitalPeriodic heart rate and invasive systolic pressure, vitalAperiodic non-invasive systolic pressure; mean of hourly medians in hours 0\u20135",
             "medication orders (not cancelled) and infusionDrug entries naming mannitol or 3%, 7.5% or 23.4% or hypertonic saline; inhaled, nebulized, ophthalmic, irrigation, topical, nasal and oral entries excluded",
             "respiratoryCare airway type tracheostomy, oxygen device trach mask/collar or tube position at a stoma before 6 h",
             "lab table offsets from \u2212360 to 360 min",
             "Hospitals with \u2265 10 APACHE-intubated neurological patients (stroke, seizure, traumatic brain injury, spinal cord injury) and an airway record within 24 h in \u2265 70% of them",
             "Earliest stroke diagnosis entry in the diagnosis table before 6 h"),
    stringsAsFactors = FALSE)
  ft <- flextable(df)
  ft <- set_header_labels(ft, Item = "Item", MIMIC = "MIMIC-IV 3.1", eICU = "eICU-CRD 2.0")
  ft <- style_table(ft, 7.5); ft <- align(ft, j = 2:3, align = "left", part = "all")
  ft <- width(ft, j = 1:3, width = c(1.2, 2.7, 2.7))
  ft
}

make_tables <- function(res, file) {
  doc <- officer::read_docx()
  for (ft in list(table_baseline(res), table_outcomes(res), table_sensitivity(res), table_testing(res),
                  table_subgroups(res), table_definitions(res))) {
    doc <- body_add_flextable(doc, ft); doc <- officer::body_add_par(doc, "")
  }
  print(doc, target = file)
}
