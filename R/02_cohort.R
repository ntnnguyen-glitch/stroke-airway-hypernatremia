# Landmark cohort: adults with acute stroke, alive and in the ICU at 6 h, every sodium value
# before 6 h within 135-145 mmol/L, and at least one sodium value after 6 h through 48 h.

build_cohort <- function(ex, source) {
  f <- as.data.frame(ex$analytic)
  num <- c("age", "male", "los", "hlos", "dt", "death", "died_unit", "hr0", "bp0", "motor",
           "a6", "a24", "a48", "cr0", "glu0", "na0", "nna0", "namin0", "namax0", "namax1",
           "nafirst1", "mfirst1", "nna", "first_osmo", "ap_intubated", "dxmin", "site", "copd",
           "motor_min", "motor_last", "trach_min", "na0_pre", "namin0_pre", "namax0_pre", "glu0_pre", "cr0_pre")
  for (v in intersect(num, names(f))) f[[v]] <- as.numeric(f[[v]])
  f$nna[is.na(f$nna)] <- 0
  f$nna0[is.na(f$nna0)] <- 0
  stroke <- f$dx %in% c("AIS", "ICH", "SAH")
  alive6 <- !is.na(f$los) & !is.na(f$hlos) & f$los > 6 & f$hlos > 6 &
    (f$death == 0 | (!is.na(f$dt) & f$dt > 6))
  has_na0 <- !is.na(f$na0)
  normal <- has_na0 & !is.na(f$namin0) & f$namin0 >= 135 & f$namax0 <= 145
  repeated <- !is.na(f$namax1)
  normal[is.na(normal)] <- FALSE

  f$ich <- as.numeric(f$dx == "ICH")
  f$sah <- as.numeric(f$dx == "SAH")
  f$logcr <- log2(f$cr0)
  f$x <- f$a6
  f$y <- as.numeric(f$namax1 > 145)
  f$y150 <- as.numeric(f$namax1 > 150)
  f$yfirst <- as.numeric(f$nafirst1 > 145)
  f$change <- f$namax1 - f$na0
  f$osmo6 <- as.numeric(!is.na(f$first_osmo) & f$first_osmo <= 360)
  f$osmo48 <- as.numeric(!is.na(f$first_osmo))
  f$lognna <- ifelse(f$nna > 0, log2(f$nna), NA)
  f$retested <- as.numeric(repeated)
  f$a6_trach <- as.numeric(!is.na(f$trach_min) & f$trach_min < 360)
  f$fu_h <- pmin(f$los, 48) - 6
  f$icu48 <- as.numeric(f$los >= 48 & (f$death == 0 | (!is.na(f$dt) & f$dt >= 48)))
  motor_dummies <- function(v, prefix) {
    out <- data.frame(a = as.numeric(v == 5), b = as.numeric(v == 4), c = as.numeric(v == 3), d = as.numeric(v <= 2))
    names(out) <- paste0(prefix, c("5", "4", "3", "12")); out
  }
  f <- cbind(f, motor_dummies(f$motor, "mc"), motor_dummies(f$motor_min, "mw"))
  normal_pre <- !is.na(f$na0_pre) & !is.na(f$namin0_pre) & f$namin0_pre >= 135 & f$namax0_pre <= 145

  base <- f[stroke & alive6, ]
  flow <- list(
    icu_stays = ex$icu_stays,
    stroke = sum(stroke),
    early_exit = sum(stroke & !alive6),
    landmark = sum(stroke & alive6),
    no_na0 = sum(stroke & alive6 & !has_na0),
    abnormal_na0 = sum(stroke & alive6 & has_na0 & !normal),
    baseline_normal = sum(stroke & alive6 & normal),
    no_repeat = sum(stroke & alive6 & normal & !repeated),
    repeat_n = sum(stroke & alive6 & normal & repeated),
    sites = length(unique(f$site[stroke & alive6 & normal & repeated]))
  )
  pre <- f[stroke & alive6 & normal_pre & repeated, ]
  pre$na0 <- pre$na0_pre; pre$glu0 <- pre$glu0_pre; pre$cr0 <- pre$cr0_pre; pre$logcr <- log2(pre$cr0)
  pre$change <- pre$namax1 - pre$na0
  flow$baseline_normal_pre <- sum(stroke & alive6 & normal_pre)
  flow$repeat_pre <- nrow(pre)
  list(data = f[stroke & alive6 & normal & repeated, ], data_pre = pre,
       landmark_normal = f[stroke & alive6 & normal, ],
       full = f, flow = flow, source = source, osmo_items = ex$osmo_items)
}
