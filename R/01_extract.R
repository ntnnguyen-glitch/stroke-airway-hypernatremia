# Read the PhysioNet CSV releases with DuckDB and return one row per index ICU stay.
# Patient-level output is written only to the private directory.

source_tables <- list(
  mimic = c(diagnoses_icd = "hosp/diagnoses_icd", admissions = "hosp/admissions",
            patients = "hosp/patients", icustays = "icu/icustays", chart_raw = "icu/chartevents",
            procedures = "icu/procedureevents", labraw = "hosp/labevents",
            inputevents = "icu/inputevents", d_items = "icu/d_items"),
  eicu = c(patient = "patient", diagnosis = "diagnosis", nurse = "nurseCharting",
           vp = "vitalPeriodic", vaper = "vitalAperiodic", rc = "respiratoryCare",
           rch = "respiratoryCharting", plan = "carePlanGeneral", therapy = "treatment",
           past = "pastHistory", labraw = "lab", aps = "apacheApsVar",
           med = "medication", inf = "infusionDrug")
)
varchar_tables <- c("chart_raw", "labraw", "inputevents")

read_statements <- function(file) {
  txt <- readLines(file, warn = FALSE)
  txt <- txt[!grepl("^\\s*--", txt)]
  parts <- trimws(strsplit(paste(txt, collapse = "\n"), ";\\s*(\n|$)")[[1]])
  parts[nchar(parts) > 0]
}

extract_source <- function(source, root, sql_dir, private_dir, threads = 6) {
  dir.create(private_dir, showWarnings = FALSE, recursive = TRUE, mode = "0700")
  db <- file.path(private_dir, paste0(source, ".duckdb"))
  if (file.exists(db)) file.remove(db)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db)
  on.exit({ DBI::dbDisconnect(con, shutdown = TRUE); unlink(c(db, paste0(db, ".wal"))) }, add = TRUE)
  DBI::dbExecute(con, sprintf("SET threads = %d", threads))
  DBI::dbExecute(con, "SET memory_limit = '6GB'")
  DBI::dbExecute(con, sprintf("SET temp_directory = '%s'", gsub("'", "''", private_dir)))
  tabs <- source_tables[[source]]
  for (name in names(tabs)) {
    path <- normalizePath(file.path(root, paste0(tabs[[name]], ".csv.gz")), mustWork = TRUE)
    varchar <- source == "eicu" || name %in% varchar_tables
    DBI::dbExecute(con, sprintf(paste0(
      "CREATE TEMP VIEW %s AS SELECT * FROM read_csv('%s', all_varchar = %s, header = true, ",
      "delim = ',', quote = '\"', escape = '\"', sample_size = 20000)"),
      name, gsub("'", "''", path), tolower(as.character(varchar))))
  }
  files <- c(paste0(source, ".sql"), "features.sql", paste0("labs_", source, ".sql"),
             "labs_common.sql", paste0("osmo_", source, ".sql"), "extra_common.sql",
             paste0("trach_", source, ".sql"), paste0("final_", source, ".sql"))
  for (f in files) for (stmt in read_statements(file.path(sql_dir, f))) DBI::dbExecute(con, stmt)
  out <- list(
    analytic = DBI::dbGetQuery(con, "SELECT * FROM analytic ORDER BY id"),
    icu_stays = DBI::dbGetQuery(con, "SELECT icu_stays FROM source_count")$icu_stays[1],
    osmo_items = if (source == "mimic") DBI::dbGetQuery(con, "SELECT * FROM osmo_items ORDER BY itemid") else NULL
  )
  file <- file.path(private_dir, paste0(source, "_extract.rds"))
  saveRDS(out, file)
  Sys.chmod(file, "0600")
  invisible(file)
}
