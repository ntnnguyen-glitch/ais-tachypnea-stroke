# Read the PhysioNet CSV releases with DuckDB and return one row per index ICU stay.
# Patient-level output is written only to the private directory.

source_tables <- list(
  mimic = c(diagnoses_icd = "hosp/diagnoses_icd", admissions = "hosp/admissions",
            patients = "hosp/patients", icustays = "icu/icustays",
            chart_raw = "icu/chartevents", procedures = "icu/procedureevents"),
  eicu = c(patient = "patient", diagnosis = "diagnosis", nurse = "nurseCharting",
           vp = "vitalPeriodic", vaper = "vitalAperiodic", rc = "respiratoryCare",
           rch = "respiratoryCharting", careplan = "carePlanGeneral", history_raw = "pastHistory",
           apache_raw = "apachePatientResult")
)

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
    varchar <- source == "eicu" || name == "chart_raw"
    DBI::dbExecute(con, sprintf(
      "CREATE TEMP VIEW %s AS SELECT * FROM read_csv('%s', all_varchar = %s, header = true, quote = '\"', escape = '\"', sample_size = 200000)",
      name, gsub("'", "''", path), tolower(as.character(varchar))))
  }
  for (f in c(paste0(source, ".sql"), "features.sql", paste0("history_", source, ".sql")))
    for (stmt in read_statements(file.path(sql_dir, f))) DBI::dbExecute(con, stmt)
  out <- list(
    features = DBI::dbGetQuery(con, "SELECT * FROM features ORDER BY id"),
    history = DBI::dbGetQuery(con, "SELECT * FROM history ORDER BY id"),
    icu_stays = DBI::dbGetQuery(con, "SELECT icu_stays FROM source_count")$icu_stays[1]
  )
  file <- file.path(private_dir, paste0(source, "_extract.rds"))
  saveRDS(out, file)
  Sys.chmod(file, "0600")
  invisible(file)
}
