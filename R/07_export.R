# Aggregate outputs only (no patient-level rows).
export_descriptions <- function(res, dir) {
  for (s in names(res$baseline))
    utils::write.csv(res$baseline[[s]], file.path(dir, paste0("table1_", s, ".csv")), row.names = FALSE)
  sub <- do.call(rbind, lapply(names(res$describe), function(s) res$describe[[s]]$subgroups))
  utils::write.csv(sub, file.path(dir, "subgroups.csv"), row.names = FALSE)
  tst <- do.call(rbind, lapply(names(res$describe), function(s) cbind(source = s, res$describe[[s]]$testing)))
  utils::write.csv(tst, file.path(dir, "testing.csv"), row.names = FALSE)
  jsonlite::write_json(list(flows = res$flows, describe = lapply(res$describe, function(z) z[c("n", "events", "sites", "evalue", "missing", "separated")])),
                       file.path(dir, "summary.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
}
