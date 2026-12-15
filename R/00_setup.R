if (!file.exists("Material_Deprivation.Rproj")) stop("Open Material_Deprivation.Rproj first.")
set.seed(seed)
dir.create("outputs", showWarnings = FALSE)
output_dir <- tempfile(paste0("run_", format(Sys.time(), "%Y%m%d_%H%M%S"), "_"), tmpdir = "outputs")
dir.create(output_dir)
output_dir <- normalizePath(output_dir, winslash = "/")
for (folder in c("tables", "figures", "descriptive", "models", "sensitivity", "orderings", "diagnostics")) {
  dir.create(file.path(output_dir, folder))
}
writeLines(c(paste("Seed:", seed), paste("RNG:", paste(RNGkind(), collapse = ", "))),
           file.path(output_dir, "diagnostics", "random_seed.txt"))
DISTRICT_MODEL_INFERENCE <- TRUE
con <- NULL
finish_run <- function(status) {
  if (!is.null(con) && DBI::dbIsValid(con)) DBI::dbDisconnect(con, shutdown = TRUE)
  writeLines(status, file.path(output_dir, "run_status.txt"))
  writeLines(capture.output(sessionInfo()), file.path(output_dir, "session_info.txt"))
  files <- list.files(output_dir, full.names = TRUE)
  for (f in files[!dir.exists(files)]) {
    name <- basename(f)
    folder <- if (grepl("^joint_", name)) "orderings" else if (grepl("^(age_gender_|sensitivity_|supp_threshold_|reduced_)", name)) "sensitivity" else if (grepl("^primary_", name)) "models" else if (grepl("^(table[12]_|sample_|variable_|data_overview|missing_values)", name)) "descriptive" else "diagnostics"
    if (!file.rename(f, file.path(output_dir, folder, name))) warning("Cannot move ", name)
  }
  message("Output: ", output_dir)
}
# Match SQL results to the original row order and check numerical agreement.
check_query <- function(query, reference, keys, name) {
  key <- function(x) do.call(paste, c(lapply(x[keys], as.character), sep = "\r"))
  idx <- match(key(reference), key(query))
  stopifnot(nrow(query) == nrow(reference), !anyNA(idx), !anyDuplicated(key(query)))
  query <- query[idx, names(reference), drop = FALSE]
  errors <- numeric()
  for (k in names(reference)) {
    if (is.numeric(reference[[k]])) {
      query[[k]] <- as.numeric(query[[k]])
      errors[k] <- max(abs(query[[k]] - reference[[k]]), na.rm = TRUE)
      stopifnot(isTRUE(all.equal(query[[k]], as.numeric(reference[[k]]), tolerance = 1e-9)))
    } else {
      stopifnot(identical(as.character(query[[k]]), as.character(reference[[k]])))
      if (is.factor(reference[[k]])) query[[k]] <- factor(query[[k]], levels = levels(reference[[k]]))
    }
  }
  write.csv(data.frame(variable = names(errors), max_difference = unname(errors)),
            file.path(output_dir, paste0("sql_check_", name, ".csv")), row.names = FALSE)
  query
}
