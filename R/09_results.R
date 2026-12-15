if (use_packages) {
  checks <- do.call(rbind, lapply(c("primary", "sensitivity", "age_gender", "reduced"), function(tag) {
    read.csv(file.path(output_dir, paste0(tag, "_package_check.csv")))
  }))
  write.csv(checks, file.path(output_dir, "diagnostics", "package_check_summary.csv"), row.names = FALSE)
  if (!all(checks$passed)) {
    status <- "Completed; package verification unresolved."
    message("See diagnostics/package_check_summary.csv for package checks.")
  }
}
if (save_lockfile) renv::snapshot(project = getwd(), packages = required_packages,
  lockfile = file.path(output_dir, "diagnostics", "renv.lock"),
  repos = c(CRAN = "https://cloud.r-project.org"), prompt = FALSE)
if (show_details) {
  for (f in list.files(output_dir, pattern = "[.]csv$", full.names = TRUE)) {
    cat("\n", basename(f), "\n")
    x <- read.csv(f, check.names = FALSE)
    print(x, row.names = FALSE, max = max(1000L, nrow(x)*ncol(x)))
  }
}

if (use_packages && any(nzchar(figure_status$error))) {
  status <- paste0(status, " Figure errors: see diagnostics/figure_status.csv.")
  message("Check diagnostics/figure_status.csv for unsuccessful plots.")
}
