sample_hash <- function(d) {
  vars <- read.csv("data/variable_descriptions.csv", stringsAsFactors = FALSE)$variable
  x <- d[vars]
  x$weight <- sprintf("%.10f", x$weight)
  x[] <- lapply(x, function(v) ifelse(is.na(v), "", as.character(v)))
  lines <- do.call(paste, c(x, sep = "|"))
  f <- tempfile()
  on.exit(unlink(f))
  writeBin(charToRaw(paste0(paste(lines, collapse = "\n"), "\n")), f)
  unname(tools::md5sum(f))
}

check_sample <- function(d) {
  expected <- readLines("data/sample.md5", warn = FALSE)[1]
  if (!identical(sample_hash(d), expected)) {
    stop("Analytical data do not match the archived sample. Check the survey release.")
  }
}

reconstruct_sample <- function(raw_file, source_page, return_core = FALSE) {
  acquisition <- data.frame(round = 10, year = 2024, file = raw_file,
    status = "Available", landing = source_page,
    md5 = unname(tools::md5sum(raw_file)))
  source("R/02_audit.R", local = TRUE)
  z <- harmonised[["10"]]
  if (is.null(z)) stop(round_audit$status[1])

  # Track geographical support through the actual sample selection stages.
  geo_stages <- list(Original=rep(TRUE,nrow(z)), Eligible=z$eligible,
    Core_complete=z$eligible & z$complete,
    Analytical=z$eligible & z$complete & !is.na(z$piped) & !is.na(z$clinic))
  geo_flow <- do.call(rbind,lapply(names(geo_stages),function(stage) {
    x <- z[geo_stages[[stage]],,drop=FALSE]
    tab <- as.data.frame(table(region=factor(x$region,levels=as.character(860:869)),
      residence=factor(x$residence,levels=c(1,2)),useNA="ifany"))
    names(tab)[3] <- "n"
    stopifnot(sum(tab$n)==nrow(x))
    data.frame(stage=stage,tab)
  }))
  write.csv(geo_flow,file.path(output_dir,"geography_selection_flow.csv"),row.names=FALSE)
  d <- subset(z, eligible & complete & !is.na(piped) & !is.na(clinic))
  d$employment <- factor(d$employment, levels = c(3, 2, 1, 0),
    labels = c("Full-time paid", "Part-time paid", "No paid job, seeking", "No paid job, not seeking"))
  d$education_group <- cut(d$education, breaks = c(-1, 1, 3, 5, 9),
    labels = c("None or informal", "Primary", "Secondary", "Post-secondary"))
  d$id <- seq_len(nrow(d))
  district <- paste(d$region, d$district, sep = "::")
  d$district_id <- match(district, unique(district))
  district_map <- unique(data.frame(district_id=d$district_id, region=d$region, source_district=d$district))
  write.csv(district_map,file.path(output_dir,'district_id_mapping.csv'),row.names=FALSE)
  core_complete <- z[z$eligible & z$complete,]
  core_complete$retained <- !is.na(core_complete$piped) & !is.na(core_complete$clinic)
  missing_profile <- do.call(rbind,lapply(split(core_complete,core_complete$retained),function(x) {
    data.frame(retained=x$retained[1], n=nrow(x), weight=sum(x$weight),
      age=weighted.mean(x$age,x$weight), urban=weighted.mean(x$residence==1,x$weight),
      full_time=weighted.mean(x$employment==3,x$weight), part_time=weighted.mean(x$employment==2,x$weight),
      seeking=weighted.mean(x$employment==1,x$weight), not_seeking=weighted.mean(x$employment==0,x$weight),
      frequent_breadth=weighted.mean(rowSums(x[,c('food','water','medical','fuel')]>=3),x$weight))
  }))
  write.csv(missing_profile,file.path(output_dir,'missingness_core_complete_profile.csv'),row.names=FALSE)
  stopifnot(nrow(d) == 1079, !anyNA(d$district), length(unique(d$district_id)) == 74)
  vars <- read.csv("data/variable_descriptions.csv", stringsAsFactors = FALSE)$variable
  d <- d[vars]
  check_sample(d)
  if (return_core) {
    raw <- read_raw(raw_file)
    stopifnot('RESPNO' %in% names(raw), nrow(raw)==nrow(z))
    return(list(retained=d,core=core_complete,original_design=data.frame(
      respondent=as.character(raw$RESPNO), region=z$region, residence=z$residence,
      retained=geo_stages$Analytical)))
  }
  d
}

restore_data <- function(path, download = TRUE) {
  dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
  options(timeout = max(300, getOption("timeout")))
  source("R/01_acquire.R", local = TRUE)
  sav <- "data/raw/R10.sav"
  csv <- "data/raw/R10.csv"
  attempts <- data.frame(file = character(), route = character(), status = character())

  try_release <- function(file, url = NULL) {
    route <- if (is.null(url)) "Local file" else "Official download"
    result <- tryCatch({
      if (!is.null(url)) fetch(url, file)
      if (!valid_file(file)) stop("File missing or invalid.")
      if (grepl("[.]sav$", file) && !requireNamespace("haven", quietly = TRUE)) {
        if (install_missing) install.packages("haven", repos = "https://cloud.r-project.org")
        if (!requireNamespace("haven", quietly = TRUE)) stop("Install haven to read the SAV release.")
      }
      # Audit the release and verify the reconstructed records before caching.
      d <- reconstruct_sample(file, source_page)
      write.csv(d, path, row.names = FALSE, na = "")
      check_sample(read.csv(path, stringsAsFactors = FALSE, check.names = FALSE))
      "Verified"
    }, error = function(e) {
      if (file.exists(path)) unlink(path)
      conditionMessage(e)
    })
    attempts <<- rbind(attempts, data.frame(file = file, route = route, status = result))
    write.csv(attempts, file.path(output_dir, "acquisition.csv"), row.names = FALSE)
    identical(result, "Verified")
  }

  if (file.exists(sav) && try_release(sav)) return(invisible(path))
  if (file.exists(csv) && try_release(csv)) return(invisible(path))
  if (download && try_release(sav, source_url)) return(invisible(path))
  if (download && try_release(csv, source_csv)) return(invisible(path))

  stop("Could not reconstruct the verified analytical sample. See acquisition.csv and round_audit.csv in diagnostics. Download the official SAV or CSV from ", source_page,
    " and save it as data/raw/R10.sav or data/raw/R10.csv, then rerun main.R.")
}
