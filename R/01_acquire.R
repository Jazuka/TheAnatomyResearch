sources <- read.csv("config/sources.csv", stringsAsFactors = FALSE)
source_url <- sources$url[sources$round == 10]
source_page <- sources$landing[sources$round == 10]
source_csv <- sub("[.]sav$", ".csv", source_url)

valid_file <- function(path) {
  if (!file.exists(path) || is.na(file.info(path)$size) || file.info(path)$size < 1000) return(FALSE)
  if (grepl("[.]sav$", path, ignore.case = TRUE)) {
    con <- file(path, "rb")
    on.exit(close(con))
    h <- readBin(con, "raw", n = 4L)
    return(identical(h, charToRaw("$FL2")) || identical(h, charToRaw("$FL3")))
  }
  line <- tryCatch(readLines(path, n = 1L, warn = FALSE), error = function(e) "")
  length(line) == 1L && grepl(",", line, fixed = TRUE) &&
    !grepl("<html|<!doctype", line, ignore.case = TRUE)
}

fetch <- function(url, path) {
  tmp <- tempfile(tmpdir = dirname(path), fileext = paste0(".", tools::file_ext(path)))
  on.exit(unlink(tmp))
  status <- download.file(url, tmp, mode = "wb", method = "libcurl", quiet = TRUE)
  if (status != 0 || !valid_file(tmp)) stop("Download is not a recognised survey file.")
  if (!file.copy(tmp, path, overwrite = TRUE)) stop("Cannot save survey file.")
  invisible(path)
}
