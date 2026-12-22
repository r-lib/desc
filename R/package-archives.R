is_package_archive <- function(file) {
  (is_zip_file(file) || is_tar_gz_file(file)) &&
    is_valid_package_file_name(file)
}

is_zip_file <- function(file) {
  buf <- readBin(file, what = "raw", n = 4)
  length(buf) == 4 &&
    buf[1] == 0x50 &&
    buf[2] == 0x4b &&
    (buf[3] == 0x03 || buf[3] == 0x05 || buf[5] == 0x07) &&
    (buf[4] == 0x04 || buf[4] == 0x06 || buf[4] == 0x08)
}

is_gz_file <- function(file) {
  buf <- readBin(file, what = "raw", n = 3)
  length(buf) == 3 &&
    buf[1] == 0x1f &&
    buf[2] == 0x8b &&
    buf[3] == 0x08
}

is_tar_gz_file <- function(file) {
  if (!is_gz_file(file)) {
    return(FALSE)
  }
  con <- gzfile(file, open = "rb")
  on.exit(close(con))
  buf <- readBin(con, what = "raw", n = 262)
  length(buf) == 262 &&
    buf[258] == 0x75 &&
    buf[259] == 0x73 &&
    buf[260] == 0x74 &&
    buf[261] == 0x61 &&
    buf[262] == 0x72
}

is_valid_package_file_name <- function(filename) {
  grepl(valid_package_archive_name, basename(filename))
}

#' @importFrom utils untar unzip

find_description_entry <- function(entries) {
  normalized <- sub("^\\./", "", entries)
  matches <- entries[
    grepl("^[^/\\\\]+/DESCRIPTION$", normalized) &
      !grepl("^\\.\\.?/", normalized)
  ]
  matches <- unique(matches)
  if (length(matches) == 1) {
    matches
  } else {
    NULL
  }
}

con_unzip <- function(archive, pkgname) {
  filename <- if (is.null(pkgname)) {
    find_description_entry(unzip(archive, list = TRUE)$Name)
  } else {
    paste0(pkgname, "/", "DESCRIPTION")
  }
  if (is.null(filename)) {
    return(NULL)
  }
  con <- unz(archive, filename)
  on.exit(close(con), add = TRUE)
  tmp <- tempfile()
  writeLines(readLines(con), tmp)
  tmp
}

con_untar <- function(archive, pkgname) {
  filename <- if (is.null(pkgname)) {
    con_list <- gzfile(archive, open = "rb")
    entries <- tryCatch(
      suppressWarnings(untar(con_list, list = TRUE)),
      finally = close(con_list)
    )
    find_description_entry(entries)
  } else {
    paste0(pkgname, "/", "DESCRIPTION")
  }
  if (is.null(filename)) {
    return(NULL)
  }
  tmp <- tempfile()
  con <- gzfile(archive, open = "rb")
  on.exit(close(con), add = TRUE)
  suppressWarnings(
    untar(con, files = filename, exdir = tmp)
  )
  file.path(tmp, filename)
}

get_description_from_package <- function(file) {
  package_name <- if (is_valid_package_file_name(file)) {
    sub("_.*$", "", basename(file))
  } else {
    NULL
  }

  uncompress <- if (is_zip_file(file)) con_unzip else con_untar
  desc <- uncompress(file, package_name)

  if (is.null(desc) || !file.exists(desc)) {
    stop("Cannot extract DESCRIPTION from ", sQuote(file))
  }

  desc
}
