#' Index harpSpatial SQLite files in a directory tree
#'
#' Expects files organised as
#' <continous/manual>/<YYYYMM>/<domain>/<range>/<run>/<param>_<run>_<domain>_harpSpatial.sqlite
#'
#' @param root Top directory of the verification tree.
#' @return A data frame with one row per file.
#' @export
index_spatial_sqlite <- function(root) {
  files <- list.files(root, pattern = "\\.sqlite$", recursive = TRUE)
  parts <- strsplit(files, "/", fixed = TRUE)
  ok    <- lengths(parts) == 6
  if (any(!ok)) {
    warning(sum(!ok), " sqlite file(s) outside the expected folder structure ignored.")
  }
  parts <- do.call(rbind, parts[ok])
  if (is.null(parts)) {
    return(data.frame(type = character(), month = character(), domain = character(),
		      range = character(), run = character(), param = character(),
		      path = character()))
  }
  data.frame(
    type   = parts[, 1],
    month  = parts[, 2],
    domain = parts[, 3],
    range  = parts[, 4],
    run    = parts[, 5],
    param  = sub("_.*$", "", parts[, 6]),
    path   = file.path(root, files[ok]),
    stringsAsFactors = FALSE
  )
}

#' Read one score table from several harpSpatial SQLite files
#'
#' @param paths Paths to SQLite files.
#' @param table Name of the score table, e.g. "basic" or "fuzzy".
#' @return A tibble with the rows of all files bound together.
#' @export
read_spatial_sqlite <- function(paths, table) {
  res <- lapply(paths, function(p) {
    con <- DBI::dbConnect(RSQLite::SQLite(), p, flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(con))
    if (!DBI::dbExistsTable(con, table)) return(NULL)
    DBI::dbReadTable(con, table)
  })
  dplyr::bind_rows(res)
}
