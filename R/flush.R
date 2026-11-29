#' Write one year's planned and applied disturbance rows to disk
#'
#' Writes `planned_<year>.csv` and `applied_<year>.csv` in `path`, creating the
#' folder if needed. Empty tables are written too (a header row only).
#'
#' @param planned The planned rows removed from the disturbance table this year.
#' @param applied This year's applied rows.
#' @param year The simulation year (integer).
#' @param path Folder to write into.
#' @return The two file paths, invisibly. Stops if the folder cannot be created.
flushDisturbanceRows <- function(planned, applied, year, path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(path))
    stop("disturbanceApply_LandR: cannot create writePath folder '", path, "'",
         call. = FALSE)
  files <- file.path(path, sprintf(c("planned_%d.csv", "applied_%d.csv"), year))
  data.table::fwrite(planned, files[1L])
  data.table::fwrite(applied, files[2L])
  invisible(files)
}

#' The folder for the yearly files
#'
#' @param writePath The `writePath` parameter: `NA` or a single character string.
#' @param outputPath `outputPath(sim)`.
#' @return `writePath`, or `file.path(outputPath, "disturbanceTable")` when it is `NA`.
writePathOrDefault <- function(writePath, outputPath) {
  if (length(writePath) != 1L || !(is.character(writePath) || is.na(writePath)) ||
      identical(writePath, ""))
    stop("disturbanceApply_LandR: writePath must be NA or a single non-empty ",
         "character string", call. = FALSE)
  if (is.na(writePath)) file.path(outputPath, "disturbanceTable") else writePath
}

#' Warn about planned rows for years already past
#'
#' Rows with `year < currentYear` were planned for a year whose apply event has
#' already run (for example by a planner scheduled after this module), so they
#' are never applied. They are written to `planned_<year>.csv` of the current year.
#'
#' @param planned The planned rows removed from the disturbance table this year.
#' @param year The current simulation year.
#' @return `NULL`, invisibly; warns if there are such rows.
warnLateRows <- function(planned, year) {
  late <- planned$year < year
  if (any(late)) {
    warning("disturbanceApply_LandR: ", sum(late), " planned row(s) for past year(s) ",
            paste(sort(unique(planned$year[late])), collapse = ", "),
            " (source: ", sourceLabels(planned$source[late]),
            ") were never applied; they are written to planned_", year,
            ".csv and dropped. Planner events must run before the apply event ",
            "(lower priority than applyPriority) in the year they plan for.",
            call. = FALSE)
  }
  invisible(NULL)
}

#' The distinct `source` values of some rows, for a message
#'
#' @param source A character vector of `source` values.
#' @return One string: the sorted distinct values separated by ", ", with a
#'   missing value shown as `<NA>` (listed first).
sourceLabels <- function(source) {
  src <- unique(as.character(source))
  paste(c(if (anyNA(src)) "<NA>", sort(src[!is.na(src)])), collapse = ", ")
}

#' Stop unless every row of the disturbance table has stage "planned"
#'
#' The table this module reads holds planned rows only. A row with another stage
#' (e.g. "applied", or NA) would otherwise be archived in the planned file and
#' dropped without being applied, so it stops the module before anything is
#' written or changed.
#'
#' @param dt The disturbance table (`NULL` or zero rows pass).
#' @return `NULL`, invisibly; stops with the number of such rows and the first.
checkPlannedStage <- function(dt) {
  if (is.null(dt) || !nrow(dt)) return(invisible(NULL))
  if (is.null(dt$stage))
    stop("disturbanceApply_LandR: disturbanceTable has no stage column", call. = FALSE)
  bad <- which(is.na(dt$stage) | dt$stage != "planned")
  if (length(bad)) {
    q <- function(x) if (is.na(x)) "NA" else paste0('"', x, '"')
    i <- bad[1L]
    stop("disturbanceApply_LandR: disturbanceTable has ", length(bad), " row(s) whose ",
         'stage is not "planned"; this module applies planned rows only (first: year ',
         dt$year[i], ", pixelIndex ", dt$pixelIndex[i], ", stage ", q(dt$stage[i]),
         ", source ", q(dt$source[i]), ")", call. = FALSE)
  }
  invisible(NULL)
}
