# Helpers of the fire event (fireApplyPriority).

#' Check the fire parameters at init
#'
#' @param fireApplyPriority `NA` (no fire event) or a number above `applyPriority`.
#' @param applyPriority The apply event's priority.
#' @param fireSource The `source` of the fire rows: one non-empty string.
#' @return `NULL`, invisibly; stops on a bad value. The fire event appends to
#'   the year's `appliedDisturbances`, which the apply event replaces, so it
#'   must run after the apply event.
checkFireParams <- function(fireApplyPriority, applyPriority, fireSource) {
  if (length(fireApplyPriority) != 1L || !(is.numeric(fireApplyPriority) || is.na(fireApplyPriority)))
    stop("disturbanceApply_LandR: fireApplyPriority must be NA or a single number", call. = FALSE)
  if (is.na(fireApplyPriority)) return(invisible(NULL))
  if (fireApplyPriority <= applyPriority)
    stop("disturbanceApply_LandR: fireApplyPriority (", fireApplyPriority, ") must be above ",
         "applyPriority (", applyPriority, "): the fire rows are appended to the year's ",
         "applied rows, which the apply event replaces", call. = FALSE)
  if (length(fireSource) != 1L || !is.character(fireSource) || is.na(fireSource) ||
      !nzchar(fireSource))
    stop("disturbanceApply_LandR: fireSource must be a single non-empty string", call. = FALSE)
  invisible(NULL)
}

#' Planned rows that remove every cohort on the burned cells
#'
#' @param cells Burned cells (pixel indices).
#' @param year The simulation year.
#' @param source The `source` of the rows.
#' @return A planned disturbance table: one whole-pixel row per cell
#'   (`speciesCode`, `ageMin` and `ageMax` `NA`, `severity` 1), `type`
#'   `"wildfire"`.
fireKillRows <- function(cells, year, source) {
  n <- length(cells)
  data.table::data.table(
    year = rep(as.integer(year), n), pixelIndex = as.integer(cells),
    speciesCode = rep(NA_character_, n), ageMin = rep(NA_integer_, n),
    ageMax = rep(NA_integer_, n), severity = rep(1, n), severityBasis = rep("biomass", n),
    type = rep("wildfire", n), source = rep(source, n), stage = rep("planned", n),
    prescription = rep(NA_character_, n))
}

#' Stop if the burn map was not renewed since the last fire event
#'
#' A fire module writes `rstCurrentBurn` in its burn event every year. If that
#' event did not run before the fire event (wrong priority, or a fire module
#' that skips a year), last year's map would be applied again: it would remove
#' the cohorts that regenerated on last year's burns and record the fire twice.
#' The same non-empty set of burned cells in two consecutive fire events is
#' taken as that case.
#'
#' @param cells This year's burned cells (sorted).
#' @param lastCells The burned cells of the previous fire event (`NULL` at the first).
#' @param year The simulation year.
#' @return `NULL`, invisibly; stops in that case.
checkBurnUpdated <- function(cells, lastCells, year) {
  if (length(cells) && identical(cells, lastCells))
    stop("disturbanceApply_LandR: in ", year, " rstCurrentBurn has exactly the burned cells ",
         "of the previous fire event (", length(cells), " cells), so it was likely not ",
         "renewed this year. The fire module's burn event must run every year before ",
         "fireApplyPriority.", call. = FALSE)
  invisible(NULL)
}

#' Write one year's fire rows to disk
#'
#' @param fire This year's applied wildfire rows.
#' @param year The simulation year.
#' @param path Folder to write into (created if needed).
#' @return The file path, invisibly.
flushFireRows <- function(fire, year, path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(path))
    stop("disturbanceApply_LandR: cannot create writePath folder '", path, "'", call. = FALSE)
  f <- file.path(path, sprintf("appliedFire_%d.csv", year))
  data.table::fwrite(fire, f)
  invisible(f)
}
