#' Mass balance of one apply step
#'
#' Compares the biomass recorded as removed in the applied rows with the change
#' in pixel-level biomass over the pixels that were hit.
#'
#' @param cdBefore,pgmBefore `cohortData` and `pixelGroupMap` before the apply step.
#' @param cdAfter,pgmAfter `cohortData` and `pixelGroupMap` after it.
#' @param applied The applied rows of the step.
#' @param year The simulation year.
#' @return A one-row `data.table` with `year`, `removedB_total` (sum of
#'   `applied$removedB`), `deltaB` (pixel-level B before minus after, summed
#'   over the applied pixels) and `relDiff` (`|deltaB - removedB_total| /
#'   removedB_total`, or `|deltaB|` when `removedB_total` is 0).
massBalance <- function(cdBefore, pgmBefore, cdAfter, pgmAfter, applied, year) {
  removed <- sum(applied$removedB)
  pix <- unique(applied$pixelIndex)
  deltaB <- if (length(pix)) {
    pixelB(cdBefore, pgmBefore, pix) - pixelB(cdAfter, pgmAfter, pix)
  } else 0
  relDiff <- if (removed > 0) abs(deltaB - removed) / removed else abs(deltaB)
  data.table::data.table(year = as.integer(year), removedB_total = removed,
                         deltaB = deltaB, relDiff = relDiff)
}

# Total biomass of the pixels `pix`: each pixel carries the summed cohort B of
# its pixel group (0 for cells without a pixel group).
pixelB <- function(cohortData, pixelGroupMap, pix) {
  pg <- terra::values(pixelGroupMap, mat = FALSE)[pix]
  bByPG <- cohortData[, list(B = sum(as.numeric(B))), by = "pixelGroup"]
  b <- bByPG$B[match(pg, bByPG$pixelGroup)]
  sum(b, na.rm = TRUE)
}
