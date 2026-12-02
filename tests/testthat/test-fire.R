# The fire event (fireApplyPriority): burned cells become applied wildfire
# rows and lose all their cohorts in the same year.

test_that("by default there is no fire event and rstCurrentBurn is ignored", {
  sim <- SpaDES.core::spades(makeFireSim(), debug = FALSE)
  done <- SpaDES.core::completed(sim)
  expect_false("applyFire" %in% done$eventType)
  ls <- landscape()
  expect_identical(cellCohorts(sim$cohortData, sim$pixelGroupMap),
                   cellCohorts(ls$cohortData, ls$pixelGroupMap))
  expect_false(any(grepl("Fire", list.files(tableDir(sim)))))
  expect_identical(nrow(sim$appliedDisturbances), 0L)
})

test_that("burned cells are recorded and their cohorts removed in the fire year", {
  for (other in c(NA, 0)) {  # fireSense (1/NA) and scfm (1/0) burn maps
    sim <- makeFireSim(params = list(fireApplyPriority = 5.05, fireSource = "testFire",
                                     checkMassBalance = TRUE),
                       fireParams = list(otherValue = other),
                       disturbanceTable = plannedRows(pixelIndex = 1L), end = 1)
    sim <- SpaDES.core::spades(sim, debug = FALSE)
    done <- SpaDES.core::completed(sim)
    expect_equal(done[eventType == "applyFire"]$eventPriority, 5.05)
    pg <- terra::values(sim$pixelGroupMap, mat = FALSE)
    # the clearcut (pixel 1) and the burned cells have no cohorts left
    expect_identical(pg[c(1L, 2L, 3L, 10L)], rep(0L, 4L))
    # unburned cells are unchanged
    ls <- landscape()
    keep <- setdiff(1:16, c(1L, 2L, 3L, 10L))
    after <- cellCohorts(sim$cohortData, sim$pixelGroupMap)
    before <- cellCohorts(ls$cohortData, ls$pixelGroupMap)
    expect_identical(after[pixelIndex %in% keep], before[pixelIndex %in% keep])
    # the fire rows: one per cohort burned, severity 1, removedB = the cohort's B
    f <- data.table::fread(file.path(tableDir(sim), "appliedFire_1.csv"))
    expect_identical(f$pixelIndex, c(2L, 2L, 3L, 3L, 10L))
    expect_equal(f$removedB, c(2000, 6000, 2000, 6000, 9000))
    expect_true(all(f$type == "wildfire" & f$source == "testFire" & f$severity == 1 &
                      f$stage == "applied" & f$year == 1L))
    # appliedDisturbances holds the year's clearcut rows, then the fire rows
    a <- sim$appliedDisturbances
    expect_identical(a$type, c("clearcut", "clearcut", rep("wildfire", 5L)))
    expect_identical(a$pixelIndex, c(1L, 1L, 2L, 2L, 3L, 3L, 10L))
    # the harvest's files are unchanged: the fire rows are in their own file
    h <- data.table::fread(file.path(tableDir(sim), "applied_1.csv"))
    expect_identical(unique(h$type), "clearcut")
    mb <- data.table::fread(file.path(tableDir(sim), "massBalanceFire_1.csv"))
    expect_equal(mb$removedB_total, 25000)
    expect_equal(mb$deltaB, 25000)
    expect_equal(mb$relDiff, 0)
  }
})

test_that("a year without fire changes nothing and writes an empty file", {
  sim <- makeFireSim(params = list(fireApplyPriority = 5.05),
                     fireParams = list(burnYears = 1, burnCells = c(2L, 3L, 10L)), end = 2)
  sim <- SpaDES.core::spades(sim, debug = FALSE)
  # year 2: the map is all NA
  expect_true(all(is.na(terra::values(sim$rstCurrentBurn, mat = FALSE))))
  f2 <- data.table::fread(file.path(tableDir(sim), "appliedFire_2.csv"))
  expect_identical(nrow(f2), 0L)
  expect_identical(nrow(sim$appliedDisturbances), 0L)
  expect_identical(terra::values(sim$pixelGroupMap, mat = FALSE)[c(2L, 3L, 10L)], rep(0L, 3L))
})

test_that("no rstCurrentBurn at all is a year without fire", {
  sim <- makeSim(params = list(fireApplyPriority = 5.05), end = 1)
  sim <- SpaDES.core::spades(sim, debug = FALSE)
  f <- data.table::fread(file.path(tableDir(sim), "appliedFire_1.csv"))
  expect_identical(nrow(f), 0L)
  ls <- landscape()
  expect_identical(cellCohorts(sim$cohortData, sim$pixelGroupMap),
                   cellCohorts(ls$cohortData, ls$pixelGroupMap))
})

test_that("a burned cell without cohorts gives one row with removedB 0", {
  ls <- landscape()
  pgm <- ls$pixelGroupMap
  pgm[4] <- 0L
  sim <- makeFireSim(params = list(fireApplyPriority = 5.05),
                     fireParams = list(burnCells = 4L), end = 1)
  sim$pixelGroupMap <- pgm
  sim <- SpaDES.core::spades(sim, debug = FALSE)
  f <- data.table::fread(file.path(tableDir(sim), "appliedFire_1.csv"))
  expect_identical(f$pixelIndex, 4L)
  expect_equal(f$removedB, 0)
  expect_true(is.na(f$speciesCode))
})

test_that("a burn map not renewed since the last fire event stops the run", {
  sim <- makeFireSim(params = list(fireApplyPriority = 5.05),
                     fireParams = list(burnYears = 1:2, renew = FALSE), end = 2)
  expect_error(SpaDES.core::spades(sim, debug = FALSE), "likely not renewed")
})

test_that("fireApplyPriority must be above applyPriority, fireSource a string", {
  run <- function(...) SpaDES.core::spades(makeFireSim(params = list(...), end = 1),
                                          debug = FALSE)
  expect_error(run(fireApplyPriority = 3), "must be above")
  expect_error(run(fireApplyPriority = 2), "must be above")
  expect_error(run(fireApplyPriority = 5, fireSource = ""), "fireSource")
})
