suppressPackageStartupMessages({
  library(SpaDES.core)
  library(data.table)
})

appliedNames <- names(disturbanceTable::disturbanceTableColumns("applied"))

test_that("planned clearcut on pixels 1:4 in year 1 is applied in year 1", {
  sim <- makeSim(plannedRows(pixelIndex = 1:4))
  end(sim) <- 1
  sim <- spades(sim, debug = FALSE)

  pgv <- terra::values(sim$pixelGroupMap, mat = FALSE)
  expect_equal(pgv[1:4], rep(0, 4))
  expect_equal(pgv[5:8], rep(1, 4))
  expect_equal(pgv[9:16], rep(2, 8))
  cd <- sim$cohortData
  expect_false(any(cd$pixelGroup == 0L))
  expect_equal(cd[pixelGroup == 1L, B], c(6000L, 2000L))
  expect_setequal(cd$pixelGroup, c(1L, 2L))
  ad <- sim$appliedDisturbances
  expect_equal(nrow(ad), 8L)
  expect_true(all(ad$year == 1L))
  expect_equal(sum(ad$removedB), 4 * (6000 + 2000))
  f1 <- file.path(tableDir(sim), "applied_1.csv")
  expect_true(file.exists(f1))
  a1 <- fread(f1)
  expect_equal(nrow(a1), 8L)
  expect_equal(sum(a1$removedB), 4 * (6000 + 2000))
  expect_false(any(sim$disturbanceTable$year <= 1))
  p1 <- fread(file.path(tableDir(sim), "planned_1.csv"))
  expect_equal(nrow(p1), 4L)

  end(sim) <- 2
  sim <- spades(sim, debug = FALSE)
  expect_equal(nrow(sim$appliedDisturbances), 0L)
  expect_equal(nrow(fread(f1)), 8L)
  expect_true(file.exists(file.path(tableDir(sim), "applied_2.csv")))
})

test_that("no planned rows: state unchanged, empty files", {
  ls <- landscape()
  sim <- spades(makeSim(), debug = FALSE)
  expect_equal(sim$cohortData, ls$cohortData)
  expect_identical(terra::values(sim$pixelGroupMap, mat = FALSE),
                   terra::values(ls$pixelGroupMap, mat = FALSE))
  f1 <- file.path(tableDir(sim), "applied_1.csv")
  expect_true(file.exists(f1))
  a1 <- fread(f1)
  expect_equal(nrow(a1), 0L)
  expect_equal(names(a1), appliedNames)
  p1 <- fread(file.path(tableDir(sim), "planned_1.csv"))
  expect_equal(nrow(p1), 0L)
  expect_equal(names(p1), names(disturbanceTable::disturbanceTableColumns("planned")))
  expect_equal(nrow(sim$appliedDisturbances), 0L)
  expect_equal(names(sim$appliedDisturbances), appliedNames)
})

test_that("rows for a future year stay queued", {
  sim <- makeSim(plannedRows(year = 2L, pixelIndex = 9L))
  end(sim) <- 1
  sim <- spades(sim, debug = FALSE)
  expect_equal(nrow(sim$disturbanceTable), 1L)
  expect_equal(sim$disturbanceTable$year, 2L)
  expect_equal(nrow(sim$appliedDisturbances), 0L)
  expect_equal(terra::values(sim$pixelGroupMap, mat = FALSE)[9], 2)

  end(sim) <- 2
  sim <- spades(sim, debug = FALSE)
  expect_equal(nrow(sim$disturbanceTable), 0L)
  ad <- sim$appliedDisturbances
  expect_equal(nrow(ad), 1L)
  expect_equal(ad$year, 2L)
  expect_equal(ad$removedB, 9000)
  expect_equal(terra::values(sim$pixelGroupMap, mat = FALSE)[9], 0)
  expect_equal(nrow(fread(file.path(tableDir(sim), "applied_2.csv"))), 1L)
})

test_that("mass balance file", {
  thin <- plannedRows(pixelIndex = 1:4, speciesCode = "Pinu_con", severity = 0.3,
                      type = "thinning")
  sim <- spades(makeSim(thin, params = list(checkMassBalance = TRUE)), debug = FALSE)
  f1 <- file.path(tableDir(sim), "massBalance_1.csv")
  expect_true(file.exists(f1))
  mb <- fread(f1)
  expect_equal(names(mb), c("year", "removedB_total", "deltaB", "relDiff"))
  expect_equal(mb$year, 1L)
  expect_equal(mb$removedB_total, 4 * 1800)
  expect_equal(mb$deltaB, 4 * 1800)
  expect_lt(mb$relDiff, 1e-9)

  sim2 <- spades(makeSim(thin), debug = FALSE)
  expect_true(file.exists(file.path(tableDir(sim2), "applied_1.csv")))
  expect_length(list.files(tableDir(sim2), pattern = "^massBalance_"), 0L)
})

test_that("defaults", {
  sim <- makeSim()
  expect_equal(P(sim, module = "disturbanceApply_LandR")$applyPriority, 3)
  expect_true(is.na(P(sim, module = "disturbanceApply_LandR")$severityStep))
  expect_equal(P(sim, module = "disturbanceApply_LandR")$minB, 1)
  expect_true(isTRUE(P(sim, module = "disturbanceApply_LandR")$regroup))
  expect_false(P(sim, module = "disturbanceApply_LandR")$checkMassBalance)
  expect_true(is.na(P(sim, module = "disturbanceApply_LandR")$writePath))
})

test_that("writePath, when set, is where the files go", {
  wp <- tempfile("dApplyWrite_")
  sim <- spades(makeSim(params = list(writePath = wp)), debug = FALSE)
  expect_true(file.exists(file.path(wp, "applied_1.csv")))
  expect_true(file.exists(file.path(wp, "planned_2.csv")))
  expect_false(dir.exists(tableDir(sim)))
})

test_that("the apply event runs at applyPriority, default and non-default", {
  sim <- spades(makeSim(), debug = FALSE)
  ev <- completed(sim)[moduleName == "disturbanceApply_LandR" & eventType == "apply"]
  expect_equal(as.numeric(ev$eventTime), c(1, 2))
  expect_equal(ev$eventPriority, c(3, 3))

  sim <- spades(makeSim(params = list(applyPriority = 3.2)), debug = FALSE)
  ev <- completed(sim)[moduleName == "disturbanceApply_LandR" & eventType == "apply"]
  expect_equal(ev$eventPriority, c(3.2, 3.2))
})

test_that("writePath must be a single string or NA", {
  expect_error(spades(makeSim(params = list(writePath = c("a", "b"))), debug = FALSE),
               "writePath must be NA or a single non-empty character string")
})

test_that("a failed write leaves the simList unchanged", {
  blocker <- tempfile("dApplyBlocker_")
  file.create(blocker)
  ls <- landscape()
  sim <- makeSim(plannedRows(pixelIndex = 1:4),
                 params = list(writePath = file.path(blocker, "sub")))
  expect_error(spades(sim, debug = FALSE), "cannot create writePath folder")
  expect_equal(nrow(sim$disturbanceTable), 4L)
  expect_equal(sim$disturbanceTable$pixelIndex, 1:4)
  expect_equal(sim$cohortData, ls$cohortData)
  expect_identical(terra::values(sim$pixelGroupMap, mat = FALSE),
                   terra::values(ls$pixelGroupMap, mat = FALSE))
  expect_equal(nrow(sim$appliedDisturbances), 0L)
})

test_that("a NULL disturbanceTable is taken as an empty planned table", {
  # init: e.g. a planner that creates the table in its own, later, init
  sim <- makeSim()
  sim$disturbanceTable <- NULL
  sim <- sim$.mods$disturbanceApply_LandR$Init(sim)
  expect_equal(sim$disturbanceTable, disturbanceTable::newDisturbanceTable("planned"))

  # apply event
  sim <- makeSim()
  sim$disturbanceTable <- NULL # e.g. a planner that has not run yet
  sim <- spades(sim, debug = FALSE)
  expect_equal(nrow(sim$appliedDisturbances), 0L)
  expect_equal(names(sim$disturbanceTable),
               names(disturbanceTable::disturbanceTableColumns("planned")))
})

test_that("a planner that creates the table in its init can be listed after this module", {
  sim <- spades(makeChainSim(), debug = FALSE)
  a1 <- fread(file.path(tableDir(sim), "applied_1.csv"))
  a2 <- fread(file.path(tableDir(sim), "applied_2.csv"))
  expect_equal(unique(a1$pixelIndex), 9L)
  expect_equal(unique(a2$pixelIndex), 10L)
  expect_equal(terra::values(sim$pixelGroupMap, mat = FALSE)[9:10], c(0, 0))
})

test_that("planned rows for a past year warn and are written to the planned file", {
  sim <- makeChainSim(planPriority = 4) # planner runs after apply: rows come late
  expect_warning(sim <- spades(sim, debug = FALSE),
                 "1 planned row\\(s\\) for past year\\(s\\) 1 \\(source: testPlanner\\)")
  p2 <- fread(file.path(tableDir(sim), "planned_2.csv"))
  expect_equal(p2$year, 1L)
  expect_equal(nrow(fread(file.path(tableDir(sim), "applied_1.csv"))), 0L)
  expect_equal(nrow(fread(file.path(tableDir(sim), "applied_2.csv"))), 0L)
})

test_that("rows whose stage is not 'planned' stop the module, at init and in the apply event", {
  bad <- plannedRows(pixelIndex = 1:3, stage = c("planned", "applied", "applied"))
  expect_error(spades(makeSim(bad), debug = FALSE),
               paste0("disturbanceTable has 2 row\\(s\\) whose stage is not \"planned\".*",
                      "first: year 1, pixelIndex 2, stage \"applied\", source \"test\""))

  # rows added after init (e.g. by a planner) are checked before anything changes
  ls <- landscape()
  sim <- spades(makeSim(end = 1), debug = FALSE)
  sim$disturbanceTable <- plannedRows(year = 2L, pixelIndex = 9L, stage = NA_character_)
  end(sim) <- 2
  expect_error(spades(sim, debug = FALSE),
               "1 row\\(s\\) whose stage is not \"planned\".*stage NA")
  expect_false(file.exists(file.path(tableDir(sim), "planned_2.csv")))
  expect_equal(nrow(sim$disturbanceTable), 1L)
  expect_equal(sim$cohortData, ls$cohortData)
})

test_that("the late-rows warning labels a missing source as <NA>", {
  fn <- makeSim()$.mods$disturbanceApply_LandR$warnLateRows
  expect_warning(fn(plannedRows(year = 1L, source = c("p1", NA)), 2L),
                 "\\(source: <NA>, p1\\)")
})

test_that("loadOrder metadata: init after Biomass_borealDataPrep and Biomass_core", {
  ord <- derivedLoadOrder()
  lab <- paste(ord, collapse = " > ")
  expect_true(match("disturbanceApply_LandR", ord) > match("Biomass_core", ord), label = lab)
  expect_true(match("disturbanceApply_LandR", ord) > match("Biomass_borealDataPrep", ord),
              label = lab)
})

test_that("reqdPkgs pins disturbanceTable by commit with a version floor", {
  pk <- unlist(SpaDES.core::moduleMetadata(module = "disturbanceApply_LandR",
                                           path = moduleParent())$reqdPkgs)
  expect_identical(grep("disturbanceTable", pk, value = TRUE),
                   paste0("AllenLarocque/disturbanceTable@",
                          "a38702bde0351b4797d037264fa85957de2a4647 (>= 0.1.0)"))
})
