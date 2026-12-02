# A 4 x 4 landscape (the same as disturbanceTable's test helper):
# pixelGroup 1 on pixels 1-8 (Pinu_con age 60 B 6000, Pice_gla age 30 B 2000),
# pixelGroup 2 on pixels 9-16 (Pinu_con age 100 B 9000). B is integer, as in
# LandR's cohortData.
landscape <- function() {
  pixelGroupMap <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 400,
                               ymin = 0, ymax = 400, vals = rep(1:2, each = 8L),
                               names = "pixelGroup")
  cohortData <- data.table::data.table(
    pixelGroup = c(1L, 1L, 2L),
    ecoregionGroup = factor(rep("1_01", 3L)),
    speciesCode = c("Pinu_con", "Pice_gla", "Pinu_con"),
    age = c(60L, 30L, 100L),
    B = c(6000L, 2000L, 9000L)
  )
  list(pixelGroupMap = pixelGroupMap, cohortData = cohortData)
}

# Planned disturbance rows; any column can be overridden through `...`.
plannedRows <- function(...) {
  dt <- data.table::data.table(year = 1L, pixelIndex = 1L, speciesCode = NA_character_,
    ageMin = NA_integer_, ageMax = NA_integer_, severity = 1, severityBasis = "biomass",
    type = "clearcut", source = "test", stage = "planned", prescription = NA_character_)
  args <- list(...)
  if (length(args)) {
    n <- max(lengths(args), nrow(dt))
    dt <- dt[rep(1L, n)]
    dt[, names(args) := args]
  }
  dt
}

# The folder holding this module repo (the module folder name is the module name).
moduleParent <- function() {
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)
  stopifnot(file.exists(file.path(root, "disturbanceApply_LandR.R")))
  dirname(root)
}

# simInit() of the module on the landscape. `disturbanceTable = NULL` leaves
# the module's default (an empty planned table).
makeSim <- function(disturbanceTable = NULL, params = list(), end = 2) {
  ls <- landscape()
  objs <- list(cohortData = ls$cohortData, pixelGroupMap = ls$pixelGroupMap)
  if (!is.null(disturbanceTable)) objs$disturbanceTable <- disturbanceTable
  outDir <- tempfile("dApply_")
  dir.create(outDir)
  SpaDES.core::simInit(
    times = list(start = 1, end = end),
    modules = "disturbanceApply_LandR",
    params = list(disturbanceApply_LandR = params,
                  .globals = list(verbose = FALSE)),
    paths = list(modulePath = moduleParent(), outputPath = outDir),
    objects = objs
  )
}

tableDir <- function(sim) file.path(SpaDES.core::outputPath(sim), "disturbanceTable")

# A throwaway planner module for chain tests: it reads and creates
# `disturbanceTable` (so SpaDES keeps the listed init order), creates it in its
# own init (no .inputObjects) and, each year at priority `planPriority`,
# appends a clearcut row for the current year on pixel 8 + year.
writePlannerModule <- function(dir) {
  mdir <- file.path(dir, "testPlanner")
  dir.create(mdir, recursive = TRUE, showWarnings = FALSE)
  writeLines(c(
    'defineModule(sim, list(',
    '  name = "testPlanner", description = "test planner", keywords = "test",',
    '  authors = person("A", "B", role = "aut"), childModules = character(0),',
    '  version = list(testPlanner = "0.0.1"), timeframe = as.POSIXlt(c(NA, NA)),',
    '  timeunit = "year", citation = list(), documentation = list(),',
    '  reqdPkgs = list("data.table"),',
    '  parameters = bindrows(',
    '    defineParameter("planPriority", "numeric", 2.5, NA, NA, "priority")),',
    '  inputObjects = bindrows(',
    '    expectsInput("disturbanceTable", "data.table", desc = "planned rows")),',
    '  outputObjects = bindrows(',
    '    createsOutput("disturbanceTable", "data.table", desc = "planned rows"))',
    '))',
    'doEvent.testPlanner <- function(sim, eventTime, eventType) {',
    '  switch(eventType,',
    '    init = {',
    '      sim$disturbanceTable <- disturbanceTable::newDisturbanceTable("planned")',
    '      sim <- scheduleEvent(sim, start(sim), "testPlanner", "plan", P(sim)$planPriority)',
    '    },',
    '    plan = {',
    '      row <- data.table::data.table(year = as.integer(time(sim)),',
    '        pixelIndex = 8L + as.integer(time(sim)), speciesCode = NA_character_,',
    '        ageMin = NA_integer_, ageMax = NA_integer_, severity = 1,',
    '        severityBasis = "biomass", type = "clearcut", source = "testPlanner",',
    '        stage = "planned", prescription = NA_character_)',
    '      sim$disturbanceTable <- data.table::rbindlist(list(sim$disturbanceTable, row))',
    '      sim <- scheduleEvent(sim, time(sim) + 1, "testPlanner", "plan", P(sim)$planPriority)',
    '    })',
    '  invisible(sim)',
    '}'
  ), file.path(mdir, "testPlanner.R"))
  invisible(mdir)
}

# simInit() of this module (listed first) and the test planner.
makeChainSim <- function(planPriority = 2.5, end = 2) {
  mp <- tempfile("dApplyMods_")
  dir.create(mp)
  file.symlink(dirname(normalizePath(file.path(moduleParent(), "disturbanceApply_LandR",
                                               "disturbanceApply_LandR.R"))),
               file.path(mp, "disturbanceApply_LandR"))
  writePlannerModule(mp)
  ls <- landscape()
  outDir <- tempfile("dApply_")
  dir.create(outDir)
  SpaDES.core::simInit(
    times = list(start = 1, end = end),
    modules = list("disturbanceApply_LandR", "testPlanner"),
    params = list(testPlanner = list(planPriority = planPriority),
                  .globals = list(verbose = FALSE)),
    paths = list(modulePath = mp, outputPath = outDir),
    objects = list(cohortData = ls$cohortData, pixelGroupMap = ls$pixelGroupMap)
  )
}

# Stub modules standing in for Biomass_borealDataPrep (creates cohortData and
# pixelGroupMap) and Biomass_core (expects and creates them), metadata only, to
# check the init order SpaDES derives from a module's loadOrder metadata.
writeStubLandRModules <- function(dir) {
  io <- c("cohortData", "pixelGroupMap")
  stub <- function(name, expects) {
    mdir <- file.path(dir, name)
    dir.create(mdir, recursive = TRUE, showWarnings = FALSE)
    ins <- if (expects)
      paste0("expectsInput('", io, "', 'ANY', desc = 'x')", collapse = ", ") else ""
    outs <- paste0("createsOutput('", io, "', 'ANY', desc = 'x')", collapse = ", ")
    writeLines(c(
      "defineModule(sim, list(",
      sprintf("  name = '%s', description = 'stub', keywords = 'test',", name),
      "  authors = person('A', 'B', role = 'aut'), childModules = character(0),",
      sprintf("  version = list(%s = '0.0.1'), timeframe = as.POSIXlt(c(NA, NA)),", name),
      "  timeunit = 'year', citation = list(), documentation = list(),",
      "  reqdPkgs = list('data.table'),",
      "  parameters = rbind(defineParameter('.useCache', 'logical', FALSE, NA, NA, 'x')),",
      sprintf("  inputObjects = bindrows(%s),", ins),
      sprintf("  outputObjects = bindrows(%s)", outs),
      "))",
      sprintf("doEvent.%s <- function(sim, eventTime, eventType) invisible(sim)", name)
    ), file.path(mdir, paste0(name, ".R")))
  }
  stub("Biomass_borealDataPrep", expects = FALSE)
  stub("Biomass_core", expects = TRUE)
  invisible(dir)
}

# The module order simInit() derives when this module is listed before the
# two stubs (no .inputObjects and no init are run).
derivedLoadOrder <- function() {
  mp <- tempfile("dApplyOrder_")
  dir.create(mp)
  file.symlink(dirname(normalizePath(file.path(moduleParent(), "disturbanceApply_LandR",
                                               "disturbanceApply_LandR.R"))),
               file.path(mp, "disturbanceApply_LandR"))
  writeStubLandRModules(mp)
  ls <- landscape()
  old <- options(spades.dotInputObjects = FALSE, spades.allowInitDuringSimInit = FALSE)
  on.exit(options(old), add = TRUE)
  sim <- SpaDES.core::simInit(
    times = list(start = 1, end = 1),
    modules = list("disturbanceApply_LandR", "Biomass_core", "Biomass_borealDataPrep"),
    params = list(.globals = list(verbose = FALSE)),
    paths = list(modulePath = mp, outputPath = tempfile("dApply_")),
    objects = list(cohortData = ls$cohortData, pixelGroupMap = ls$pixelGroupMap))
  unlist(SpaDES.core::modules(sim))
}

# A throwaway fire module for the fire-event tests: each year listed in
# `burnYears` it writes rstCurrentBurn at priority `burnPriority`, with
# `burnCells` burned (1) and the other cells `otherValue` (NA as fireSense,
# 0 as scfm). With `renew = FALSE` it writes the map in the first year only
# and leaves it unchanged afterwards (a stale map).
writeFireModule <- function(dir) {
  mdir <- file.path(dir, "testFire")
  dir.create(mdir, recursive = TRUE, showWarnings = FALSE)
  writeLines(c(
    'defineModule(sim, list(',
    '  name = "testFire", description = "test fire", keywords = "test",',
    '  authors = person("A", "B", role = "aut"), childModules = character(0),',
    '  version = list(testFire = "0.0.1"), timeframe = as.POSIXlt(c(NA, NA)),',
    '  timeunit = "year", citation = list(), documentation = list(),',
    '  reqdPkgs = list("terra"),',
    '  parameters = bindrows(',
    '    defineParameter("burnPriority", "numeric", 5, NA, NA, "priority"),',
    '    defineParameter("burnYears", "numeric", 1, NA, NA, "years with fire"),',
    '    defineParameter("burnCells", "integer", c(2L, 3L, 10L), NA, NA, "cells"),',
    '    defineParameter("otherValue", "numeric", NA, NA, NA, "value elsewhere"),',
    '    defineParameter("renew", "logical", TRUE, NA, NA, "write every year")),',
    '  inputObjects = bindrows(',
    '    expectsInput("pixelGroupMap", "SpatRaster", desc = "grid")),',
    '  outputObjects = bindrows(',
    '    createsOutput("rstCurrentBurn", "SpatRaster", desc = "burn map"))',
    '))',
    'doEvent.testFire <- function(sim, eventTime, eventType) {',
    '  switch(eventType,',
    '    init = {',
    '      sim <- scheduleEvent(sim, start(sim), "testFire", "burn", P(sim)$burnPriority)',
    '    },',
    '    burn = {',
    '      if (isTRUE(P(sim)$renew) || time(sim) == start(sim)) {',
    '        r <- terra::rast(sim$pixelGroupMap, vals = P(sim)$otherValue)',
    '        if (time(sim) %in% P(sim)$burnYears) r[P(sim)$burnCells] <- 1',
    '        sim$rstCurrentBurn <- r',
    '      }',
    '      sim <- scheduleEvent(sim, time(sim) + 1, "testFire", "burn", P(sim)$burnPriority)',
    '    })',
    '  invisible(sim)',
    '}'
  ), file.path(mdir, "testFire.R"))
  invisible(mdir)
}

# simInit() of this module and the test fire module, with optional planned rows.
makeFireSim <- function(params = list(), fireParams = list(), disturbanceTable = NULL,
                        end = 2) {
  mp <- tempfile("dApplyFire_")
  dir.create(mp)
  file.symlink(dirname(normalizePath(file.path(moduleParent(), "disturbanceApply_LandR",
                                               "disturbanceApply_LandR.R"))),
               file.path(mp, "disturbanceApply_LandR"))
  writeFireModule(mp)
  ls <- landscape()
  objs <- list(cohortData = ls$cohortData, pixelGroupMap = ls$pixelGroupMap)
  if (!is.null(disturbanceTable)) objs$disturbanceTable <- disturbanceTable
  outDir <- tempfile("dApply_")
  dir.create(outDir)
  SpaDES.core::simInit(
    times = list(start = 1, end = end),
    modules = list("disturbanceApply_LandR", "testFire"),
    params = list(disturbanceApply_LandR = params, testFire = fireParams,
                  .globals = list(verbose = FALSE)),
    paths = list(modulePath = mp, outputPath = outDir),
    objects = objs
  )
}

# Each cell's cohorts (pixelIndex, speciesCode, age, B), whatever the pixel-group numbering.
cellCohorts <- function(cohortData, pixelGroupMap) {
  pg <- terra::values(pixelGroupMap, mat = FALSE)
  cd <- data.table::as.data.table(cohortData)[, c("pixelGroup", "speciesCode", "age", "B")]
  out <- cd[data.table::data.table(pixelIndex = seq_along(pg), pixelGroup = pg),
            on = "pixelGroup", allow.cartesian = TRUE]
  out[, pixelGroup := NULL]
  data.table::setorderv(out, c("pixelIndex", "speciesCode", "age"), na.last = TRUE)[]
}
