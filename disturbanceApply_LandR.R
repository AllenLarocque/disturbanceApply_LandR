defineModule(sim, list(
  name = "disturbanceApply_LandR",
  description = paste(
    "Applies each year's planned rows of the shared disturbance table to LandR",
    "cohorts before growth (partial, within-cohort biomass removal), using the",
    "disturbanceTable package, and records what was applied. Each year's planned",
    "and applied rows are written to disk and cleared from the simList.",
    "Optionally (fireApplyPriority), each year's burned cells (rstCurrentBurn)",
    "are recorded as applied wildfire rows and their cohorts are removed."
  ),
  keywords = c("disturbance", "harvest", "fire", "LandR", "cohorts", "disturbance table"),
  authors = c(
    person(c("Allen"), "Larocque", role = c("aut", "cre"),
           email = "38874024+AllenLarocque@users.noreply.github.com")
  ),
  childModules = character(0),
  version = list(disturbanceApply_LandR = "0.1.0"),
  spatialExtent = terra::ext(rep(0, 4)),
  timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year",
  citation = list("citation.bib"),
  documentation = list("README.md"),
  # init after the LandR modules that make cohortData and pixelGroupMap: this
  # module expects and creates both, and those dependency cycles would otherwise
  # let SpaDES place it anywhere. Modules named here but not in a run are ignored.
  loadOrder = list(after = c("Biomass_borealDataPrep", "Biomass_core")),
  reqdPkgs = list("data.table", "terra", "SpaDES.core",
                  "AllenLarocque/disturbanceTable@1c7e598250e005df4d21762e9a79dccfc18b04e6 (>= 0.2.0)"),
  parameters = bindrows(
    defineParameter("applyPriority", "numeric", 3, NA, NA,
                    paste("Event priority of the yearly apply event. It must run before",
                          "growth: planner priorities < applyPriority < replant",
                          "priority < 5 (Biomass_core Dispersal).")),
    defineParameter("severityStep", "numeric", NA, 0, 1,
                    paste("NA applies severities exactly; a step in (0, 1] rounds each",
                          "severity to that step before it is applied",
                          "(disturbanceTable::stepSeverity). Use 0.05 when CBM is in",
                          "the run.")),
    defineParameter("minB", "numeric", 1, 0, NA,
                    paste("Cohorts left with less biomass than this (g/m2) by a",
                          "disturbance are removed.")),
    defineParameter("regroup", "logical", TRUE, NA, NA,
                    paste("If TRUE, pixel groups with identical cohorts are merged after",
                          "a year in which some pixel changed.")),
    defineParameter("writePath", "character", NA_character_, NA, NA,
                    paste("A single folder path for the yearly planned_<year>.csv,",
                          "applied_<year>.csv (and massBalance_<year>.csv) files, and with",
                          "fireApplyPriority appliedFire_<year>.csv (and",
                          "massBalanceFire_<year>.csv). NA means",
                          "file.path(outputPath(sim), 'disturbanceTable').")),
    defineParameter("checkMassBalance", "logical", FALSE, NA, NA,
                    paste("If TRUE, also writes massBalance_<year>.csv (and, with",
                          "fireApplyPriority, massBalanceFire_<year>.csv for the fire",
                          "event) with year,",
                          "removedB_total (sum of applied removedB), deltaB (pixel-level",
                          "B before minus after the apply step, summed over the applied",
                          "pixels) and relDiff (|deltaB - removedB_total| /",
                          "removedB_total, or |deltaB| when removedB_total is 0).")),
    defineParameter("fireApplyPriority", "numeric", NA, NA, NA,
                    paste("NA (default): no fire event. A number: each year at this",
                          "priority, the cells burned this year (rstCurrentBurn > 0) are",
                          "recorded as applied wildfire rows",
                          "(disturbanceTable::recordBurn(): severity 1, one row per cohort)",
                          "and every cohort on them is removed",
                          "(disturbanceTable::applyDisturbanceEvents(), whole pixel). Set",
                          "it just after the fire module's burn event; it must be above",
                          "applyPriority.")),
    defineParameter("fireSource", "character", "fire", NA, NA,
                    paste("The source column of the fire rows (usually the fire module's",
                          "name). Used only with fireApplyPriority.")),
    defineParameter(".useCache", "logical", FALSE, NA, NA,
                    "Should caching of events or .inputObjects be used? Not used by events.")
  ),
  inputObjects = bindrows(
    expectsInput("cohortData", "data.table",
                 desc = paste("LandR cohort table with at least pixelGroup,",
                              "ecoregionGroup, speciesCode, age and B (g/m2)."),
                 sourceURL = NA),
    expectsInput("pixelGroupMap", "SpatRaster",
                 desc = "Map of pixel groups (cells key into cohortData$pixelGroup).",
                 sourceURL = NA),
    expectsInput("disturbanceTable", "data.table",
                 desc = paste("Shared planned disturbance table",
                              "(disturbanceTable::disturbanceTableColumns('planned')),",
                              "written by planner modules. Every row must have stage",
                              "'planned' (the module stops otherwise). Defaults to an",
                              "empty planned table."),
                 sourceURL = NA),
    expectsInput("rstCurrentBurn", "SpatRaster",
                 desc = paste("Optional; read only with fireApplyPriority. This year's",
                              "burn map from a fire module, on the grid of pixelGroupMap:",
                              "values > 0 are burned (scfm: 1/0/NA; fireSense: 1/NA). NULL",
                              "is a year without fire."),
                 sourceURL = NA)
  ),
  outputObjects = bindrows(
    createsOutput("cohortData", "data.table",
                  desc = "Cohort table after this year's disturbances."),
    createsOutput("pixelGroupMap", "SpatRaster",
                  desc = "Pixel group map after this year's disturbances."),
    createsOutput("disturbanceTable", "data.table",
                  desc = paste("Planned disturbance table with the rows for years up to",
                               "the current year removed after they are applied.")),
    createsOutput("appliedDisturbances", "data.table",
                  desc = paste("This year's applied rows",
                               "(disturbanceTable::disturbanceTableColumns('applied')):",
                               "one row per event row and cohort hit; zero rows if none.",
                               "With fireApplyPriority, the fire event appends this",
                               "year's wildfire rows."))
  )
))

doEvent.disturbanceApply_LandR <- function(sim, eventTime, eventType) {
  switch(
    eventType,
    init = {
      sim <- Init(sim)
      sim <- scheduleEvent(sim, start(sim), "disturbanceApply_LandR", "apply",
                           eventPriority = P(sim)$applyPriority)
      if (!is.na(P(sim)$fireApplyPriority))
        sim <- scheduleEvent(sim, start(sim), "disturbanceApply_LandR", "applyFire",
                             eventPriority = P(sim)$fireApplyPriority)
    },
    apply = {
      sim <- ApplyDisturbances(sim)
      sim <- scheduleEvent(sim, time(sim) + 1, "disturbanceApply_LandR", "apply",
                           eventPriority = P(sim)$applyPriority)
    },
    applyFire = {
      sim <- ApplyFire(sim)
      sim <- scheduleEvent(sim, time(sim) + 1, "disturbanceApply_LandR", "applyFire",
                           eventPriority = P(sim)$fireApplyPriority)
    },
    warning(noEventWarning(sim))
  )
  return(invisible(sim))
}

Init <- function(sim) {
  writePathOrDefault(P(sim)$writePath, outputPath(sim)) # checks writePath early
  checkFireParams(P(sim)$fireApplyPriority, P(sim)$applyPriority, P(sim)$fireSource)
  mod$lastFireCells <- NULL
  # NULL when a module that creates the table in its own init runs after this one
  dt <- sim$disturbanceTable
  if (is.null(dt)) dt <- disturbanceTable::newDisturbanceTable("planned")
  checkPlannedStage(dt)
  sim$disturbanceTable <- disturbanceTable::validateDisturbanceTable(dt, "planned")
  sim$appliedDisturbances <- disturbanceTable::newDisturbanceTable("applied")
  return(invisible(sim))
}

ApplyDisturbances <- function(sim) {
  year <- as.integer(time(sim))
  path <- writePathOrDefault(P(sim)$writePath, outputPath(sim))
  dt <- sim$disturbanceTable
  if (is.null(dt)) dt <- disturbanceTable::newDisturbanceTable("planned")
  checkPlannedStage(dt)
  pgmBefore <- sim$pixelGroupMap
  cdBefore <- sim$cohortData

  # Everything is computed and written first; the simList is only changed at
  # the end, so a failed write leaves it as it was and the event can be rerun.
  out <- disturbanceTable::applyDisturbanceEvents(
    cohortData = cdBefore, pixelGroupMap = pgmBefore, events = dt,
    currentTime = year, severityStep = P(sim)$severityStep, minB = P(sim)$minB,
    regroup = P(sim)$regroup)

  done <- dt$year <= year
  planned <- dt[done]
  queue <- dt[!done]
  warnLateRows(planned, year)

  flushDisturbanceRows(planned, out$applied, year, path)
  if (isTRUE(P(sim)$checkMassBalance)) {
    mb <- massBalance(cdBefore, pgmBefore, out$cohortData, out$pixelGroupMap,
                      out$applied, year)
    data.table::fwrite(mb, file.path(path, sprintf("massBalance_%d.csv", year)))
  }

  sim$cohortData <- out$cohortData
  sim$pixelGroupMap <- out$pixelGroupMap
  sim$appliedDisturbances <- out$applied
  sim$disturbanceTable <- queue
  return(invisible(sim))
}

# The fire event: this year's burned cells become applied wildfire rows, and
# their cohorts are removed, through the same machinery as planned rows.
ApplyFire <- function(sim) {
  year <- as.integer(time(sim))
  path <- writePathOrDefault(P(sim)$writePath, outputPath(sim))
  pgmBefore <- sim$pixelGroupMap
  cdBefore <- sim$cohortData

  # Everything is computed and written first; the simList is only changed at
  # the end, as in the apply event.
  fire <- if (is.null(sim$rstCurrentBurn)) {
    disturbanceTable::newDisturbanceTable("applied")
  } else {
    disturbanceTable::recordBurn(cdBefore, pgmBefore, sim$rstCurrentBurn,
                                 currentTime = year, source = P(sim)$fireSource)
  }
  cells <- sort(unique(fire$pixelIndex))
  checkBurnUpdated(cells, mod$lastFireCells, year)
  out <- disturbanceTable::applyDisturbanceEvents(
    cohortData = cdBefore, pixelGroupMap = pgmBefore,
    events = fireKillRows(cells, year, P(sim)$fireSource),
    currentTime = year, minB = P(sim)$minB, regroup = P(sim)$regroup)

  flushFireRows(fire, year, path)
  if (isTRUE(P(sim)$checkMassBalance)) {
    mb <- massBalance(cdBefore, pgmBefore, out$cohortData, out$pixelGroupMap, fire, year)
    data.table::fwrite(mb, file.path(path, sprintf("massBalanceFire_%d.csv", year)))
  }

  applied <- sim$appliedDisturbances
  if (is.null(applied)) applied <- disturbanceTable::newDisturbanceTable("applied")
  sim$cohortData <- out$cohortData
  sim$pixelGroupMap <- out$pixelGroupMap
  sim$appliedDisturbances <- disturbanceTable::validateDisturbanceTable(
    rbind(applied, fire, fill = TRUE), "applied")
  mod$lastFireCells <- cells
  return(invisible(sim))
}

.inputObjects <- function(sim) {
  if (!suppliedElsewhere("disturbanceTable", sim)) {
    sim$disturbanceTable <- disturbanceTable::newDisturbanceTable("planned")
  }
  return(invisible(sim))
}
