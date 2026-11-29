# disturbanceApply_LandR

A [SpaDES](https://spades.predictiveecology.org) module that applies planned
disturbance-table rows to LandR cohorts before growth and records what was
applied.

## What it does

Each year, the module takes the rows of the shared `disturbanceTable` whose
`year` is the current year and applies them to `cohortData` and
`pixelGroupMap` with
[`disturbanceTable::applyDisturbanceEvents()`](https://github.com/AllenLarocque/disturbanceTable):
each row removes a fraction (`severity`) of the biomass of the matching cohorts
on its pixel (species and age window as given in the row). Cohorts left below
`minB` are removed; changed pixels get new pixel groups, and identical groups
are merged when `regroup = TRUE`.

What happened is recorded in `appliedDisturbances` (one row per event row and
cohort hit, with the biomass removed). Then the rows for years up to the
current year are removed from `disturbanceTable`, and both sets of rows are
written to disk, so the simList does not grow over a run:

- `planned_<year>.csv`: the planned rows removed from `disturbanceTable` this year;
- `applied_<year>.csv`: this year's applied rows;
- `massBalance_<year>.csv` (only with `checkMassBalance = TRUE`): `year`,
  `removedB_total`, `deltaB` (pixel-level B before minus after the apply step,
  summed over the applied pixels) and `relDiff` (`|deltaB - removedB_total| / removedB_total`,
  or `|deltaB|` when nothing was removed).

Files are written every year, with a header row even when empty. The simList
is changed only after the files are written, so a failed write leaves it as it
was.

Planned rows for a year that has already been applied (for example written by
a planner whose event runs after the apply event) are never applied: they are
written to that year's `planned_<year>.csv` with a warning.

## The shared table

`disturbanceTable` is one `data.table` with the columns of
`disturbanceTable::disturbanceTableColumns("planned")`. Planner modules (for
example a harvest planner) add planned rows to it; this module is the only one
that applies them and writes applied rows. If no module supplies it (or a module
that creates it runs after this one), the module starts from an empty planned
table, so a run without planners changes nothing.

## Event priority: before growth

The apply event runs every year from `start(sim)` at priority
`applyPriority` (default 3). Within a year the order must be:

planner events < `applyPriority` < replanting events < 5

where 5 is `Biomass_core`'s `Dispersal` event (its `mortalityAndGrowth` event
is 6). Disturbances are therefore applied to the cohorts as they are before
that year's growth, and the `age` in applied rows is the age before growth.

## Use with CBM

When a CBM module is in the run, set `severityStep = 0.05`, so the biomass
LandR removes uses the same 5 % severity bins as the CBM disturbance types
(see the disturbanceTable README, "CBM limits").

## Do not run with `LandRCBM_partialDisturbance`

This module replaces the biomass removal done by `LandRCBM_partialDisturbance`.
Do not run the two together: that module would remove a harvest from the
cohorts a second time.

## Parameters

| Parameter | Class | Default | Description |
|---|---|---|---|
| `applyPriority` | numeric | `3` | Priority of the yearly apply event (see above). |
| `severityStep` | numeric | `NA` | `NA` applies severities exactly; a step in (0, 1] rounds them to that step (`disturbanceTable::stepSeverity()`). |
| `minB` | numeric | `1` | Cohorts left with less biomass than this (g/m2) are removed. |
| `regroup` | logical | `TRUE` | Merge pixel groups with identical cohorts after a year in which a pixel changed. |
| `writePath` | character | `NA` | A single folder for the yearly CSV files; `NA` is `file.path(outputPath(sim), "disturbanceTable")`. |
| `checkMassBalance` | logical | `FALSE` | Also write `massBalance_<year>.csv`. |
| `.useCache` | logical | `FALSE` | Not used by the events. |

## Inputs and outputs

| Object | Class | In | Out | Description |
|---|---|---|---|---|
| `cohortData` | data.table | yes | yes | LandR cohorts (`pixelGroup`, `ecoregionGroup`, `speciesCode`, `age`, `B`, ...). |
| `pixelGroupMap` | SpatRaster | yes | yes | Pixel groups. |
| `disturbanceTable` | data.table | yes (default: empty) | yes | Planned rows; applied years removed. |
| `appliedDisturbances` | data.table | | yes | This year's applied rows. |

## Tests

From the module folder:

```r
testthat::test_dir("tests/testthat")
```

## Licence

GPL-3, see `LICENSE`.
