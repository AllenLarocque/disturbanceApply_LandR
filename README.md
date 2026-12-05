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
dropped with a warning and written to the planned file of the year of the apply
event that drops them (`planned_<current year>.csv`), not to the file of the
year they were planned for. The warning names their `source` values (a missing
`source` shows as `<NA>`).

## Fire (optional)

With `fireApplyPriority` set (default `NA`: no fire event), the module also
runs a yearly `applyFire` event at that priority, for a fire module (for
example scfm or fireSense) that writes `rstCurrentBurn` in its burn event:

1. Every cell with `rstCurrentBurn > 0` is recorded with
   `disturbanceTable::recordBurn()`: one applied row per cohort on the cell,
   `type` `"wildfire"`, `severity` 1, `removedB` the cohort's biomass,
   `source` = `fireSource`. A burned cell without cohorts gives one row with
   `removedB` 0. scfm's map (1 burned, 0 unburned, `NA` not flammable) and
   fireSense's (1 burned, `NA` elsewhere, all `NA` in a year without fire)
   both work; a `NULL` map is a year without fire.
2. Every cohort on those cells is removed in the same event, by
   `disturbanceTable::applyDisturbanceEvents()` with one whole-pixel row per
   cell (severity 1), the same code as for planned rows (with `minB` and
   `regroup`). The cells get pixel group 0. Regeneration after the fire is
   left to another module (for example `regenerate_LandR`'s post-fire event).
3. The rows are appended to the year's `appliedDisturbances` (after the apply
   event's rows), so modules that read it (stand inventory, planners) see the
   fire, and written to `appliedFire_<year>.csv` (and with
   `checkMassBalance`, `massBalanceFire_<year>.csv`, same columns as
   `massBalance_<year>.csv`). `planned_` and `applied_<year>.csv` hold the
   planned rows only, as without fire.

Set `fireApplyPriority` just after the fire module's burn event (scfm burns at
7.5, after `Biomass_core` growth; fireSense at 5.13, before growth). It must be
above `applyPriority`, since the apply event replaces `appliedDisturbances`.
If the burned cells are exactly those of the previous fire event, the map was
likely not renewed (the burn event did not run before the fire event), and the
module stops rather than burn last year's cells again.

## The shared table

`disturbanceTable` is one `data.table` with the columns of
`disturbanceTable::disturbanceTableColumns("planned")`. Planner modules (for
example a harvest planner) add planned rows to it; this module is the only one
that applies them and writes applied rows. If no module supplies it (or a module
that creates it runs after this one), the module starts from an empty planned
table, so a run without planners changes nothing.

Every row must have `stage` `"planned"`. The module checks this at init and
before each apply event, and stops with the number of other rows and the first
of them; nothing is written or changed then. (A row with another stage would
otherwise be archived as planned and dropped without being applied.)

## Event priority: before growth

The apply event runs every year from `start(sim)` at priority
`applyPriority` (default 3). Within a year the order must be:

planner events < `applyPriority` < replanting events < 5

where 5 is `Biomass_core`'s `Dispersal` event (its `mortalityAndGrowth` event
is 6). Disturbances are therefore applied to the cohorts as they are before
that year's growth, and the `age` in applied rows is the age before growth.

## Initialisation order

Event priorities order the yearly events; they do not order the modules'
`init` events, which SpaDES derives from the objects modules expect and create.
This module expects and creates `cohortData` and `pixelGroupMap`, which makes
dependency cycles with the LandR modules. Its `loadOrder` metadata puts its
init after `Biomass_borealDataPrep` and `Biomass_core` (names not in a run are
ignored).

That metadata cannot fix the order of other modules. With a harvest planner
that reads `cohortData` and writes `disturbanceTable`, the cycles run through
the planner and modules such as `Biomass_yieldTables` and `thlbBC`, and SpaDES
drops the edges that would have put them after `Biomass_borealDataPrep`; their
inits then run before `cohortData` exists. In such a project set the module
order explicitly (`simInit(loadOrder =)`, or `loadOrder` in the
`setupProject()` output): the LandR data preparation modules first, then
`Biomass_core`, the modules that read its outputs in their init, the planner,
this module and the replanting module. The
[harvestIntegration](https://github.com/AllenLarocque/harvestIntegration)
project's `global.R` is a working example.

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
| `fireApplyPriority` | numeric | `NA` | `NA`: no fire event. A number: priority of the yearly fire event (see "Fire"). |
| `fireSource` | character | `"fire"` | `source` of the fire rows. |
| `.useCache` | logical | `FALSE` | Not used by the events. |

## Inputs and outputs

| Object | Class | In | Out | Description |
|---|---|---|---|---|
| `cohortData` | data.table | yes | yes | LandR cohorts (`pixelGroup`, `ecoregionGroup`, `speciesCode`, `age`, `B`, ...). |
| `pixelGroupMap` | SpatRaster | yes | yes | Pixel groups. |
| `disturbanceTable` | data.table | yes (default: empty) | yes | Planned rows (stage `"planned"` only); applied years removed. |
| `rstCurrentBurn` | SpatRaster | optional (fire event only) | | This year's burn map; values > 0 burned. |
| `appliedDisturbances` | data.table | | yes | This year's applied rows (with the fire event, its wildfire rows appended). |

## Tests

From the module folder:

```r
testthat::test_dir("tests/testthat")
```

## Licence

GPL-3, see `LICENSE`.
