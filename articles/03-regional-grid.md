# 3. Regional Crop Simulations Using aquacropr

**Workflow series:** [1. Getting
started](https://mwaongo.github.io/aquacropr/articles/01-getting-started.md)
→ [2. Single
station](https://mwaongo.github.io/aquacropr/articles/02-single-station.md)
→ 3. Regional grid (this article) → [4. Sowing
dates](https://mwaongo.github.io/aquacropr/articles/04-sowing-dates.md)

## Overview

This vignette runs **AquaCrop** over a 0.25° grid covering Burkina Faso
(427 cells) using the regional dataset bundled with `aquacropr`.
AquaCrop (Steduto et al., 2009; Raes et al., 2009) is the FAO reference
model for simulating crop yield response to water stress. The package
automates the file-based workflow — input file generation, batch
simulation, and output parsing — while always delegating computation to
the official FAO binary, ensuring full scientific validity.

This is the previous article’s sequence, unchanged in substance: each
single-site writer is swapped for its `*_batch()` counterpart, which
discovers its sites instead of being told one.

Everything below the project setup runs from data shipped inside the
package, so **no external download is required**: climate, soil, and
grid geometry are read with
[`system.file()`](https://rdrr.io/r/base/system.file.html). The pipeline
is:

1.  **Project setup** —
    [`init_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/init_aquacrop.md)
2.  **Climate files** —
    [`write_climate()`](https://mwaongo.github.io/aquacropr/reference/write_climate.md)
    over the bundled climate grid
3.  **Crop file** —
    [`write_cro()`](https://mwaongo.github.io/aquacropr/reference/write_cro.md)
4.  **Soil profiles and groundwater** —
    [`write_sol_batch()`](https://mwaongo.github.io/aquacropr/reference/write_sol_batch.md),
    [`write_gwt_batch()`](https://mwaongo.github.io/aquacropr/reference/write_gwt_batch.md)
5.  **Field management** —
    [`write_man_batch()`](https://mwaongo.github.io/aquacropr/reference/write_man_batch.md)
    (and optionally
    [`create_irr_schedule()`](https://mwaongo.github.io/aquacropr/reference/create_irr_schedule.md)
    /
    [`write_irr_batch()`](https://mwaongo.github.io/aquacropr/reference/write_irr_batch.md))
6.  **Sowing calendar** —
    [`write_cal_batch()`](https://mwaongo.github.io/aquacropr/reference/write_cal_batch.md)
7.  **Program and simulation settings** —
    [`write_ppn()`](https://mwaongo.github.io/aquacropr/reference/write_ppn.md),
    [`write_sim()`](https://mwaongo.github.io/aquacropr/reference/write_sim.md)
8.  **Project files** —
    [`write_prm_batch()`](https://mwaongo.github.io/aquacropr/reference/write_prm_batch.md)
9.  **Run** —
    [`run_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/run_aquacrop.md)
10. **Read and map yields** —
    [`read_season_out()`](https://mwaongo.github.io/aquacropr/reference/read_season_out.md)
    joined to the grid geometry

[Appendix A](#appendix-a-rebuilding-the-grid-from-raw-inputs) shows how
the bundled grid was derived from raw ERA5 NetCDFs and the HWSD soil
raster — follow it when you need a different region, resolution, or
period.

### The bundled regional dataset

Three files ship under `inst/grid/` and are reached with
[`system.file()`](https://rdrr.io/r/base/system.file.html):

| File | Contents |
|----|----|
| `grid/climate_grid.csv` | Daily ERA5 climate for 427 grid cells, year 2020 |
| `grid/soil_grid.csv` | HWSD soil layers (texture, CN, REW) per grid cell |
| `grid/grids0p25.gpkg` | The 427 grid-cell polygons, clipped to the national boundary |

``` r

library(aquacropr)

climate_grid <- readr::read_csv(
  system.file("grid/climate_grid.csv", package = "aquacropr"),
  show_col_types = FALSE
)

dim(climate_grid)
```

    #> [1] 156282      8

``` r

head(climate_grid, 3)
```

    #> # A tibble: 3 × 8
    #>   station   year month   day  tmin  tmax  rain   et0
    #>   <chr>    <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
    #> 1 grid_001  2020     1     1  14.6  29.4     0   9  
    #> 2 grid_001  2020     1     2  13.8  24.4     0   8.5
    #> 3 grid_001  2020     1     3  11.9  24       0   7.6

``` r

length(unique(climate_grid$station))
```

    #> [1] 427

`climate_grid.csv` columns:

| Column  | Unit   | Description                   |
|---------|--------|-------------------------------|
| station | —      | Grid cell ID (`grid_XXX`)     |
| year    | —      | Year                          |
| month   | —      | Month                         |
| day     | —      | Day                           |
| tmin    | °C     | Daily minimum temperature     |
| tmax    | °C     | Daily maximum temperature     |
| rain    | mm/day | Precipitation                 |
| et0     | mm/day | Penman-Monteith reference ETo |

`soil_grid.csv` columns:

| Column    | Description                               |
|-----------|-------------------------------------------|
| station   | Grid cell ID (`grid_XXX`)                 |
| thickness | Layer thickness (m): 0.2 or 0.5           |
| texture   | USDA textural class (full English name)   |
| cn        | Curve Number (default: 46)                |
| rew       | Readily Evaporable Water, mm (default: 5) |

> **One year of climate.** The bundled extract covers **2020 only**, so
> the simulation produces one season per grid cell and the map in Step
> 10 is a single-year yield surface. For multi-year climatology (e.g.
> 1981–2020), rebuild the climate grid from raw ERA5 as shown in
> Appendix A — every other step is unchanged.

### Required packages

``` r

pkgs <- c(
  "mwaongo/aquacropr",
  "readr",
  "dplyr",
  "purrr",
  "tidyr",
  "sf",
  "ggplot2",
  "ggspatial",
  "scico",
  "fs"
)
pkg_names <- basename(pkgs) # "aquacropr" from "mwaongo/aquacropr"
to_install <- pkgs[!pkg_names %in% rownames(installed.packages())]
pak::pak(to_install)

library(aquacropr)
```

`readr`, `dplyr`, `purrr`, `sf`, and `fs` are already `aquacropr`
dependencies; `ggplot2`, `ggspatial`, and `scico` are only needed for
the yield map in Step 10.

### Project folder structure

    my-project/
    ├── CLIMATE/     # .PLU .Tnx .ETo .CLI   (Step 2)
    ├── CROP/        # .CRO                  (Step 3)
    ├── SOIL/        # .SOL .SW0 .GWT        (Step 4)
    ├── MANAGEMENT/  # .MAN .IRR             (Step 5)
    ├── CAL/         # .CAL onset calendars  (Step 6)
    ├── SIMUL/       # .SIM output settings  (Step 7)
    ├── PARAM/       # .PPn program parameters, optional (Step 7)
    ├── LIST/        # .PRM + ListProjects.txt (Step 8)
    ├── OUTP/        # AquaCrop outputs      (Step 9)
    └── OBS/

All of these are created by
[`init_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/init_aquacrop.md);
nothing else needs to exist on disk, because the inputs come from the
package itself.

------------------------------------------------------------------------

## Step 1 — Project setup

[`init_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/init_aquacrop.md)
creates the standard AquaCrop folder structure and downloads the
official FAO binary for your operating system. Run this once per
project.

This pipeline processes many grid cells in batch, so it is written as a
script rather than interactive RStudio work — pass
`use_rproject = FALSE` (see [Getting
started](https://mwaongo.github.io/aquacropr/articles/01-getting-started.md)
for why) and capture the returned path:

``` r

proj_dir <- init_aquacrop(
  path         = "my-project",
  version      = "7.2",
  use_rproject = FALSE
)

setwd(proj_dir)
```

[`init_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/init_aquacrop.md)
writes a `README.txt` describing the directory layout, but does **not**
itself change the R session’s working directory — that is what
`setwd(proj_dir)` above is for. Every relative path used from here on
(`CLIMATE/`, `SOIL/`, `OUTP/`) assumes the working directory is now
`proj_dir`.

------------------------------------------------------------------------

## Step 2 — Climate files (`.PLU`, `.Tnx`, `.ETo`, `.CLI`)

The bundled climate grid is split by station; each subset is written
into the four AquaCrop climate files required per site.
[`write_climate()`](https://mwaongo.github.io/aquacropr/reference/write_climate.md)
takes the site name from the `station` column, so no `site_name`
argument is needed.

``` r

climate_grid <- readr::read_csv(
  system.file("grid/climate_grid.csv", package = "aquacropr")
)

climate_grid |>
  dplyr::group_split(station, .keep = TRUE) |>
  purrr::walk(write_climate, quiet = TRUE)
# → CLIMATE/grid_XXX.PLU   (rainfall)
# → CLIMATE/grid_XXX.Tnx   (min/max temperature)
# → CLIMATE/grid_XXX.ETo   (reference ET)
# → CLIMATE/grid_XXX.CLI   (master file)
```

> `quiet = TRUE` matters at this scale:
> [`write_climate()`](https://mwaongo.github.io/aquacropr/reference/write_climate.md)
> otherwise prints six lines per grid cell (~2,500 lines over the full
> grid). Writing all 427 cells takes a few seconds.

**`CLIMATE/` is the registry for every later batch call.** The
`*_batch()` writers and
[`write_prm_batch()`](https://mwaongo.github.io/aquacropr/reference/write_prm_batch.md)
discover their sites by listing the `.CLI` files here, which is why
`site_name = NULL` is enough from Step 4 onwards.

------------------------------------------------------------------------

## Step 3 — Crop file (`.CRO`)

Default parameters are built in for all AquaCrop crops. Override
individual parameters via `params = list(...)`, using the AquaCrop
variable identifier as the name.

``` r

write_cro(
  crop_name = "maize",
  params = list(
    var_35 = 1.10, # higher crop coefficient
    var_50 = 0.85, # maximum canopy cover
    var_64 = 35    # reference harvest index
  )
)
# → CROP/maize.CRO
```

| Parameter | Meaning                                | Value here |
|-----------|----------------------------------------|------------|
| `var_35`  | Crop coefficient at full canopy (KcTr) | 1.10       |
| `var_50`  | Maximum canopy cover (CCx, fraction)   | 0.85       |
| `var_64`  | Reference harvest index (HIo, %)       | 35         |

One crop file serves the whole grid: the `.PRM` files written in Step 8
all point at `CROP/maize.CRO`.

------------------------------------------------------------------------

## Step 4 — Soil profiles and groundwater

Soil is the one input that genuinely varies cell by cell here, so this
is the step that reads the bundled soil grid. The water table, by
contrast, is the same everywhere.

### 4.1 Soil files (`.SOL` + `.SW0`)

The bundled soil grid is converted to one parameter list per station.
`NA` textures (undefined HWSD pixels) are replaced by `"impermeable"`.
Hydraulic properties are derived from texture via pedotransfer functions
(Saxton & Rawls, 2006) inside
[`write_sol_batch()`](https://mwaongo.github.io/aquacropr/reference/write_sol_batch.md).

``` r

soil_grid <- readr::read_csv(
  system.file("grid/soil_grid.csv", package = "aquacropr")
)

params_list <- soil_grid |>
  dplyr::mutate(texture = tidyr::replace_na(texture, "impermeable")) |>
  dplyr::group_split(station, .keep = FALSE) |>
  purrr::map(as.list)

write_sol_batch(
  site_name     = NULL,  # auto-discover all sites from CLIMATE/
  params        = params_list,
  write_sw0     = TRUE,
  initial_water = "WP"   # initial soil water content = wilting point
)
# → SOIL/grid_XXX.SOL
# → SOIL/grid_XXX.SW0
```

[`write_sol_batch()`](https://mwaongo.github.io/aquacropr/reference/write_sol_batch.md)
also exposes `salinity`, `initial_cc`, `initial_biomass`,
`initial_root_depth`, `bund_water`, `bund_ec`, and `swo_layers` for the
initial-conditions file; the defaults (no salinity, no bunds, no initial
canopy or biomass) are what a rainfed regional run normally wants.

### 4.2 Groundwater table (`.GWT`)

A constant water-table depth and salinity are applied to the whole grid.
`code = 1` means a fixed table; `gwt_data` gives its depth (m) and
electrical conductivity (dS/m) from the start day onwards.

``` r

write_gwt_batch(
  site_name = NULL,
  code      = 1,
  gwt_data  = data.frame(day = 1, depth = 1.50, ecw = 1.5)
)
# → SOIL/grid_XXX.GWT
```

The `.GWT` files land in `SOIL/`; they only take effect once
[`write_prm_batch()`](https://mwaongo.github.io/aquacropr/reference/write_prm_batch.md)
is called with `groundwater_path = "SOIL/"` in Step 8. Omit this step
(and that argument) for a run with no water table.

------------------------------------------------------------------------

## Step 5 — Field management (`.MAN`)

Back to inputs that are identical across the grid: one set of management
parameters, written to every cell.

``` r

write_man_batch(
  site_name = NULL,
  params = list(
    var_03 = 20, # Mulch cover (%)
    var_04 = 60, # Evaporation reduction from mulch (%)
    var_05 = 50  # Soil fertility level (%)
  ),
  clean = TRUE
)
# → MANAGEMENT/grid_XXX.MAN
```

`clean = TRUE` removes `.MAN` files left over from a previous run before
writing, so the folder always matches the current grid. The same
argument is available on the other batch writers.

### Irrigation (`.IRR`) — optional

This regional run is rainfed. To irrigate instead,
[`create_irr_schedule()`](https://mwaongo.github.io/aquacropr/reference/create_irr_schedule.md)
builds the schedule data frame defining trigger thresholds and
application depths for successive crop periods, which is then passed to
[`write_irr_batch()`](https://mwaongo.github.io/aquacropr/reference/write_irr_batch.md).

``` r

schedule <- create_irr_schedule(
  from_day        = c(1,   41,  116),
  time_crit       = c(3,   7,   999),  # interval (days) per period
  depth_crit      = c(10,  40,  0),    # application depth (mm) per period
  ecw             = c(0.4, 0.6, 0.8),  # irrigation water EC (dS/m) per period
  time_crit_code  = 1,                 # fixed interval
  depth_crit_code = 2                  # fixed depth
)
```

| Phase         | Days     | Interval | Depth (mm) | ECw (dS/m) |
|---------------|----------|----------|------------|------------|
| Establishment | 1 – 40   | 3 days   | 10         | 0.4        |
| Crop growth   | 41 – 115 | 7 days   | 40         | 0.6        |
| Late season   | 116+     | —        | 0          | 0.8        |

``` r

write_irr_batch(
  path        = "MANAGEMENT/",
  site_name   = NULL,
  method      = 1,   # 1 = sprinkler
  wet_surface = 100, # 100% wetted surface
  mode        = 2,   # mode = generated schedule
  irr_data    = schedule
)
# → MANAGEMENT/grid_XXX.IRR
```

> Test irrigation on a handful of cells before applying it to the full
> grid — the regional dataset shipped here was validated as a purely
> rainfed run.

------------------------------------------------------------------------

## Step 6 — Sowing calendar (`.CAL`)

In rainfed systems, planting dates depend on seasonal rainfall onset.
[`write_cal_batch()`](https://mwaongo.github.io/aquacropr/reference/write_cal_batch.md)
records the onset criterion per site;
[`find_onset()`](https://mwaongo.github.io/aquacropr/reference/find_onset.md)
is then called internally by
[`write_prm_batch()`](https://mwaongo.github.io/aquacropr/reference/write_prm_batch.md)
to derive the actual planting dates from each cell’s rainfall record.

`params` is a data frame: a single row is recycled over every station
discovered in `CLIMATE/`.

``` r

cal_params <- data.frame(
  onset         = "rainfall",
  window_start  = 121, # search starts at DOY 121 (1 May)
  window_length = 92,  # 92-day search window
  criterion     = 4,   # 10-day rainfall vs 10-day ETo
  preset_value  = 50,  # >= 50% of ETo (criterion 4 is a percentage)
  occurrences   = 1
)

write_cal_batch(params = cal_params)
# → CAL/grid_XXX.CAL
```

> **`preset_value` is not always millimetres.** Criterion 4 compares
> 10-day rainfall with 10-day ETo, so `preset_value = 50` means *50% of
> reference evapotranspiration*, not 50 mm. For a plain cumulative
> rainfall threshold use `criterion = 1` with `preset_value` in mm.
> [Sowing
> Dates](https://mwaongo.github.io/aquacropr/articles/04-sowing-dates.md)
> lists all seven criteria and their units.

If a cell never satisfies the criterion in a given year,
[`find_onset()`](https://mwaongo.github.io/aquacropr/reference/find_onset.md)
falls back to the last day of the search window (DOY 212 here), so every
cell still gets a planting date for every year.

To vary the criterion by cell — e.g. a later window in the Sahelian
north — add a `site_name` column to `params` with one row per station
instead of relying on auto-discovery.

------------------------------------------------------------------------

## Step 7 — Program and simulation settings

Output settings are global to the run; program parameters are read per
project.

``` r

write_sim(code = 0)
# → SIMUL/AggregationResults.SIM
```

`write_sim(code = 0)` requests no intermediate time aggregation —
seasonal totals only, which is what the yield map needs. Use `code = 1`,
`2`, or `3` for daily, 10-daily, or monthly intermediates, and
`write_sim(code = c(1, 2), what = "DailyResults")` to also request daily
output files. The file belongs in `SIMUL/`, which is where
[`write_sim()`](https://mwaongo.github.io/aquacropr/reference/write_sim.md)
puts it.

**Program parameters (`.PPn`) are optional, and per project.** AquaCrop
reads `PARAM/<project>.PPn` and falls back to the FAO defaults when it
is absent — which is the right choice for this grid, since all 427 cells
share the same program settings. To override a default, write one file
per cell, named after the cell:

``` r

sites <- basename(fs::path_ext_remove(fs::dir_ls("CLIMATE/", glob = "*.CLI")))

purrr::walk(
  sites,
  write_ppn,
  args = list(tmin_default = 15.0, tmax_default = 32.0)
)
# → PARAM/grid_XXX.PPn
```

> A `.PPn` written outside `PARAM/`, or named anything other than the
> project it belongs to, is silently ignored: the run succeeds and the
> FAO defaults apply.
> [`write_ppn()`](https://mwaongo.github.io/aquacropr/reference/write_ppn.md)
> writes to `PARAM/` by default, so the name is the only thing to get
> right.

------------------------------------------------------------------------

## Step 8 — Project files (`.PRM`)

One project file per grid cell ties together that cell’s climate, soil,
groundwater, management, and calendar, plus the shared crop file.

``` r

write_prm_batch(
  site_name        = NULL,
  crop_name        = "maize",
  calendar_path    = "CAL/",  # onset calendars from Step 6
  groundwater_path = "SOIL/", # .GWT files from Step 4.2
  clean            = TRUE
)
# → LIST/grid_XXX.PRM
# → LIST/ListProjects.txt
```

What happens here:

- `calendar_path` makes
  [`write_prm_batch()`](https://mwaongo.github.io/aquacropr/reference/write_prm_batch.md)
  call
  [`find_onset()`](https://mwaongo.github.io/aquacropr/reference/find_onset.md)
  per cell, so each `.PRM` carries that cell’s own rainfall-onset
  planting date for every year in its climate record.
- `crop_duration` is left `NULL`, so the growing-season length is read
  from `CROP/maize.CRO` rather than hard-coded.
- `LIST/ListProjects.txt` is rebuilt from the `.PRM` files actually
  present — this is the list the AquaCrop standalone binary reads to
  decide which projects to run. Pass `update_list = FALSE` to skip it.

**Fixed planting date instead of onset.** Drop `calendar_path` and pass
a planting schedule; a single data frame is applied to every cell:

``` r

plsch <- data.frame(year = 2020, planting_doy = 161) # 10 June

write_prm_batch(
  site_name         = NULL,
  crop_name         = "maize",
  planting_schedule = plsch,
  groundwater_path  = "SOIL/",
  clean             = TRUE
)
```

> A uniform DOY is appropriate for regional analyses with a single
> sowing assumption. For rainfed simulations that follow inter-annual
> variability in season onset, keep `calendar_path` and Step 6.

------------------------------------------------------------------------

## Step 9 — Running the simulations

[`run_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/run_aquacrop.md)
discovers the projects listed in `LIST/` and runs them with the FAO
binary installed by
[`init_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/init_aquacrop.md).

``` r

run_aquacrop()
```

> **Test on a subset first.** 427 grid cells is a long run. Validate the
> whole pipeline on a few cells before launching the full grid — write
> only a few climate files, and every later `site_name = NULL` call
> follows automatically, since site discovery reads `CLIMATE/`:
>
> ``` r
>
> climate_grid |>
>   dplyr::group_split(station, .keep = TRUE) |>
>   head(5) |>
>   purrr::walk(write_climate, quiet = TRUE)
> ```

------------------------------------------------------------------------

## Step 10 — Reading and mapping yields

AquaCrop writes one seasonal output file per project in `OUTP/`, named
after the `.PRM` that produced it (`grid_001PRMseason.OUT`, …). Read
them all and bind them into a single data frame:
[`read_season_out()`](https://mwaongo.github.io/aquacropr/reference/read_season_out.md)
parses the trailing `prm_file` column, which identifies the source
project — and therefore the grid cell.

``` r

grid_sf <- sf::read_sf(
  system.file("grid/grids0p25.gpkg", package = "aquacropr")
)

yield_sf <- fs::dir_ls("OUTP/", glob = "*season.OUT") |>
  purrr::map_dfr(read_season_out) |>
  dplyr::select(Year1, Y_dry, prm_file) |>
  dplyr::mutate(station = stringr::str_remove_all(prm_file, ".PRM")) |>
  dplyr::select(-prm_file) |>
  dplyr::left_join(grid_sf) |>
  sf::st_as_sf()
```

`Y_dry` is dry-matter yield in ton/ha and `Year1` the season’s starting
year. Check `OUTP/ListProjectsLoaded.OUT` first if the result looks
incomplete: it reports which `.PRM` files failed to load (missing input
files, bad paths).

Map the result over the grid polygons:

``` r

p <- ggplot2::ggplot() +
  ggplot2::geom_sf(data = yield_sf, ggplot2::aes(fill = Y_dry)) +
  scico::scale_fill_scico(
    palette = "lajolla",
    name    = "Yield (ton/ha)",
    limits  = c(0, 3),
    breaks  = c(0.0, 0.5, 1.0, 1.5, 2.0, 2.5, 3.0),
    guide   = ggplot2::guide_colorbar(
      barwidth       = grid::unit(4, "cm"),
      barheight      = grid::unit(0.4, "cm"),
      title.position = "top",
      title.hjust    = 0
    )
  ) +
  ggspatial::annotation_scale() +
  ggspatial::annotation_north_arrow(
    location    = "tr",
    which_north = "true",
    height      = grid::unit(1, "cm"),
    width       = grid::unit(1, "cm"),
    style       = ggspatial::north_arrow_nautical()
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(legend.position = "bottom")

ggplot2::ggsave("gridded_yield.png", p, width = 8, height = 5, dpi = 300)
```

With several seasons per cell (a multi-year climate grid, see Appendix
A), summarise before mapping — otherwise `geom_sf()` draws one polygon
per season on top of itself:

``` r

yield_mean_sf <- yield_sf |>
  dplyr::group_by(station) |>
  dplyr::summarise(Y_dry = mean(Y_dry, na.rm = TRUE))
```

------------------------------------------------------------------------

## Reading input files back into R

All climate and calendar input files can be read back into tidy data
frames for inspection, post-processing, or visualisation.

``` r

# Climate inputs
read_climate("CLIMATE/grid_001.CLI") # master file + all data
read_plu("CLIMATE/grid_001.PLU")
read_tnx("CLIMATE/grid_001.Tnx")
read_eto("CLIMATE/grid_001.ETo")     # alias: read_et0()

# Onset calendar (Step 6)
read_cal("CAL/grid_001.CAL")

# Onset dates actually used by the .PRM files
find_onset(site_name = "grid_001", cal_path = "CAL/")
```

------------------------------------------------------------------------

## Summary of generated files

| Folder | Files | Description |
|----|----|----|
| `CLIMATE/` | `grid_XXX.PLU/Tnx/ETo/CLI` | AquaCrop climate files (also the site registry for batch writers) |
| `CROP/` | `maize.CRO` | Crop parameters |
| `SOIL/` | `grid_XXX.SOL`, `.SW0`, `.GWT` | Soil profile, initial water, groundwater table |
| `MANAGEMENT/` | `grid_XXX.MAN`, `grid_XXX.IRR` | Field management + irrigation (optional) |
| `CAL/` | `grid_XXX.CAL` | Rainfall-onset calendars |
| `SIMUL/` | `AggregationResults.SIM` | Output aggregation settings |
| `PARAM/` | `grid_XXX.PPn` | Program parameters, optional (FAO defaults otherwise) |
| `LIST/` | `grid_XXX.PRM`, `ListProjects.txt` | Simulation project files + run list |
| `OUTP/` | `grid_XXXPRMseason.OUT`, `ListProjectsLoaded.OUT` | Seasonal outputs per project + load report |

------------------------------------------------------------------------

## Key functions reference

| File type | Single-site writer | Batch writer | Reader |
|----|----|----|----|
| Climate (all) | [`write_climate()`](https://mwaongo.github.io/aquacropr/reference/write_climate.md) | — | [`read_climate()`](https://mwaongo.github.io/aquacropr/reference/read_cli.md) |
| Rainfall | [`write_plu()`](https://mwaongo.github.io/aquacropr/reference/write_plu.md) | — | [`read_plu()`](https://mwaongo.github.io/aquacropr/reference/read_plu.md) |
| Temperature | [`write_tnx()`](https://mwaongo.github.io/aquacropr/reference/write_tnx.md) | — | [`read_tnx()`](https://mwaongo.github.io/aquacropr/reference/read_tnx.md) |
| Reference ET | [`write_eto()`](https://mwaongo.github.io/aquacropr/reference/write_eto.md) | — | [`read_eto()`](https://mwaongo.github.io/aquacropr/reference/read_eto.md) |
| Crop | [`write_cro()`](https://mwaongo.github.io/aquacropr/reference/write_cro.md) | — | — |
| Soil profile | [`write_sol()`](https://mwaongo.github.io/aquacropr/reference/write_sol.md) | [`write_sol_batch()`](https://mwaongo.github.io/aquacropr/reference/write_sol_batch.md) | — |
| Groundwater | [`write_gwt()`](https://mwaongo.github.io/aquacropr/reference/write_gwt.md) | [`write_gwt_batch()`](https://mwaongo.github.io/aquacropr/reference/write_gwt_batch.md) | — |
| Management | [`write_man()`](https://mwaongo.github.io/aquacropr/reference/write_man.md) | [`write_man_batch()`](https://mwaongo.github.io/aquacropr/reference/write_man_batch.md) | — |
| Irrigation | [`write_irr()`](https://mwaongo.github.io/aquacropr/reference/write_irr.md) | [`write_irr_batch()`](https://mwaongo.github.io/aquacropr/reference/write_irr_batch.md) | — |
| Irrigation schedule | [`create_irr_schedule()`](https://mwaongo.github.io/aquacropr/reference/create_irr_schedule.md) | — | — |
| Onset calendar | [`write_cal()`](https://mwaongo.github.io/aquacropr/reference/write_cal.md) | [`write_cal_batch()`](https://mwaongo.github.io/aquacropr/reference/write_cal_batch.md) | [`read_cal()`](https://mwaongo.github.io/aquacropr/reference/read_cal.md) |
| Program parameters | [`write_ppn()`](https://mwaongo.github.io/aquacropr/reference/write_ppn.md) | — | — |
| Simulation settings | [`write_sim()`](https://mwaongo.github.io/aquacropr/reference/write_sim.md) | — | — |
| Project file | [`write_prm()`](https://mwaongo.github.io/aquacropr/reference/write_prm.md) | [`write_prm_batch()`](https://mwaongo.github.io/aquacropr/reference/write_prm_batch.md) | — |
| Seasonal output | — | — | [`read_season_out()`](https://mwaongo.github.io/aquacropr/reference/read_season_out.md) |

------------------------------------------------------------------------

## Next

**[Sowing
Dates](https://mwaongo.github.io/aquacropr/articles/04-sowing-dates.md)**
goes into the one step this pipeline treats as a single line, Step 6:
the seven rainfall criteria and four thermal ones behind
[`write_cal_batch()`](https://mwaongo.github.io/aquacropr/reference/write_cal_batch.md),
what each takes as a threshold, and how to add a criterion of your own
without touching the rest of the workflow.

The appendix below is optional: it covers building your own grid when
the bundled one does not fit the region, resolution, or period you need.

------------------------------------------------------------------------

## Appendix A — Rebuilding the grid from raw inputs

The bundled dataset covers Burkina Faso at 0.25° for 2020. This appendix
shows the preprocessing that produced it, so you can target another
region, resolution, or period. None of it is `aquacropr` functionality —
it is ordinary `terra`/`sf` code, plus
[`st_grid()`](https://mwaongo.github.io/aquacropr/reference/st_grid.md)
from the package — and the raw inputs (ERA5 NetCDFs and the HWSD raster,
~1 GB) are **not** shipped with the package.

Expected raw layout:

    RAWDATA/
    ├── climate/                 # Raw ERA5 NetCDF files
    │   ├── BF_PCP_day.nc
    │   ├── BF_TX_day.nc
    │   ├── BF_TN_day.nc
    │   └── BF_ETO_day.nc
    ├── soil/
    │   └── hwsd_wa_usda_all_layers.tif
    └── shapefiles/
        └── bfa_admbnda_adm0_igb_20200323.shp
    DATA/                        # outputs of this appendix
    ├── climate/
    ├── soil/
    └── shapefiles/

``` r

library(tidyverse)
library(terra)
library(sf)
library(tidyterra)
```

### A.1 Climate preprocessing

ERA5 data are provided in NetCDF format at **0.25°** (~28 km). Clip the
rasters to the national boundary, build the simulation grid, and export
a tidy CSV in the same shape as `grid/climate_grid.csv`.

``` r

shp <- st_read("RAWDATA/shapefiles/bfa_admbnda_adm0_igb_20200323.shp")
```

A generic function processes all four variables identically: read the
NetCDF, clip to the shapefile extent, mask pixels outside the boundary,
write a GeoTIFF.

``` r

process_raster <- function(var_name, shp) {
  input_file  <- sprintf("RAWDATA/climate/BF_%s_day.nc", var_name)
  output_file <- sprintf("DATA/climate/BF_%s_day_msk.tif", var_name)

  rast(input_file) |>
    crop(shp) |>
    mask(mask = shp) |>
    writeRaster(filename = output_file, overwrite = TRUE)

  message(sprintf("v %s processed", var_name))
}

walk(
  .x = c("PCP", "TX", "TN", "ETO"),
  .f = process_raster,
  shp = shp
)
```

> **ERA5 units:** `PCP` (`tp`) and `ETO` (`evspsblpot`) are in m/day in
> raw ERA5 — multiply by 1000 to obtain mm/day. Temperature variables
> (`t2m`) should already be in °C in the provided NetCDF files.

#### Build the simulation grid

Valid pixel coordinates from the masked TX raster define grid cell
centres. Each pixel becomes an `sf` point identified by a station name
(`grid_001`, `grid_002`, …).

``` r

pts <- rast("DATA/climate/BF_TX_day_msk.tif") |>
  as_tibble(xy = TRUE) |>
  drop_na() |>
  select(x, y) |>
  mutate(station = sprintf("grid_%03d", 1:nrow(.))) |>
  st_as_sf(coords = c("x", "y"), crs = 4326)

# Square grid at 0.25° (ERA5 resolution)
pts_grid <- st_grid(x = pts, cellsize = 0.25, square = TRUE)

write_sf(pts_grid, "DATA/shapefiles/pts_grid.shp")
```

Visualise the grid over the country boundary:

``` r

ggplot() +
  geom_sf(data = pts_grid) +
  geom_sf(data = pts) +
  geom_sf(data = shp, fill = NA, color = "red", lwd = 0.5) +
  coord_sf() +
  labs(
    title    = "ERA5 Grid (0.25 deg) - Burkina Faso",
    subtitle = sprintf("%d simulation cells", nrow(pts))
  )
```

![](figures/grids_bf.png)

#### Clip the grid to the national boundary

[`st_grid()`](https://mwaongo.github.io/aquacropr/reference/st_grid.md)
builds a *square* cell centred on every point, so cells along the border
extend past the actual national outline. Clip the cell polygons (not the
centre points, which are already inside the boundary because they came
from the masked raster) against `shp`, and save as a single-file
GeoPackage — this is how `grid/grids0p25.gpkg` was made:

``` r

grid_bfa <- sf::st_read("DATA/shapefiles/pts_grid.shp")

grid_bfa_clip <- sf::st_intersection(grid_bfa, shp) |>
  dplyr::select(station)

sf::write_sf(grid_bfa_clip, "DATA/shapefiles/grids0p25.gpkg")
```

> [`st_intersection()`](https://r-spatial.github.io/sf/reference/geos_binary_ops.html)
> warns
> `attribute variables are assumed to be spatially constant throughout all geometries`
> — expected here, since `station` is a per-cell identifier, not a field
> that varies continuously in space. From this point on, the clipped
> GeoPackage, not `pts_grid.shp`, is the grid used downstream.

#### Build the climate data frame

Each raster is pivoted to long format; band indices map to actual dates.
Adjust the date sequence to the period your NetCDFs cover.

``` r

dates <- seq.Date(
  from = as.Date("2020-01-01"),
  to   = as.Date("2020-12-31"),
  by   = 1
)
```

``` r

pivot_raster <- function(tif_path, value_name, prefix_to_remove) {
  rast(tif_path) |>
    as_tibble(xy = TRUE) |>
    drop_na() |>
    mutate(station = sprintf("grid_%03d", 1:nrow(.)), .after = y) |>
    pivot_longer(
      cols      = -c(station, x, y),
      names_to  = "date",
      values_to = value_name
    ) |>
    mutate(
      date  = str_remove_all(date, prefix_to_remove),
      date  = dates[as.numeric(date)],
      year  = year(date),
      month = month(date),
      day   = day(date),
      .after = date
    ) |>
    select(-c(x, y, date))
}
```

Apply to each variable and join:

``` r

tn_df  <- pivot_raster("DATA/climate/BF_TN_day_msk.tif",  "tmin", "t2m_")
tx_df  <- pivot_raster("DATA/climate/BF_TX_day_msk.tif",  "tmax", "t2m_")
pcp_df <- pivot_raster("DATA/climate/BF_PCP_day_msk.tif", "rain", "tp_")
eto_df <- pivot_raster("DATA/climate/BF_ETO_day_msk.tif", "et0",  "evspsblpot_")

weather_df <- left_join(tn_df, tx_df) |>
  left_join(pcp_df) |>
  left_join(eto_df)

weather_df |>
  mutate(across(5:8, \(x) round(x, 1))) |>
  write_csv("DATA/climate/climate_grid.csv")
```

The result has the same columns as `grid/climate_grid.csv`, so Step 2
works unchanged — swap the
[`system.file()`](https://rdrr.io/r/base/system.file.html) call for your
own path.

### A.2 Soil properties extraction

Soil data come from the **HWSD** (Harmonized World Soil Database),
pre-processed as USDA textural class codes (1–12) for West Africa.

**`num_to_usda(texture, to)`** converts an HWSD numeric code (1–12) to
one of three text formats:

| `to` argument | Output example       | Typical use case                  |
|---------------|----------------------|-----------------------------------|
| `"abr"`       | `"Lo"`, `"Sa"`       | AquaCrop input files              |
| `"name"`      | `"loam"`, `"sand"`   | English reports                   |
| `"name_fr"`   | `"limon"`, `"sable"` | French bulletins for stakeholders |

``` r

num_to_usda <- function(texture = 1, to = "abr") {
  if (to == "abr") {
    dplyr::case_when(
      texture == 1  ~ "Cl",     texture == 2  ~ "SiCl",
      texture == 3  ~ "SaCl",   texture == 4  ~ "ClLo",
      texture == 5  ~ "SiClLo", texture == 6  ~ "SaClLo",
      texture == 7  ~ "Lo",     texture == 8  ~ "SiLo",
      texture == 9  ~ "SaLo",   texture == 10 ~ "Si",
      texture == 11 ~ "LoSa",   texture == 12 ~ "Sa",
      .default = NA_character_
    )
  } else if (to == "name_fr") {
    dplyr::case_when(
      texture == 1  ~ "argile",             texture == 2  ~ "argile limoneuse",
      texture == 3  ~ "argile sableuse",    texture == 4  ~ "limon argileux",
      texture == 5  ~ "limon argileux fin", texture == 6  ~ "limon argilo-sableux",
      texture == 7  ~ "limon",              texture == 8  ~ "limon fin",
      texture == 9  ~ "limon sableux",      texture == 10 ~ "limon tres fin",
      texture == 11 ~ "sable limoneux",     texture == 12 ~ "sable",
      .default = NA_character_
    )
  } else {
    dplyr::case_when(
      texture == 1  ~ "clay",            texture == 2  ~ "silty clay",
      texture == 3  ~ "sandy clay",      texture == 4  ~ "clay loam",
      texture == 5  ~ "silty clay loam", texture == 6  ~ "sandy clay loam",
      texture == 7  ~ "loam",            texture == 8  ~ "silty loam",
      texture == 9  ~ "sandy loam",      texture == 10 ~ "silt",
      texture == 11 ~ "loamy sand",      texture == 12 ~ "sand",
      .default = NA_character_
    )
  }
}
```

**`.get_mode(x)`** returns the dominant (modal) texture value within a
grid cell; ties are broken by returning the first encountered value.

``` r

.get_mode <- function(x, ...) {
  u   <- unique(x)
  tab <- tabulate(match(x, u))
  m   <- u[tab == max(tab, ...)]
  if (length(m) > 1L) m <- m[1]
  return(m)
}
```

Extraction and export:

``` r

grid_shp <- read_sf("DATA/shapefiles/grids0p25.gpkg")

soilc   <- rast("RAWDATA/soil/hwsd_wa_usda_all_layers.tif") |> crop(grid_shp)
soil_df <- terra::extract(soilc, grid_shp, fun = .get_mode)

soil_df2 <- grid_shp |>
  bind_cols(soil_df) |>
  relocate(geometry, .after = everything()) |>
  st_drop_geometry() |>
  select(-ID) |>
  mutate_if(is.double, num_to_usda, to = "name") |>
  pivot_longer(
    cols      = -station,
    names_to  = "thickness",
    values_to = "texture"
  ) |>
  mutate(
    thickness = ifelse(thickness %in% c("D6", "D7"), 0.5, 0.2),
    cn  = 46,
    rew = 5
  )

write_csv(soil_df2, "DATA/soil/soil_grid.csv")
```

> **HWSD layer depths:** Layers D6 and D7 are assigned 0.5 m thickness;
> all other layers are 0.2 m. This controls the soil profile depth fed
> to AquaCrop.

The result has the same columns as `grid/soil_grid.csv`, so Step 4 works
unchanged.

------------------------------------------------------------------------

## Session information

``` r

sessionInfo()
```

    #> R version 4.6.2 (2026-10-29)
    #> Platform: x86_64-pc-linux-gnu
    #> Running under: Ubuntu 26.04.1 LTS
    #> 
    #> Matrix products: default
    #> BLAS:   /usr/lib/x86_64-linux-gnu/openblas-pthread/libblas.so.3 
    #> LAPACK: /usr/lib/x86_64-linux-gnu/openblas-pthread/libopenblasp-r0.3.32.so;  LAPACK version 3.12.0
    #> 
    #> locale:
    #>  [1] LC_CTYPE=C.UTF-8       LC_NUMERIC=C           LC_TIME=C.UTF-8       
    #>  [4] LC_COLLATE=C.UTF-8     LC_MONETARY=C.UTF-8    LC_MESSAGES=C.UTF-8   
    #>  [7] LC_PAPER=C.UTF-8       LC_NAME=C              LC_ADDRESS=C          
    #> [10] LC_TELEPHONE=C         LC_MEASUREMENT=C.UTF-8 LC_IDENTIFICATION=C   
    #> 
    #> time zone: UTC
    #> tzcode source: system (glibc)
    #> 
    #> attached base packages:
    #> [1] stats     graphics  grDevices utils     datasets  methods   base     
    #> 
    #> other attached packages:
    #> [1] aquacropr_0.3.0
    #> 
    #> loaded via a namespace (and not attached):
    #>  [1] utf8_1.2.6         rappdirs_0.3.4     sass_0.5.0         generics_0.1.4    
    #>  [5] class_7.3-24       KernSmooth_2.23-27 stringi_1.8.9      hms_1.1.4         
    #>  [9] digest_0.6.39      magrittr_2.0.5     grid_4.6.2         evaluate_1.0.5    
    #> [13] timechange_0.4.0   fastmap_1.2.0      jsonlite_2.0.0     e1071_1.7-17      
    #> [17] DBI_1.4.0          purrr_1.2.2        textshaping_1.1.0  jquerylib_0.1.4   
    #> [21] cli_3.6.6          crayon_1.5.3       rlang_1.3.0        units_1.0-1       
    #> [25] bit64_4.8.6        withr_3.0.3        cachem_1.1.0       yaml_2.3.12       
    #> [29] otel_0.3.0         parallel_4.6.2     tools_4.6.2        tzdb_0.5.0        
    #> [33] dplyr_1.2.1        vctrs_0.7.3        R6_2.6.1           proxy_0.4-29      
    #> [37] lifecycle_1.0.5    lubridate_1.9.5    classInt_0.4-11    snakecase_0.11.1  
    #> [41] stringr_1.6.0      bit_4.6.0          fs_2.1.0           vroom_1.7.1       
    #> [45] ragg_1.5.2         janitor_2.2.1      pkgconfig_2.0.3    desc_1.4.3        
    #> [49] pkgdown_2.2.1      pillar_1.11.1      bslib_0.12.0       Rcpp_1.1.2        
    #> [53] glue_1.8.1         sf_1.1-4           systemfonts_1.3.5  xfun_0.63         
    #> [57] tibble_3.3.1       tidyselect_1.2.1   knitr_1.52         htmltools_0.5.9   
    #> [61] rmarkdown_2.32     readr_2.2.0        compiler_4.6.2
