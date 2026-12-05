# 2. Single-Station Crop Simulations Using aquacropr

**Workflow series:** [1. Getting
started](https://mwaongo.github.io/aquacropr/articles/01-getting-started.md)
→ 2. Single station (this article) → [3. Regional
grid](https://mwaongo.github.io/aquacropr/articles/03-regional-grid.md)
→ [4. Sowing
dates](https://mwaongo.github.io/aquacropr/articles/04-sowing-dates.md)

## Overview

This vignette runs a complete **AquaCrop** simulation for **one
station**, from an empty folder to a yield time series, using the
`weather` dataset bundled with `aquacropr` — 30 years (1976–2005) of
daily records for the fictional *Wakanda* station. Nothing needs to be
downloaded.

It is the natural starting point: every file AquaCrop needs is written
by a single-site writer, one call at a time, so you can open each file
and see what it contains. The next article scales this same sequence to
a 427-cell grid without changing its shape.

The workflow:

1.  **Project setup** —
    [`init_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/init_aquacrop.md)
2.  **Climate** —
    [`write_climate()`](https://mwaongo.github.io/aquacropr/reference/write_climate.md)
3.  **Crop** —
    [`write_cro()`](https://mwaongo.github.io/aquacropr/reference/write_cro.md)
4.  **Soil and groundwater** —
    [`write_sol()`](https://mwaongo.github.io/aquacropr/reference/write_sol.md),
    [`write_gwt()`](https://mwaongo.github.io/aquacropr/reference/write_gwt.md)
5.  **Field management** —
    [`write_man()`](https://mwaongo.github.io/aquacropr/reference/write_man.md)
6.  **Sowing calendar** —
    [`write_cal()`](https://mwaongo.github.io/aquacropr/reference/write_cal.md)
7.  **Program parameters** —
    [`write_ppn()`](https://mwaongo.github.io/aquacropr/reference/write_ppn.md)
8.  **Project master file** —
    [`write_prm()`](https://mwaongo.github.io/aquacropr/reference/write_prm.md)
9.  **Run** —
    [`run_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/run_aquacrop.md)
10. **Read and plot yields** —
    [`read_season_out()`](https://mwaongo.github.io/aquacropr/reference/read_season_out.md)

### The `weather` dataset

``` r

library(aquacropr)

data("weather")
dim(weather)
```

    #> [1] 10958     8

``` r

head(weather, 3)
```

    #> # A tibble: 3 × 8
    #>   station  year month   day  tmin  tmax  rain   et0
    #>   <chr>   <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
    #> 1 wakanda  1976     1     1   8.9  28.2     0   5.7
    #> 2 wakanda  1976     1     2   8.6  28       0   5.9
    #> 3 wakanda  1976     1     3  12    26.5     0   6.9

``` r

range(weather$year)
```

    #> [1] 1976 2005

| Column  | Unit   | Description                   |
|---------|--------|-------------------------------|
| station | —      | Station name (`wakanda`)      |
| year    | —      | Year (1976–2005)              |
| month   | —      | Month                         |
| day     | —      | Day                           |
| tmin    | °C     | Daily minimum temperature     |
| tmax    | °C     | Daily maximum temperature     |
| rain    | mm/day | Daily rainfall                |
| et0     | mm/day | Penman-Monteith reference ETo |

Your own data only needs these columns to go through the same pipeline;
the column names are configurable via
[`write_climate()`](https://mwaongo.github.io/aquacropr/reference/write_climate.md)’s
`var_name_*` arguments.

### Required packages

``` r

pkgs <- c("mwaongo/aquacropr", "dplyr", "ggplot2", "ggpubr", "scales")
pkg_names <- basename(pkgs) # "aquacropr" from "mwaongo/aquacropr"
to_install <- pkgs[!pkg_names %in% rownames(installed.packages())]
pak::pak(to_install)

library(aquacropr)
```

`ggplot2`, `ggpubr`, and `scales` are only needed for the figure in Step
10.

------------------------------------------------------------------------

## Step 1 — Project setup

[`init_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/init_aquacrop.md)
creates the standard AquaCrop folder structure and installs the official
FAO binary for your operating system. Run it once per project.

``` r

init_aquacrop(path = "~/aquacrop-wakanda", version = "7.2")

setwd("~/aquacrop-wakanda")
```

    aquacrop-wakanda/
    ├── aquacrop       # FAO binary
    ├── CLIMATE/       # .PLU .Tnx .ETo .CLI   (Step 2)
    ├── CROP/          # .CRO                  (Step 3)
    ├── SOIL/          # .SOL .SW0 .GWT        (Step 4)
    ├── MANAGEMENT/    # .MAN                  (Step 5)
    ├── CAL/           # .CAL                  (Step 6)
    ├── SIMUL/         # .SIM output settings  (Step 7)
    ├── PARAM/         # .PPn, optional        (Step 7)
    ├── LIST/          # .PRM + ListProjects.txt (Step 8)
    ├── OUTP/          # outputs               (Step 9)
    └── OBS/

[`init_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/init_aquacrop.md)
does **not** change the R session’s working directory — that is what
[`setwd()`](https://rdrr.io/r/base/getwd.html) above is for. Every
relative path below (`CLIMATE/`, `SOIL/`, `OUTP/`) assumes you are at
the project root. In an interactive RStudio session the default
`use_rproject = TRUE` also writes an `.Rproj` file; pass
`use_rproject = FALSE` when the pipeline is a plain script. [Getting
started](https://mwaongo.github.io/aquacropr/articles/01-getting-started.md)
covers version pinning, binary caching, and reinitialisation.

------------------------------------------------------------------------

## Step 2 — Climate files (`.PLU`, `.Tnx`, `.ETo`, `.CLI`)

[`write_climate()`](https://mwaongo.github.io/aquacropr/reference/write_climate.md)
writes all four AquaCrop climate files in one call. It takes the site
name from the `station` column, so `site_name` can be omitted here.

``` r

data("weather")

write_climate(data = weather)
# → CLIMATE/wakanda.PLU   (rainfall)
# → CLIMATE/wakanda.Tnx   (min/max temperature)
# → CLIMATE/wakanda.ETo   (reference ET)
# → CLIMATE/wakanda.CLI   (master file listing the three above)
```

The call reports the six files and date range it wrote; pass
`quiet = TRUE` to silence it.

**`CLIMATE/` is the registry for the rest of the project.** Every later
step refers to the site by the name of its climate files — and in
[Regional Crop
Simulations](https://mwaongo.github.io/aquacropr/articles/03-regional-grid.md),
the `*_batch()` writers discover their sites by listing this folder.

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

The crop file is named after the crop, not the station: one `.CRO` can
serve any number of sites.

------------------------------------------------------------------------

## Step 4 — Soil and groundwater

The soil takes two files: the profile itself, and the water content
AquaCrop starts its balance from. A water table is a third, optional
file.

### 4.1 Soil profile (`.SOL`) and initial water (`.SW0`)

[`write_sol()`](https://mwaongo.github.io/aquacropr/reference/write_sol.md)
takes the profile layer by layer: `texture`, `thickness` (m), `cn`
(curve number), and `rew` (readily evaporable water, mm) are parallel
vectors, one element per layer. Hydraulic properties are derived from
texture via pedotransfer functions (Saxton & Rawls, 2006).

``` r

write_sol(
  site_name     = "wakanda",
  cn            = c(65, 70),
  rew           = c(7, 5),
  texture       = c("sandy loam", "clay loam"),
  thickness     = c(0.4, 0.6),
  initial_water = "WP",           # wilting point
  salinity      = "very slight"
)
# → SOIL/wakanda.SOL
# → SOIL/wakanda.SW0
```

| Layer | Depth (m) | Texture    | CN  | REW (mm) |
|-------|-----------|------------|-----|----------|
| 1     | 0.0 – 0.4 | sandy loam | 65  | 7        |
| 2     | 0.4 – 1.0 | clay loam  | 70  | 5        |

- `initial_water` accepts `"WP"` (wilting point), `"FC"` (field
  capacity), `"SAT"` (saturation), or a numeric percentage; it drives
  the `.SW0` initial-conditions file written alongside the profile
  (`write_sw0 = FALSE` skips it).
- `salinity` accepts `"none"`, `"very slight"`, `"slight"`,
  `"moderate"`, `"strong"`, `"very strong"`.
- Adjacent layers that share a texture are merged into one AquaCrop
  horizon, so you can pass a finely-sliced profile without inflating the
  file.

### 4.2 Groundwater table (`.GWT`)

`code = 1` is a constant water table: one row giving its depth (m) and
electrical conductivity (dS/m) from `day` onwards. `code = 0` means no
table; `code = 2` takes several rows for a table that varies through the
year.

``` r

write_gwt(
  site_name = "wakanda",
  code      = 1,
  gwt_data  = data.frame(day = 1, depth = 1.50, ecw = 1.6)
)
# → SOIL/wakanda.GWT
```

The `.GWT` file sits in `SOIL/` but is only picked up once
[`write_prm()`](https://mwaongo.github.io/aquacropr/reference/write_prm.md)
is called with `groundwater_path = "SOIL/"` (Step 8). Skip this step and
that argument for a run without a water table.

------------------------------------------------------------------------

## Step 5 — Field management (`.MAN`)

Management is one file per site, and it applies for the whole season:
mulch cover, the evaporation reduction that cover provides, and the soil
fertility level.

``` r

write_man(
  site_name = "wakanda",
  params = list(
    var_05 = 35, # 35% soil fertility level
    var_03 = 30, # 30% mulch cover
    var_04 = 50  # 50% evaporation reduction from mulch
  )
)
# → MANAGEMENT/wakanda.MAN
```

| Parameter | Meaning                              | Value here |
|-----------|--------------------------------------|------------|
| `var_03`  | Mulch cover (%)                      | 30         |
| `var_04`  | Evaporation reduction from mulch (%) | 50         |
| `var_05`  | Soil fertility level (%)             | 35         |

A fertility level of 35% is a deliberately stressed, low-input system —
it is visible in the yields plotted in Step 10.

> **Irrigation.** This run is rainfed. To irrigate, build a schedule
> with
> [`create_irr_schedule()`](https://mwaongo.github.io/aquacropr/reference/create_irr_schedule.md)
> and write it with
> [`write_irr()`](https://mwaongo.github.io/aquacropr/reference/write_irr.md),
> then pass `irrigation_path = "MANAGEMENT/"` to
> [`write_prm()`](https://mwaongo.github.io/aquacropr/reference/write_prm.md).

------------------------------------------------------------------------

## Step 6 — Sowing calendar (`.CAL`)

In rainfed systems the planting date follows the rainy-season onset.
[`write_cal()`](https://mwaongo.github.io/aquacropr/reference/write_cal.md)
records the onset rule; the planting dates themselves are derived from
the station’s own rainfall record later, by
[`find_onset()`](https://mwaongo.github.io/aquacropr/reference/find_onset.md).

``` r

write_cal(
  site_name     = "wakanda",
  onset         = "rainfall",
  window_start  = 121, # search starts at DOY 121 (1 May)
  window_length = 92,  # 92-day search window
  criterion     = 4,   # 10-day rainfall vs 10-day ETo
  preset_value  = 50,  # >= 50% of ETo (criterion 4 is a percentage)
  occurrences   = 1
)
# → CAL/wakanda.CAL
```

Read as: starting 1 May, scan up to 92 days for the first 10-day period
whose rainfall reaches 50% of the 10-day reference ETo; the last day of
that period is the planting date for that year.

> **`preset_value` is not always millimetres.** Criterion 4 is a
> *percentage of ETo*. For the plain “50 mm of cumulative rainfall”
> rule, use `criterion = 1` with `preset_value = 50`. If the criterion
> is never met in a year,
> [`find_onset()`](https://mwaongo.github.io/aquacropr/reference/find_onset.md)
> falls back to the last day of the window (DOY 212 here), so each year
> still gets a planting date — one of these thirty years does exactly
> that.

`onset = "fixed"` (with `fixed_day`) and `onset = "thermal"` are also
available, as are criteria beyond AquaCrop’s own — [Sowing
Dates](https://mwaongo.github.io/aquacropr/articles/04-sowing-dates.md)
lists all seven criteria with their units and the reasoning behind them.

Inspect what the rule yields before simulating anything:

``` r

find_onset(site_name = "wakanda", cal_path = "CAL/")
#>   year onset_doy onset_date
#> 1 1976       147 1976-05-26
#> 2 1977       153 1977-06-02
#> 3 1978       152 1978-06-01
#> 4 1979       130 1979-05-10
#> ...
```

One planting date per year of climate record — 30 here, which is what
makes the run a 30-season time series. Step 8 writes those dates into
the project file; nothing between here and there touches them.

------------------------------------------------------------------------

## Step 7 — Program parameters (`.PPn`)

This step is **optional**: without a `.PPn`, AquaCrop uses the FAO
defaults, and that is what the figure in Step 10 was produced with.
Write one when you need to change a program-level setting — soil
evaporation decline, root expansion, CN adjustment depth, GDD method,
default temperatures, and so on:

``` r

write_ppn(
  site_name = "wakanda",
  args      = list(tmin_default = 15.0, tmax_default = 32.0)
)
# → PARAM/wakanda.PPn
```

Any parameter left out of `args` keeps its AquaCrop default.

> **The file name matters.** AquaCrop reads `PARAM/<project>.PPn`, so
> the file must carry the name of the project that uses it
> (`wakanda.PRM` → `wakanda.PPn`). A `.PPn` placed in another folder, or
> given a generic name, is silently ignored: the run still succeeds,
> with the FAO defaults.
> [`write_ppn()`](https://mwaongo.github.io/aquacropr/reference/write_ppn.md)
> writes to `PARAM/` by default.

[`write_sim()`](https://mwaongo.github.io/aquacropr/reference/write_sim.md),
by contrast, is read from `SIMUL/` and controls what the run reports:
`write_sim(code = 0)` asks for seasonal totals only, `code = 1`/`2`/`3`
adds daily, 10-daily, or monthly intermediates (collected by
`read_season_out(intermediate = TRUE)`), and
`write_sim(code = c(1, 2), what = "DailyResults")` requests daily output
files for the water balance and crop development.

------------------------------------------------------------------------

## Step 8 — Project master file (`.PRM`)

The `.PRM` ties the station’s climate, soil, groundwater, management,
and calendar together with the crop file, and is what AquaCrop actually
runs.

``` r

write_prm(
  site_name        = "wakanda",
  crop_name        = "maize",
  calendar_path    = "CAL/",  # onset calendar from Step 6
  groundwater_path = "SOIL/"  # .GWT from Step 4.2
)
# → LIST/wakanda.PRM
# → LIST/ListProjects.txt
```

What happens here:

- `calendar_path` makes
  [`write_prm()`](https://mwaongo.github.io/aquacropr/reference/write_prm.md)
  call
  [`find_onset()`](https://mwaongo.github.io/aquacropr/reference/find_onset.md)
  internally, writing one simulation run per year with that year’s own
  onset-derived planting date — 30 runs for this station.
- `crop_duration` is left `NULL`, so the growing-season length is read
  from `CROP/maize.CRO` rather than hard-coded.
- `LIST/ListProjects.txt` is rebuilt from the `.PRM` files present — the
  list the AquaCrop standalone binary reads to decide what to run. Pass
  `update_list = FALSE` to skip it.
- Paths left at `NULL` (`irrigation_path`, `offseason_path`, `obs_path`)
  are written as `(None)` in the project file.

**Fixed planting date instead of onset.** Drop `calendar_path` and give
a schedule — one row per season:

``` r

plsch <- data.frame(year = 1976:2005, planting_doy = 161) # 10 June

write_prm(
  site_name         = "wakanda",
  crop_name         = "maize",
  planting_schedule = plsch,
  groundwater_path  = "SOIL/"
)
```

------------------------------------------------------------------------

## Step 9 — Running the simulation

Everything the binary needs is now on disk, listed by the project file:

``` r

run_aquacrop()
#> Running AquaCrop in ~/aquacrop-wakanda
#> AquaCrop completed successfully.
#> Results written to OUTP/.
```

[`run_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/run_aquacrop.md)
calls the binary installed in Step 1 against the projects listed in
`LIST/`. A single station over 30 years runs in seconds. `OUTP/` then
holds:

| File                     | Contents                                      |
|--------------------------|-----------------------------------------------|
| `wakandaPRMseason.OUT`   | Seasonal totals, one row per simulated season |
| `ListProjectsLoaded.OUT` | Which `.PRM` files loaded, and why any failed |
| `AllDone.OUT`            | Run completion marker                         |

------------------------------------------------------------------------

## Step 10 — Reading and plotting yields

[`read_season_out()`](https://mwaongo.github.io/aquacropr/reference/read_season_out.md)
parses the seasonal output into a tidy data frame — 40 columns covering
the water balance (`Rain`, `ETo`, `Runoff`, `E`, `Tr`), the stresses
(`FertStr`, `TempStr`, `ExpStr`, `StoStr`), and the outcome (`BioMass`,
`HI`, `Y_dry`, `Y_fresh`, `WPet`). One row per season, here 30.

``` r

yield <- read_season_out("OUTP/wakandaPRMseason.OUT") |>
  dplyr::select(Year1, Y_dry)

mean_yield <- mean(yield$Y_dry)
```

`Y_dry` is dry-matter yield in ton/ha and `Year1` the season’s starting
year. Pass `intermediate = TRUE` to also get the 10-daily or monthly
rows as a second data frame, when
[`write_sim()`](https://mwaongo.github.io/aquacropr/reference/write_sim.md)
requested them.

``` r

library(ggplot2)

p <- ggplot(data = yield, aes(x = Year1, y = Y_dry)) +
  geom_line(color = "blue") +
  geom_point(color = "firebrick") +
  geom_hline(yintercept = mean_yield, linetype = "dashed") +
  scale_x_continuous("Year", breaks = scales::pretty_breaks()) +
  scale_y_continuous("Yield (ton/ha)", breaks = scales::pretty_breaks()) +
  ggpubr::theme_classic2()

ggsave("station_yield.png", p, width = 8, height = 5, dpi = 300)
```

![](figures/station_yield.png)

The dashed line is the 30-year mean, 0.85 ton/ha. Ten of the thirty
seasons yield nothing at all: with 35% soil fertility, rainfed water
supply, and a planting date pinned to the rainfall onset, a late or
broken season fails outright. Those years are visible in the full output
as a harvest index of `-9.9` and a `Cycle` of `-9` — AquaCrop’s
no-harvest markers — and they are the point of running 30 seasons rather
than one: the inter-annual spread, not the mean, is the result.

To separate water stress from fertility stress, keep the stress columns:

``` r

read_season_out("OUTP/wakandaPRMseason.OUT") |>
  dplyr::select(Year1, Rain, Cycle, FertStr, ExpStr, StoStr, Brelative, Y_dry)
```

------------------------------------------------------------------------

## Inspecting the input files

Every climate and calendar file can be read back into a tidy data frame
— useful for checking that what AquaCrop received is what you meant to
write.

``` r

read_climate("CLIMATE/wakanda.CLI") # master file + all data
read_plu("CLIMATE/wakanda.PLU")
read_tnx("CLIMATE/wakanda.Tnx")
read_eto("CLIMATE/wakanda.ETo")     # alias: read_et0()
read_cal("CAL/wakanda.CAL")
```

------------------------------------------------------------------------

## Summary of generated files

| Folder | File | Written by |
|----|----|----|
| `CLIMATE/` | `wakanda.PLU/.Tnx/.ETo/.CLI` | [`write_climate()`](https://mwaongo.github.io/aquacropr/reference/write_climate.md) |
| `CROP/` | `maize.CRO` | [`write_cro()`](https://mwaongo.github.io/aquacropr/reference/write_cro.md) |
| `SOIL/` | `wakanda.SOL`, `wakanda.SW0` | [`write_sol()`](https://mwaongo.github.io/aquacropr/reference/write_sol.md) |
| `SOIL/` | `wakanda.GWT` | [`write_gwt()`](https://mwaongo.github.io/aquacropr/reference/write_gwt.md) |
| `MANAGEMENT/` | `wakanda.MAN` | [`write_man()`](https://mwaongo.github.io/aquacropr/reference/write_man.md) |
| `CAL/` | `wakanda.CAL` | [`write_cal()`](https://mwaongo.github.io/aquacropr/reference/write_cal.md) |
| `PARAM/` | `wakanda.PPn` (optional) | [`write_ppn()`](https://mwaongo.github.io/aquacropr/reference/write_ppn.md) |
| `LIST/` | `wakanda.PRM`, `ListProjects.txt` | [`write_prm()`](https://mwaongo.github.io/aquacropr/reference/write_prm.md) |
| `OUTP/` | `wakandaPRMseason.OUT` | [`run_aquacrop()`](https://mwaongo.github.io/aquacropr/reference/run_aquacrop.md) |

------------------------------------------------------------------------

## From one station to many

The regional pipeline is this one with each writer swapped for its batch
counterpart. The batch versions discover their sites by listing the
`.CLI` files in `CLIMATE/`, which is why they take `site_name = NULL`.

| Step | Single station | Many stations |
|----|----|----|
| Climate | `write_climate(data)` | `purrr::walk(split_data, write_climate)` |
| Crop | [`write_cro()`](https://mwaongo.github.io/aquacropr/reference/write_cro.md) | [`write_cro()`](https://mwaongo.github.io/aquacropr/reference/write_cro.md) (unchanged — one file serves all) |
| Soil | [`write_sol()`](https://mwaongo.github.io/aquacropr/reference/write_sol.md) | `write_sol_batch(site_name = NULL, params = ...)` |
| Groundwater | [`write_gwt()`](https://mwaongo.github.io/aquacropr/reference/write_gwt.md) | `write_gwt_batch(site_name = NULL)` |
| Management | [`write_man()`](https://mwaongo.github.io/aquacropr/reference/write_man.md) | `write_man_batch(site_name = NULL)` |
| Calendar | [`write_cal()`](https://mwaongo.github.io/aquacropr/reference/write_cal.md) | `write_cal_batch(params = <data.frame>)` |
| Project file | [`write_prm()`](https://mwaongo.github.io/aquacropr/reference/write_prm.md) | `write_prm_batch(site_name = NULL)` |
| Outputs | one `*PRMseason.OUT` | one `*PRMseason.OUT` per project |

**Next: [Regional Crop
Simulations](https://mwaongo.github.io/aquacropr/articles/03-regional-grid.md)**
— this sequence over 427 grid cells, on the climate, soil, and grid data
bundled with the package, ending in a yield map.

For the calendar step in more depth — the seven rainfall criteria, the
four thermal ones, and how to add your own — see [Sowing
Dates](https://mwaongo.github.io/aquacropr/articles/04-sowing-dates.md).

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
    #> [21] cli_3.6.6          rlang_1.3.0        units_1.0-1        withr_3.0.3       
    #> [25] cachem_1.1.0       yaml_2.3.12        otel_0.3.0         tools_4.6.2       
    #> [29] tzdb_0.5.0         dplyr_1.2.1        vctrs_0.7.3        R6_2.6.1          
    #> [33] proxy_0.4-29       lifecycle_1.0.5    lubridate_1.9.5    classInt_0.4-11   
    #> [37] snakecase_0.11.1   stringr_1.6.0      fs_2.1.0           ragg_1.5.2        
    #> [41] janitor_2.2.1      pkgconfig_2.0.3    desc_1.4.3         pkgdown_2.2.1     
    #> [45] pillar_1.11.1      bslib_0.12.0       Rcpp_1.1.2         glue_1.8.1        
    #> [49] sf_1.1-4           systemfonts_1.3.5  xfun_0.63          tibble_3.3.1      
    #> [53] tidyselect_1.2.1   knitr_1.52         htmltools_0.5.9    rmarkdown_2.32    
    #> [57] readr_2.2.0        compiler_4.6.2
