# aquacropr (development version)

## Bug fixes

- `write_ppn()` now writes to `PARAM/` by default, not `SIMUL/`. AquaCrop only
  reads program parameters from `PARAM/<project>.PPn`; a `.PPn` written to
  `SIMUL/` was ignored without any error, so the run silently fell back to the
  FAO defaults. Verified by simulation: the same non-default parameters change
  the yields when the file is in `PARAM/` and have no effect from `SIMUL/`.
  The file must also be named after the project that uses it -- a generic name
  such as `default.PPn` is ignored wherever it sits.
- `read_season_out()` returns the `RunNr` column again. It was parsed as an
  integer, as documented, and then dropped with the rest of the first column,
  so the returned frame never contained it. Other columns are unaffected;
  intermediate rows, which carry no run number, get `NA`.
- `read_season_out(intermediate = TRUE)` returns `NULL` for `$intermediate`
  with the documented warning when the file holds no 10-daily or monthly rows.
  It previously returned an empty 0 x 0 tibble and never warned, because the
  `NULL` was coerced before the check that looks for it.
- `write_ppn()` no longer doubles the separator in the path it returns. On the
  default `path = "PARAM/"` it handed back `PARAM//<site>.PPn`, because it was
  the only writer building its path with `file.path()` instead of the
  `.add_trailing_slash()` helper the other fourteen go through. The file was
  always written to the right place; only the returned string, which is
  documented and meant to be reused, was malformed.
- `st_grid()` walks its input with `seq_len(nrow(x))` instead of `1:nrow(x)`,
  which counts backwards over an empty input rather than doing nothing.
- `write_sim()`, `write_prm()` and the internal list writer no longer double
  the separator in the path they return, the same defect fixed in
  `write_ppn()`: all four composed a path that already ended in `/` with
  `file.path()`. They go through `.add_trailing_slash()` now, like the other
  writers. The files were always written to the right place.

## Project files

- `write_prm()` and `write_prm_batch()` now refresh `LIST/ListProjects.txt`
  after writing. The file is rebuilt from the `.PRM` files actually present in
  `path`, one name per line, which is the list AquaCrop standalone reads to
  decide which projects to run. Set `update_list = FALSE` to skip it.
  `write_prm_batch()` writes the list once, after all sites, rather than once
  per site.

## Features

- `eol = "unix"` is accepted wherever an end-of-line style is taken, as a
  synonym for `"linux"`/`"macos"`. Five functions already documented it and
  none accepted it: validation lived in five places, and all five listed only
  `"windows"`, `"linux"` and `"macos"`. `.get_eol()` is now the single
  validator -- the four redundant `match.arg()` calls in the header builders
  are gone -- and the `@param eol` text is identical across the 30 functions
  that take it.


## Packaging

- `janitor` is no longer a dependency. It sat in `Imports` and in the
  namespace, but `make_clean_names()` was never called anywhere in the
  package.
- `tools` is declared in `Imports`. The namespace has been importing
  `file_path_sans_ext()` from it all along without saying so.
- The `LICENSE` file that `License: MIT + file LICENSE` points to is now
  shipped. Only `LICENSE.md` existed and it is build-ignored, so the tarball
  had no `LICENSE` and `R CMD check` reported
  `Invalid license file pointers: LICENSE`.
- `.onAttach()` and `.install_templates()` no longer generate reference pages.
  Both are internal, but `@keywords internal` still writes an `.Rd` file, and
  pkgdown published them at `reference/dot-onAttach.html` and
  `reference/dot-install_templates.html`. They are `@noRd` now.


## Documentation

- **The vignettes are now an ordered series, and the files carry that order:**
  `v01-getting-started` (was `settingup`), `v02-single-station` (new),
  `v03-regional-grid` (was `regionalsim`), `v04-sowing-dates` (was `sowingdate`).
  The `v` is not decoration: `R CMD check` rejects a file name starting
  with a digit under `inst/doc`, where the vignettes are installed.
  Their titles are numbered to match, because `vignette(package =
  "aquacropr")` sorts the index by title rather than by file name -- renaming
  alone left the regional article ahead of the single-station one. Each
  article opens with the same breadcrumb showing where it sits, ends by
  handing over to the next, and links to the others inline instead of naming
  them in prose. `_pkgdown.yml` lists them in that order and redirects the
  former article URLs to the new ones.
- New vignette `v02-single-station`, "Single-Station Crop Simulations Using
  aquacropr". It runs one station end to end on the bundled `weather` dataset
  (Wakanda, 1976-2005) with the single-site writers -- `write_climate()`,
  `write_cro()`, `write_sol()`, `write_gwt()`, `write_man()`, `write_cal()`,
  `write_ppn()`, `write_prm()` -- then `run_aquacrop()` and a 30-season yield
  time series from `read_season_out()`. It closes with a table mapping each
  single-site writer to its `*_batch()` counterpart, as the entry point to the
  regional article. The figure it shows is real output of the code in it.
- `v03-regional-grid` is rewritten around the regional dataset bundled with the
  package (`grid/climate_grid.csv`, `grid/soil_grid.csv`,
  `grid/grids0p25.gpkg`, 427 cells at 0.25 deg over Burkina Faso), so it now
  runs end to end with no external download. It covers the current workflow --
  `write_gwt_batch()`, `write_ppn()`, `write_sim()`, `write_cal_batch(params =)`
  (the old `onset =` / `window_start =` call signature was out of date), and
  `write_prm_batch(groundwater_path = )` -- and ends with a gridded yield map
  built from `read_season_out()` joined to the grid geometry. The raw
  ERA5/HWSD preprocessing moved to an appendix.
- All four vignettes were revised against the current package. Three
  corrections matter for anyone following them: the getting-started article
  was wrapped in a stray ```` ````markdown ```` fence, which swallowed its YAML
  header and made pkgdown publish the whole page as one untitled code block;
  rainfall criterion 4 was described as a cumulative-rainfall threshold in mm,
  when it compares 10-day rainfall with 10-day ETo and takes `preset_value` as
  a percentage; and `.PPn` files were shown being written to `SIMUL/`, where
  AquaCrop never reads them. `v04-sowing-dates` gains a full table of the seven
  rainfall and four thermal criteria with their units and required arguments,
  a note on the window-end fallback when a criterion is never met, and a
  runnable example on the bundled `weather` data in place of a reference to
  the retired 1 GB OSF archive.
- The raw-data appendix of `v03-regional-grid` no longer errors on its first
  chunk. Two of its pipelines numbered the grid cells with `1:nrow(.)`, a
  magrittr idiom left from before the package moved to `|>`. The native pipe
  does not define `.`, so both chunks stopped with `object '.' not found`;
  they use `row_number()` now. The vignette is knitted with `eval = FALSE`,
  which is why the build never caught it.
- `write_prm()` and `write_sim()` have examples. They were the only writers
  without any. The calls shown are the ones the vignettes use, and each was
  run against a real project before being documented.
- The `eol` argument of `write_eto()`, `write_plu()`, `write_tnx()` and
  `write_swo()` no longer claims `Default = "windows"`. All four default to
  `NULL`, which auto-detects from the host.

---

# aquacropr 0.3.0

## Breaking changes

- **`%>%` is no longer re-exported.** Package code uses the native pipe `|>`
  throughout, so `R/utils-pipe.R` and the `magrittr` dependency are gone.
  Code that relied on `library(aquacropr)` providing `%>%` must now load it
  from magrittr or dplyr directly, or switch to `|>`.
- **`Depends: R (>= 4.1.0)`**, raised from `R (>= 3.5)`. Package code now uses
  the native pipe `|>` throughout (51 call sites converted from `%>%`), which
  requires R 4.1. The shipped `regionalsim` vignette already used `|>`, so the
  previous `R (>= 3.5)` declaration was not accurate in any case.

## Climate writers

- `write_climate()` is substantially faster. Writing the 427-cell regional grid
  (156,282 rows) went from **25.2 s to 4.4 s** (~5.7x). Three changes account for
  it: each climate file is now written through a single connection instead of a
  `readr::write_file()` header pass followed by a `readr::write_lines()` append
  pass; `readr`'s per-call overhead is replaced with base connections; and the
  repeated OS/path lookups (`Sys.info()` via `get_os()`, `fs::dir_exists()`)
  are cached or moved to their base equivalents. Output is byte-identical.
- Fixed `write_climate()` erroring on a **tibble containing `NA`**. `write_fwf()`
  replaced missing values with `x[is.na(x)] <- replace_na`, which a tibble
  rejects as an incompatible assignment. This affected the bundled `weather`
  data and anything coming from `readr::read_csv()`.
- Fixed `eol` being ignored for data rows. The header honoured the requested
  `eol` but `write_fwf()` re-detected it from the host OS, so
  `eol = "windows"` on Linux or macOS produced a file with CRLF header lines
  and LF data lines.
- `write_fwf()` now warns when a formatted value is wider than its column.
  Previously such values silently ran into the neighbouring column, emitting
  e.g. `14.61234567890129.487654321098` with no separator between `tmin` and
  `tmax` -- a corrupt file that AquaCrop reads without complaint.
- `.get_eol()` accepts `eol` case-insensitively, as documented.
- `write_climate()` gains `quiet`. A single call reports six lines, which is
  ~2,500 lines of output over the 427-cell regional grid; pass `quiet = TRUE`
  to silence it. Default `FALSE`, so existing output is unchanged.
- `write_cli()` now defaults to `eol = NULL` (auto-detect), matching every other
  writer -- it was the only one hard-coded to `"windows"`. Behaviour change for
  direct `write_cli()` calls on Linux and macOS, which now get LF rather than
  CRLF; a CRLF `.CLI` on a unix host can leave a trailing `\r` on the climate
  filenames it lists. `write_climate()` is unaffected, as it already passed
  `eol` through explicitly.

## Consistency

- `eol` now defaults to `NULL` (auto-detect) in every writer. `write_cro()` and
  `write_prm()` were the last two hard-coded to `"windows"`; `write_cro()`'s
  documentation already claimed `NULL`, so its code and docs now agree.
  Files written with the default on Linux/macOS change from CRLF to LF;
  passing `eol = "windows"` explicitly is unchanged.
- `write_cli()` defaults to `path = "CLIMATE/"`, matching `write_plu()`,
  `write_eto()`, `write_tnx()` and `write_climate()`. It was the only climate
  writer defaulting to `"weather/"`.
- Package-level environments are now declared together in `globals.R`;
  `zzz.R` holds only the attach hook.
- `CONTRIBUTING.md` updated for the native pipe, the R 4.1 minimum, the
  `.data`/string column-reference rules, the repo's mixed line endings, and
  the new test suite.

## Internals

- Removed `utils::globalVariables()`. The 130-name list was roughly 85% stale
  (every `var_02`..`var_84` entry, plus `x`, `path`, `%>%`, `.`, `value`,
  `fmt`, `width`, `thickness_vec`), and it masked real lookup errors rather
  than fixing them. The 23 names actually needed are now explicit:
  data-masking references use the `rlang::.data` pronoun, tidyselect
  references use strings, and the four bundled datasets are fetched through a
  new internal `.pkg_data()` helper instead of `utils::data(envir =
  environment())`. `R CMD check` reports no visible-binding notes.

## Testing

- Added `tests/testthat/` with regression tests covering the above.

## Other

- Renamed `write_irrig_batch()` to `write_irr_batch()`, matching the `write_<type>_batch()` pattern used by every other batch writer (`write_sol_batch()`, `write_man_batch()`, `write_cal_batch()`, `write_prm_batch()`) and the single-site `write_irr()`. Breaking change: update any code calling `write_irrig_batch()`.
- `install_binaries()`: `compiler` defaults to `NULL` (was `"gfortran"`), matching `install_source()`.
- `install_binaries()`: safer archive extraction, download validation, and post-install checks.
- `install_binaries()`: stricter `path`/`force`/version argument validation.
- `run_aquacrop()`: clearer error messages for a missing executable.
- Fixed `|>` and `\(...)` lambda usage inconsistent with `Depends: R (>= 3.5)`; switched to `%>%`/`function()`.
- Removed unused `gh` dependency and dead code in `utils-readers.R`.
- Deduplicated OS/executable-name detection via `get_os()` and `.aquacrop_exe_name()`.
- Fixed non-ASCII characters in `run_aquacrop()` and excluded `.claude/` from the build (`R CMD check` now passes clean).

---

# aquacropr 0.2.0

## Breaking changes

- Package renamed from `aquacroptools` to `aquacropr`. Update all `library()` calls and imports accordingly.
- `read_cal()` was re-implemented as a standalone improved function (previously part of `readers.R`).
- Dependency on `snakecase` removed; `withr` added.

## New features

### Installation from source

- `install_source()` — compile and install AquaCrop from Fortran source code (cross-platform).
- `build_source()` — build the AquaCrop binary from source.
- `download_source()` — download the AquaCrop source code.

### Onset detection (fuzzy logic)

- `find_onset()` — detect the rainy season onset using a fuzzy logic algorithm.
  See `vignette("sowingdate")` for a full worked example.

### New writers

- `write_cal()` / `write_cal_batch()` — write AquaCrop calendar (`.CAL`) files, single and batch.
- `write_gwt()` / `write_gwt_batch()` — write groundwater table (`.GWT`) files.
- `write_irr()` / `write_irrig_batch()` — write irrigation schedule (`.IRR`) files.
- `write_obs()` / `write_obs_batch()` — write field observation (`.OBS`) files.
- `write_off()` / `write_off_batch()` — write off-season condition files.
- `write_ppn()` — write plot/project parameter files.
- `write_sim()` — write simulation settings files.
- `create_irr_events()` / `create_irr_schedule()` — helper functions to build irrigation event data frames.

### New readers

- `read_cal()` — read AquaCrop calendar files.
- `read_day_out()` — read AquaCrop daily output files as a tibble.
- `read_season_out()` now returns a `tibble` instead of a plain data frame.

### New validators

- `is_cli()`, `is_eto()`, `is_tnx()` — validate climate input file formats.

## Improvements

- `write_prm()` / `write_prm_batch()` — major overhaul: dynamic optional file passing
  (SW0, GWT, IRR), improved day-of-year handling, calendar file integration via
  `find_onset()` + `read_cal()`, and better warnings for missing optional files.
- `write_climate()` — default output path changed to `"CLIMATE/"`.
- `write_cal_batch()` — additional parameters added for finer control.
- `write_fwf()` — auto-detects EOF when `NULL` is passed.
- `install_binaries()` — fixed cross-platform behavior; version 7.3 (typo-tagged release) is now excluded.
- `init_aquacrop()` — improved startup messaging and initialization reliability.
- `read_fwf()` — output coerced to numeric for single-column results.
- Internal codebase refactored from monolithic `readers.R` into focused modules:
  `read_inputs.R`, `read_outputs.R`, `read_cal.R`, `utils-batch.R`, `utils-climate.R`,
  `utils-readers.R`, `utils-validation.R`, `utils-misc.R`.

## Bug fixes

- Fixed regex escaping in the internal clean-directory utility (#internal).
- Fixed crop duration handling and associated warnings in `write_cro()`.
- Fixed section header indentation in `write_prm()`.
- Fixed edge-case crash in `find_onset()`.
- Fixed `install_source()` for cross-platform compilation.

## Documentation

- Three new vignettes: `settingup`, `sowingdate`, `regionalsim`.
- pkgdown website updated and rebuilt.
- README substantially revised to reflect new package name and capabilities.
- Repository URLs updated to <https://github.com/mwaongo/aquacropr>.

---

# aquacropr 0.1.0

- Initial release as `aquacroptools`.
- Core writers: `write_cli()`, `write_eto()`, `write_plu()`, `write_tnx()`, `write_sol()`,
  `write_swo()`, `write_man()`, `write_man_batch()`, `write_sol_batch()`, `write_cro()`,
  `write_climate()`, `write_prm()`, `write_prm_batch()`.
- Core readers: `read_cli()`, `read_eto()`, `read_plu()`, `read_tnx()`.
- `install_binaries()` — download and install pre-built AquaCrop binaries.
- `init_aquacrop()` — initialize an AquaCrop project directory.
- `run_aquacrop()` — run an AquaCrop simulation.
- Helper utilities: `build_crop_parameters()`, `calculate_crop_stages()`,
  `calculate_plant_density()`, `day_number()`, `to_aquacrop_day()`, `weather()`,
  `round_to()`, `ece_to_salinity()`, `salinity_to_ece()`.
