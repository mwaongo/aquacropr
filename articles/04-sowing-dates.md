# 4. Sowing Dates: Extensible Onset Detection in aquacropr

**Workflow series:** [1. Getting
started](https://mwaongo.github.io/aquacropr/articles/01-getting-started.md)
→ [2. Single
station](https://mwaongo.github.io/aquacropr/articles/02-single-station.md)
→ [3. Regional
grid](https://mwaongo.github.io/aquacropr/articles/03-regional-grid.md)
→ 4. Sowing dates (this article)

## Overview

AquaCrop requires a planting date for each simulation year. For rainfed
crops, this date is often derived from the onset of the rainy season.

The AquaCrop standalone provides a fixed set of criteria for determining
this onset. These criteria cover common rainfall- and temperature-based
rules, but they cannot represent every agronomic definition of the
beginning of a growing season.

This becomes important in rainfall-limited environments. In the Sahel,
for example, the first substantial rainfall event may be followed by a
long dry spell. A rainfall threshold can therefore identify a date that
is meteorologically plausible but unsuitable for crop establishment.

`aquacropr` addresses both issues by moving onset detection into R.

The package reproduces the native AquaCrop criteria, but is not limited
to them. The same framework can implement onset definitions based on
rainfall accumulation, dry spells, temperature, multiple conditions, or
other indicators derived from daily climate data.

Three additional methods are currently implemented for Sahelian
applications: Sivakumar (1988), Marteau et al. (2009), and a fuzzy
criterion based on Waongo et al. (2014). They illustrate the main added
value of the approach: **the onset criterion becomes extensible, while
the resulting simulation remains compatible with AquaCrop**.

This vignette describes the onset engine, the available criteria, and
the principles for extending it.

> **Reproducibility**
>
> Code in this vignette is shown but not executed, because it needs an
> initialised AquaCrop project. Everything it uses ships with the
> package: the `weather` dataset (one station, 1976-2005) and the
> regional climate grid under
> `system.file("grid", package = "aquacropr")`. Set up a project as in
> [Single-Station Crop
> Simulations](https://mwaongo.github.io/aquacropr/articles/02-single-station.md)
> and the examples below run as they stand.

## From an AquaCrop criterion to an extensible onset engine

### The AquaCrop workflow

The `.CAL` file describes how the beginning of the growing season should
be determined.

In the AquaCrop GUI, this information is used to derive sowing dates
before the project master file (`.PRM`) is written. For the standalone
simulation, the essential result is the planting date stored in the
`.PRM`.

This creates a useful separation between two tasks:

1.  determining *when planting should occur*; and
2.  simulating the crop from that planting date.

`aquacropr` uses this separation to make the first task extensible.

### The `aquacropr` approach

[`find_onset()`](https://mwaongo.github.io/aquacropr/reference/find_onset.md)
implements onset detection in R.

It reads the `.CAL` configuration and the required climate data, applies
the selected criterion to each year, and returns the corresponding
planting dates.

[`write_prm()`](https://mwaongo.github.io/aquacropr/reference/write_prm.md)
uses the same engine to place these dates in the `.PRM` file expected by
AquaCrop.

The simulation itself does not need to know how the planting date was
obtained.

This is the key design choice.

A planting date can come from a native AquaCrop criterion, a published
agroclimatic definition, or a more specialized rule implemented in
`aquacropr`. Once the date has been determined, the downstream AquaCrop
workflow is unchanged.

The package therefore preserves compatibility with AquaCrop while
removing the onset calculation from a fixed set of criteria.

``` text
Climate data
     |
     v
   .CAL
     |
     v
aquacropr onset engine
     |
     +-- Native AquaCrop criteria
     |
     +-- Sivakumar
     |
     +-- Marteau
     |
     +-- Fuzzy criterion
     |
     +-- Future criteria
     |
     v
Planting date for each year
     |
     v
   .PRM
     |
     v
AquaCrop standalone
```

This architecture also makes onset detection easier to inspect and test.
The dates can be examined before a crop simulation is launched.

``` r

library(aquacropr)

# Climate for the station this calendar applies to
data("weather")
write_climate(data = weather, quiet = TRUE)

# 1. Describe the onset rule
write_cal(
  site_name       = "wakanda",
  onset           = "rainfall",
  window_start    = 100,
  window_length   = 120,
  criterion       = 2,     # >= 20 mm over 3 successive days
  preset_value    = 20,
  successive_days = 3
)

# 2. Inspect the dates it produces, before simulating anything
find_onset(site_name = "wakanda", cal_path = "CAL/")
#>   year onset_doy onset_date
#> 1 1976       145 1976-05-24
#> 2 1977       167 1977-06-16
#> 3 1978       219 1978-08-07
#> 4 1979       123 1979-05-03
#> ...

# 3. Hand the same rule to the project file
write_prm(
  site_name     = "wakanda",
  crop_name     = "maize",
  calendar_path = "CAL/"
)
```

Calling
[`find_onset()`](https://mwaongo.github.io/aquacropr/reference/find_onset.md)
explicitly is optional —
[`write_prm()`](https://mwaongo.github.io/aquacropr/reference/write_prm.md)
calls it internally when given `calendar_path`. It is useful when onset
dates need to be inspected, compared, or validated before running the
simulation.

> **When the criterion is never met.**
> [`find_onset()`](https://mwaongo.github.io/aquacropr/reference/find_onset.md)
> falls back to the last day of the search window
> (`window_start + window_length - 1`) for that year, so every
> simulation year always receives a planting date. That is what 1978
> shows above: DOY 219 is exactly `100 + 120 - 1`, not a detected onset.
> Four of these thirty years fall back. Years landing on exactly that
> day are a sign that the threshold is too strict for the site, not that
> the season was uniformly late.

## Available onset methods

The current implementation supports fixed, rainfall, and thermal onset.

| `onset`      | Climate file | Typical use                 |
|--------------|--------------|-----------------------------|
| `"fixed"`    | `.PLU`       | Prescribed planting date    |
| `"rainfall"` | `.PLU`       | Rainfed crops               |
| `"thermal"`  | `.Tnx`       | Temperature-limited seasons |

### Criterion numbers

`criterion` selects the rule within an onset type. These are the numbers
to pass to
[`write_cal()`](https://mwaongo.github.io/aquacropr/reference/write_cal.md),
with the unit `preset_value` takes in each case — a frequent source of
silent mistakes, since criterion 4 is a *percentage of ETo*, not a
rainfall depth in mm.

Rainfall criteria (`onset = "rainfall"`, read from `.PLU`, plus `.ETo`
for criterion 4):

| `criterion` | Rule | `preset_value` | Also required |
|----|----|----|----|
| 1 | Cumulative rainfall since the start of the window | mm | — |
| 2 | Rainfall over N successive days | mm | `successive_days` |
| 3 | 10-day rainfall | mm | — |
| 4 | 10-day rainfall as a share of 10-day ETo | **percent** | — |
| 5 | Generalised Sivakumar (1988): rainfall trigger, then no dry spell in the look-ahead | mm | `successive_days`, `rday`, `dspell`, `lookahead_days` |
| 6 | Marteau et al. (2009): wet-day trigger, then no dry rolling window in the look-ahead | mm | `successive_days` (1–2), `min_weekly_rain`, `spell_days`, `lookahead_days` |
| 7 | Fuzzy criterion (Waongo et al., 2014): rainfall × wet days × dry spell | mm (lower bound) | `cum_rain_upper`, `wet_days_lower/upper`, `dry_spell_lower/upper`, `fuzzy_threshold` |

Thermal criteria (`onset = "thermal"`, read from `.Tnx`); `preset_value`
is in °C for all four:

| `criterion` | Rule | Also required |
|----|----|----|
| 1 | Daily Tmin ≥ preset on each of N successive days | `successive_days` |
| 2 | Daily Tmean ≥ preset on each of N successive days | `successive_days` |
| 3 | Cumulative GDD over N successive days | `successive_days` |
| 4 | Cumulative GDD since the start of the window | — |

`occurrences` (1–3) asks for the criterion to be met that many times
before onset is declared; it is ignored by criterion 7.

Within these types, `aquacropr` reproduces the native AquaCrop criteria
and adds methods that are not available in the standalone.

| Method | Main information used | AquaCrop standalone |
|----|----|----|
| Native criteria 1–4 | Rainfall or temperature | Yes |
| Sivakumar (1988) | Rainfall + subsequent dry spell | No |
| Marteau et al. (2009) | Planting rainfall + subsequent dry spell | No |
| Fuzzy criterion | Rainfall + wet days + dry-spell risk | No |

The distinction between **native** and **additional** criteria is
important, but the framework is not restricted to the methods in this
table.

A new onset definition can combine any information available to the
onset engine. For example, a criterion could incorporate several
rainfall thresholds, antecedent conditions, dry-spell characteristics,
temperature, evapotranspiration, or other climate-derived indicators.

The current Sahelian methods should therefore be viewed both as useful
criteria in their own right and as examples of what becomes possible
once onset detection is handled in R.

## Why additional criteria matter

An onset criterion is an operational definition of a planting
opportunity.

Different definitions answer different questions.

A cumulative rainfall criterion asks whether enough rain has fallen.

A multi-day criterion asks whether enough rain has fallen within a short
period.

A rainfall-to-ETo criterion also considers atmospheric demand.

A false-start criterion asks an additional question: whether favourable
conditions persist after the candidate planting date.

A fuzzy criterion can go further by allowing several indicators to
contribute gradually rather than making the decision depend on a single
hard threshold.

These differences matter in the Sahel because early-season rainfall is
highly variable. A substantial rainfall event can trigger germination
and still be followed by conditions unable to sustain crop
establishment.

The additional methods in `aquacropr` demonstrate how the same AquaCrop
simulation can be driven by onset definitions adapted to this type of
agroclimatic problem.

## Extending the onset framework

The three additional methods are not intended to define the limit of the
onset engine.

They demonstrate three forms of extension:

- **Sivakumar** adds a condition after the initial rainfall trigger;
- **Marteau** represents an onset definition informed by observed
  planting behaviour;
- **the fuzzy criterion** combines several indicators through continuous
  membership functions rather than hard thresholds.

Other definitions can follow the same principle.

For example, future criteria could use soil-water conditions, different
dry-spell definitions, crop-specific establishment requirements, or
locally calibrated combinations of climate indicators.

The important point is that these extensions affect the calculation of
the planting date, not the AquaCrop simulation interface.

As long as the onset engine produces a valid planting date for each
simulation year,
[`write_prm()`](https://mwaongo.github.io/aquacropr/reference/write_prm.md)
can pass that result to AquaCrop in the same way.

This makes onset detection a modular part of the `aquacropr` workflow
rather than a closed list of planting rules.

## Where this fits in the workflow

[`write_cal()`](https://mwaongo.github.io/aquacropr/reference/write_cal.md),
[`write_cal_batch()`](https://mwaongo.github.io/aquacropr/reference/write_cal_batch.md),
and
[`find_onset()`](https://mwaongo.github.io/aquacropr/reference/find_onset.md)
are one step of a larger pipeline — Step 6 in both simulation vignettes,
which show the criterion chosen here turning into planting dates and
then into yields: one station in [Single-Station Crop
Simulations](https://mwaongo.github.io/aquacropr/articles/02-single-station.md),
and 427 grid cells, each with onset dates from its own rainfall record,
in [Regional Crop
Simulations](https://mwaongo.github.io/aquacropr/articles/03-regional-grid.md).

This is the last article in the series.
