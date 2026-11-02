# Census Report Generator

Status: Maintained | Next: tbd | Blocked: none | Updated: 2026-11-01

Generates a two-sheet Excel workbook of Statistics Canada census data for a
user-defined area, for drop-in use in appraisal reports.

- **Sheet 1 — Trends**: one region across four censuses (2006 / 2011 / 2016 / 2021).
  Population, % change, total occupied private dwellings, and occupied dwellings
  by structural type.
- **Sheet 2 — Demographics**: up to three regions side-by-side, 2021 census only.
  Age, household size, bedrooms, age of dwellings, tenure, median shelter cost,
  income, and tenant shelter-cost stress (STIR ≥ 30%).

Apartment-focused. Marital status is intentionally omitted; vacancy and market
rents are collected separately and are not part of this report.

## Files

| File                    | Purpose                                                        |
| ----------------------- | -------------------------------------------------------------- |
| `app.R`                 | **Shiny dashboard** — searchable region pickers, live tables & charts, one-click Excel download. Recommended entry point. |
| `run_report.R`          | Script entry point — edit the `regions` list and source. For batch / scripted use. |
| `census_report.R`       | Library — field catalogs, vector lookup, Excel writer. Shared by both entry points. |
| `Cancensus API Key.R`   | Local-only helper for setting the cancensus API key. Not committed. |
| `ReportCensusData.Rproj`| RStudio project file.                                          |

## Using the dashboard (recommended)

1. Open `ReportCensusData.Rproj` in RStudio.
2. Open `app.R`, click **Run App** (top-right of the editor).
3. The dashboard opens in your default browser.
4. Pick **Region 1** (drives Trends) and **Region 2** (comparison). Manitoba
   is always Region 3. Defaults are RM of Springfield + Winnipeg CMA.
5. Review the Trends and Demographics tabs — tables and charts update live.
6. Click **Download Excel**. The browser prompts where to save.

Tip: the first lookup for any region is slow (fetches four census vintages
from the API). Subsequent lookups for the same region are cached locally.

## First-time setup

Run once in R:

```r
install.packages(c("cancensus", "openxlsx", "dplyr", "tidyr", "purrr", "stringr"))
cancensus::set_cancensus_api_key("YOUR_KEY_FROM_CENSUSMAPPER_CA", install = TRUE)
cancensus::set_cancensus_cache_path("~/cancensus_cache", install = TRUE)
# Restart R so .Renviron is reloaded.
```

The API key is free from <https://censusmapper.ca/users/sign_up>. It's stored
in `~/.Renviron` (on this machine: `C:/Users/Jason/Documents/.Renviron`) and
never needs to be pasted into scripts or chats.

## Running the script (batch / scripted)

For one-off runs where you'd rather edit a file than use the dashboard:

1. Open `ReportCensusData.Rproj` in RStudio.
2. Open `run_report.R`, edit the `regions` list (see below).
3. `source("run_report.R")`.

Output lands in the working directory as
`Census_Report_<RegionName>_2021-YYYYMM.xlsx` (census vintage + month created).

### Command line (no editing)

`run_report.R` also takes arguments, so automation never has to modify the file
(which would clobber whatever list is currently in it). With **no** arguments
it behaves exactly as above, so the RStudio workflow is unchanged.

```bash
Rscript run_report.R --city "Steinbach" --out "D:/Jobs/123/sources/public/Census.xlsx"
Rscript run_report.R --csd 4609024 --name "RM of Portage la Prairie" --out "..."
```

Use the R 4.5 `Rscript` — see [Running from a shell](#running-from-a-shell-rscript-instead-of-rstudio).

| Flag | Meaning |
|---|---|
| `--city <name>` | Resolve a **Manitoba** CSD by name. Errors rather than guessing. |
| `--csd <id>` | 7-digit CSD beginning `46`, skipping name resolution. Not with `--city`. |
| `--name <label>` | Sheet/header label. Default is StatCan's bare name (`Springfield`, not `RM of Springfield`). |
| `--out <path>` | Output `.xlsx`. **Use an absolute path** — the script `setwd()`s to its own folder, so a bare filename lands here, not in your cwd. |

Comparison regions are fixed at Winnipeg CMA + Manitoba. For any other
combination, edit the list and `source()` — that is what the file is for.

`--city` refuses ambiguity instead of resolving it, because both kinds are real
here. `find_region` matches nationally, so `Springfield` hits Manitoba *and* New
Brunswick; and two Manitoba CSDs can share a name:

```
Error: 'Portage la Prairie' matches 2 Manitoba CSDs. Disambiguate with one of:
  --csd 4609029   # Portage la Prairie (pop 13270)
  --csd 4609024   # Portage la Prairie (pop 6888)
```

That pair is the City and the RM. Picking the first row would have silently
produced a report for the wrong municipality with nothing on its face to show it.

## Defining regions

`regions` is a named list. Each entry's **name** is the column/title label; the
**body** is a geography spec — `list(<level> = "<id>")`:

```r
regions <- list(
  `Steinbach`    = list(CSD = "4602044"),
  `Winnipeg CMA` = list(CMA = "46602"),
  `Manitoba`     = list(PR  = "46")
)
```

- The **first** region drives Sheet 1 (Trends).
- **All** regions appear on Sheet 2 (Demographics).

### Custom study areas

To aggregate multiple sub-geographies into one region, supply a vector of IDs
or multiple levels — cancensus will sum them:

```r
regions <- list(
  `My study area` = list(CT = c("6020001.00", "6020002.00"),
                         DA = c("46020xxxx", "46020yyyy"))
)
```

### Finding geography IDs

After sourcing `census_report.R`, use the built-in helper from the R console:

```r
find_region("Winnipeg")                # all levels matching "Winnipeg"
find_region("Winnipeg", level = "CMA") # filter to one level
find_region("^Hanover$", level = "CSD")# anchor regex when name is ambiguous
```

For map-based picking of Census Tracts / DAs, use <https://censusmapper.ca>.

### Geography levels & ID conventions

| Level | Description                   | Example                   |
| ----- | ----------------------------- | ------------------------- |
| `PR`  | Province                      | `"46"` (Manitoba)         |
| `CMA` | Census Metropolitan Area      | `"46602"` (Winnipeg CMA)  |
| `CSD` | Census Subdivision            | `"4611040"` (Winnipeg CY), `"4602044"` (Steinbach) |
| `CT`  | Census Tract                  | `"6020001.00"`            |
| `DA`  | Dissemination Area            | 8-digit                   |

**Important:** CMA IDs are prefixed with the 2-digit province code. Winnipeg
CMA is `"46602"`, not `"602"`. The `find_region()` helper prints the correct
full ID in its `id` column — copy that value.

### Winnipeg neighbourhood-level geographies

The app also exposes **three City-of-Winnipeg geographies** that StatCan doesn't
publish directly — Community Area (12), Cluster (23), Neighbourhood (~235).
These are built by unioning the StatCan Dissemination Areas whose centroid
falls within each City polygon.

Counts (population, dwellings, age brackets, tenure, bedrooms, household size)
are summed from the component DAs — exact to within StatCan's random-rounding
(nearest 5). Medians, averages, and percentages (median income, median rent,
average household size, % tenants spending 30%+ on shelter) are
**population- or household-weighted means** across the component DAs —
approximations of the true neighbourhood median/average. For City-boundary-
exact numbers, use the City's own census reports at
<https://legacy.winnipeg.ca/census/2021/>.

To regenerate the DA → Winnipeg-area lookup after a City boundary update:
```r
# Requires the City neighbourhoods GeoJSON at the path configured in the script
setwd("D:/Dropbox/ClaudeCode/MBCensusData")
source("scripts/build_wpg_lookup.R")
# → overwrites data/wpg_geography_lookup.csv
```

## Fields by sheet

### Sheet 1 — Trends (2006 → 2021)
- Population, Population % change
- Total Private Dwellings (occupied by usual residents)
- Occupied Dwellings by Structural Type: single-detached, apartment (<5 storeys),
  apartment (5+ storeys), semi-detached, row house, duplex, movable, other

### Sheet 2 — Demographics (2021 only, side-by-side)
- **Age Range** — 0-14, 15-64, 65+, median age
- **Household Size** — 1 / 2 / 3 / 4 / 5+ persons, average household size
- **Occupied Dwellings by Bedrooms** (25% sample) — 0 / 1 / 2 / 3 / 4+ BR
- **Age of Dwellings** (25% sample) — period-of-construction buckets 1960→2021
- **Dwelling Tenure** — owner, renter
- **Median Shelter (2020)** — median dwelling value, median monthly rental cost
- **Income (2020)** — median individual, median household
- **Shelter-Cost Stress** — % tenant households spending 30%+ on shelter

## Data sources

- **cancensus** R package (CensusMapper) wrapping the StatCan Census Profile API.
- Covers Census Programs CA06 (2006), CA11 (2011), CA16 (2016), CA21 (2021).
- 25%-sample data (long-form) for dwelling age, bedrooms, tenure, shelter cost,
  income, and STIR — rounded to nearest 5 per StatCan random-rounding rules.

## Troubleshooting

### "No vector found" or "Ambiguous" errors
The script looks up census vectors by label regex. If StatCan publishes a label
differently in a given vintage, the match fails with a helpful candidate list.
Use `verify_vectors()` in the R console:

```r
verify_vectors("CA21", DEMO_FIELDS)
verify_vectors("CA16", TRENDS_FIELDS)
```

Then adjust the regex in `TRENDS_FIELDS` / `DEMO_FIELDS` in `census_report.R`.

### Running from a shell (Rscript) instead of RStudio
Two separate things break here, and each one fails in a way that does not name
the real cause. Both re-measured 2026-08-07.

**1. `Rscript` on `PATH` is the wrong R.** It resolves to **4.6.1**, whose
library has no `cancensus` — so `run_report.R` dies at `library(cancensus)`.
The package is installed only in the **4.5** user library. Call 4.5 by path:

```
C:\Program Files\R\R-4.5.3\bin\Rscript.exe
```

The rule is *whichever R has `cancensus`*, not a version number — if 4.5.3 is
ever gone, find its replacement rather than guessing:

```powershell
Get-ChildItem 'C:\Users\Jason\AppData\Local\R\win-library' -Directory |
  Where-Object { Test-Path "$($_.FullName)\cancensus" } | Select-Object Name
```

**2. Whether `CM_API_KEY` is found depends on the shell.** R reads it from
`~/.Renviron`, and `~` is not the same directory in every shell:

| Shell | R's `HOME` | Key found? |
|---|---|---|
| PowerShell / RStudio | `D:\Dropbox\Jason\Documents` | yes — 45 chars |
| bash / any POSIX shell | `C:\Users\Jason` | **no — 0 chars** |

A POSIX shell exports `HOME=C:\Users\Jason`, R honours that over `R_USER`, and
no `.Renviron` sits there. **From PowerShell nothing extra is needed:**

```powershell
& 'C:\Program Files\R\R-4.5.3\bin\Rscript.exe' run_report.R
```

From bash, point at the key explicitly — note this is a **second, separate
copy** of it, so a key rotated in only one location fixes one shell and not
the other:

```bash
R_ENVIRON_USER="C:/Users/Jason/Documents/.Renviron" \
  "/c/Program Files/R/R-4.5.3/bin/Rscript" run_report.R
```

⚠ Do **not** add `--vanilla` in either shell. It implies `--no-environ`, which
skips `.Renviron` entirely and empties the key even when everything else is
right.

⚠ An empty key does not error at startup — it fails at the first geography
call, so it reads as a bad region ID rather than a setup problem. Check it
directly before blaming the data:

```
Rscript -e "cat(nchar(Sys.getenv('CM_API_KEY')))"   # expect 45, not 0
```

### "Permission denied" on save
The destination `.xlsx` is open in Excel. Close it and re-run.

### Empty values for a region
Likely a bad geography ID. Use `find_region(...)` to re-verify the ID. A typo
in a CSD/CMA code returns zero rows silently rather than erroring.

## Extending

The current report is tuned for **apartment / residential** work. Adding
sections for other property types would mean extending `DEMO_FIELDS` in
`census_report.R` and adding a corresponding `write_demo_section(...)` call in
`write_demographics_sheet()`:

- **Retail / commercial** — employment by industry (NAICS), daytime population
  ("Place of Work"), household income distribution (not just median),
  educational attainment.
- **Industrial** — labour force by industry, especially manufacturing and
  transportation/warehousing share.
- **Development land** — pair with external CMHC Starts & Completions data and
  Manitoba Bureau of Statistics projections (not in census).

Also worth pairing separately with **CMHC Rental Market Report** data
(vacancy, average rent by unit size) for apartment work — census doesn't
publish vacancy.
