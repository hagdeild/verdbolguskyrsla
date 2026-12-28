# Gotchas & maintenance

The fragile bits, the manual steps, the things that go stale on a calendar, and how to fix the
common breakages. Read this before you touch anything. For how the pipeline fits together, see
[pipeline.md](pipeline.md).

Line numbers below refer to the files as of this writing; treat them as "near here", not exact
forever.

---

## 0. The mental model that prevents most confusion

- **Scraping happens on the VM, not in GitHub.** When the public dashboard looks wrong, the
  problem is almost always in the VM's 09:01 / 16:00 Task Scheduler runs, not in the GitHub
  Action. The Action only renders committed data.
- **A broken scrape does not raise an alarm.** If `data_preparation.R` errors partway, the git
  push at the end may not run, so the site just keeps showing yesterday's data. There is **no
  alerting**. The way you notice is: the dashboard date stops advancing, or the git log stops
  getting "Auto update data" commits. **Check the git history daily-ish.**
- **The committed `data/` folder is the contract.** If you ever need to publish without running
  the local job, you can hand-edit/replace the `.rds` files, commit, and push — the render will
  pick them up.

---

## 1. Hardcoded absolute paths (breaks on any other machine)

Both entry-point scripts start by setting the working directory to the repo's specific path on
the VM:

```r
setwd("c:/Users/hd/Rwd/verdbolguskyrsla")   # data_preparation.R line ~18
setwd("c:/Users/hd/Rwd/verdbolguskyrsla")   # althjodleg_data.R   line ~8
```

`R/schedule.R` also hardcodes this path and the R executable path
(`C:/PROGRA~1/R/R-4.5.0/bin/x64/Rscript.exe`).

**If the repo ever moves** (different user account, re-provisioned VM, or you relocate the
checkout): change these to the new path (and the Rscript path in `schedule.R`), then re-run
`schedule.R` to re-register the Task Scheduler jobs. There is no config file — these are edited
in the scripts directly.

---

## 2. The manual workbook: `data/verdbolguskyrsla_data.xlsx`

**Most of this workbook is no longer maintained by hand.** The Central Bank series that used to
be copied into it are now fetched by [R/sedlabanki_data.R](../R/sedlabanki_data.R) (see the README,
§3). What is left:

| Sheet | Status |
|-------|--------|
| `spar` | **Still manual.** Other analysts' (banks') and the Central Bank's inflation forecasts. The banks publish these only as prose articles/PDFs, so there is nothing machine-readable to pull. |
| `vextir` | **Frozen history.** Read up to its last filled row; later months come from the CB's monthly notice. No need to add rows. |
| all other sheets | Not read any more (kept only for reference). |

The two other manual workbooks are unchanged:

- `data/Verdbolguvaentingar-a-mismunandi-maelikvarda.xlsx` — inflation expectations (households,
  businesses, breakeven rates). The breakeven sheet gets a new quarter only at the *end* of that
  quarter, so it is always one behind the surveys. The dashboard therefore shows monthly averages of
  the CB's daily breakeven series by default (`si_verdbolgualag()`, fetched automatically) and this
  sheet as the second view. **Do not splice the two:** they agree within about 0.1 points at 5 and 10
  years, but differ by up to 2.6 points at 1 year (Q3 2022).
- `data/Vaentingar_markadsadila.xlsx` — market participants' expectations.

### What can break in the automatic pulls

- **A label changes in a CB workbook.** Rows are found by label text (e.g. `"Með veð í íbúð"`
  under `"Verðtryggð útlán / Indexed loans"`). If the CB rewords a label, the run stops with
  `Röð fannst ekki í ...` naming the missing label: open the file and update the pattern in
  `R/sedlabanki_data.R`.
- **gagnabanki.is export (pension funds, government funds).** Uses headless Chrome to click the
  portal's Excel button (same technique as `Vidaringa/macro_iceland`). If the portal UI changes,
  you get `gagnabanki.is skilaði engri Excel-skrá`.
- **Download failure.** Each pull (Seðlabanki, Hagstofa, Eurostat) falls back to the last good
  copy in `data/sedlabanki_cache/` or `data/cache/`, so the dashboard still updates but that
  series stops advancing. If a whole section fails, its tables are kept from the previous
  `final_data.rds`. The run log ends with a `KEYRSLA:` summary listing every fallback
  (see [R/villuvarnir.R](../R/villuvarnir.R)).
- **Interest-rate notices** (`vextir`): the article slug is sometimes `nr-07-2026`, sometimes
  `nr-7-2025`; both are tried. A missing past month gives a warning `Fann ekki vaxtatilkynningu`.

### Still position-based: the expectations workbooks

`get_infl_exp()` and the breakeven/market-participant reads still use hardcoded `slice()` row
numbers (`slice(9)`, `slice(4:7)`). If those source sheets are re-laid-out, they grab the wrong
rows. **Keep their layout stable.**

---

## 3. International comparison (`R/althjodleg_data.R`)

Until November 2026 this script scraped Trading Economics with headless Chrome. TE started
answering with HTTP 403 and `data/altjodlegar.csv` silently stopped updating in October 2026, so
it now uses official open APIs instead:

| Column | Source |
|--------|--------|
| `rate_numeric` | Each central bank directly (list `styrivextir` in section 2.0.0). BIS `WS_CBPOL` as backup, and for New Zealand, whose central bank blocks scripts. The BIS file is about a week behind. |
| `cpi_yoy` | BIS `WS_LONG_CPI` bulk file (national CPI, y/y). Euro area = `XM`. New Zealand is quarterly. Iceland is overwritten with the latest Hagstofa figure in section 14.0.0 of `data_preparation.R`. |
| `yield_10y` | OECD `DF_FINMARK` `IRLT` (monthly average). Euro area = Germany (Bund). Iceland is not in the OECD data, so it uses Seðlabanki XML series 30103 (nominal 10y par yield), averaged over the same month. |

What can still go wrong:

- **A source shuts down.** cbrates.com, the earlier source of policy rates, closed on
  4 December 2026. The old rates stayed on the page unnoticed, and four of them became wrong. Every
  value now carries its date (`rate_date`, `cpi_date`, `yield_date`) and the page says which month
  the figures are from, and warns if a policy rate has not been refreshed for three weeks.
- **A source stops publishing a country.** For example, the OECD stopped European CPI in
  December 2025, which is why CPI comes from the BIS. Values older than 6 months are treated as
  missing rather than shown.
- **Yields are monthly averages** of the last full month, not today's value.

**Fallback:** for each country the newest dated value wins, among all sources, their cached copies
(`data/cache/`) and the previous `data/altjodlegar.csv`. The run log ends with a `KEYRSLA:` summary saying
which countries/columns are old. The CSV never loses a row. If you need to override a value, the
CSV is plain and can be edited by hand; set the date column too, or the next run replaces it.

---

## 4. Other scraped/remote sources that can drift

- **Hagstofa (Statistics Iceland) saved queries.** ~18 endpoints of the form
  `https://px.hagstofa.is:443/pxis/sq/<guid>`. Each GUID is a *saved query* (table + selection)
  created in Hagstofa's PXWeb. If a query is deleted/changed upstream, or Hagstofa rebases an
  index, the corresponding section breaks or shifts. The full GUID→meaning table is in
  [pipeline.md §4](pipeline.md#4-rdata_preparationr--the-core-pipeline). (A recent commit,
  "Fix Hagstofa URL", was exactly this kind of breakage.)
- **Saved queries can leave out the first months.** A saved query keeps its own month selection.
  For the new-classification tables (`VIS01101`, `VIS01300`) several returned data only from
  spring or summer 2025, so the 12-month change started in mid-2026 and the charts had a hole from
  January 2026, where the old series ends. Those reads now use the PxWeb API, which returns every
  month: `hagstofa_api()` in `R/villuvarnir.R` (sections 2.3.2, 7.2.0 and 15.0.0), and the same
  request written out in 2.4.2 and 12.0.0. If a chart shows a hole, check first which months the
  query returns. In `VIS01101` pick items by label, not code: the two do not match in the metadata.
- **NA-string inconsistency.** Different Hagstofa reads pass different missing-value markers:
  most use `na = "."`, one uses `na = ".."`, several pass nothing. If Hagstofa changes its
  missing-value marker, the reads that don't specify it will silently mis-parse.
- **Eurostat HICP** is fetched by **manually building a JSON-stat URL** (`prc_hicp_minr`,
  `unit=I25` = index 2025=100) and reconstructing the sparse value array by integer position.
  This relies on Eurostat's row-major ordering and on `unit=I25` staying valid. There's already a
  defensive `if (class(...) == "Date")` guard because the time column sometimes won't parse.
- **Central Bank FX feed** is plain HTTP (`http://www.sedlabanki.is/xmltimeseries/...`) with
  hardcoded `TimeSeriesID`s (`eur=4064`, `usd=4055`, trade-weighted index `=4117`). If the Bank
  changes IDs or the XML structure, `get_si_gengi` breaks. Dates are parsed as US month-day-year.

---

## 5. Calendar/seasonal landmines (things you must bump by hand)

These are hardcoded to specific dates and **will silently go stale** — no error, just wrong or
frozen output.

### In `data_preparation.R`

- **Old/new COICOP splice:** `new_coicop_date_from <- "2026-01-01"` (line ~35). Hagstofa revised
  its COICOP classification; the code reads *both* old and new tables and stitches them at this
  date. This is a one-time changeover and should normally stay put, but it's the reason there are
  paired "old/new" reads everywhere.
- **Annual basket-weight revision shift.** A comment notes "desember 2025 á við 2026" — the
  December weight is shifted forward one month and forward-filled, with a hardcoded grid start
  `as.Date("2026-01-01")`. When Hagstofa publishes new annual weights (each January), this needs
  revisiting.
- **Forecast anchor months are literal dates.** The 6m/12m forecast figures are computed at
  `"2026-02-01"` and `"2026-08-01"` (not relative to `today()`). **These must be bumped each
  cycle** or the headline forecast numbers freeze on August 2026.
- **Temporary VAT adjustment (currently inactive).** `bein_ahrif <- 0.003742742` (the modelled
  direct effect of a 24%→11% petrol VAT change) is subtracted from the **VR** forecast over the
  hardcoded range `2026-05-01`→`2026-08-01`, **but only when `month(today()) == 4`** (April).
  Outside April the whole block does nothing except print a stray half-finished string. This is a
  hand-tuned, time-boxed hack; delete or replace it once the VAT episode is over. (As of mid-2026
  it is dormant.)

### In `index.qmd`

The dashboard has hardcoded dates and **prose with embedded numbers** that won't update with the
data. These are cosmetic-but-visible and need manual editing:

- The oil-price narrative text states brent crude "var um 71 dollari en er nú, **15. apríl 2026**,
  í um 98 dollurum ... tæp 40%" — a fixed date, fixed prices, fixed percentage.
- The wage-agreement benchmarks are constants at the top of the file: `kjara_manudur` (August 2026),
  `kjara_12m` (4.7%) and `kjara_6m` (4.4%). `kjara_manudur` must match the anchor month in
  `data_preparation.R`. Once that month has been measured, the forecast page labels the figure
  "Mæling" instead of "Spá" automatically.
- A shaded "school meals" region pinned to `2024-08-01`→`2025-09-01`, and a "new classification"
  line at `2025-12-01`.
- The VAT-and-oil analysis uses bare constants (`bensin_vog <- 249/10000`,
  `diesel_vog <- 108/10000`, `abs(1.11/1.24 - 1)`) with no provenance in code.
- **The oil scenarios run out.** They cover 13 months from March 2026, and months already passed are
  removed. Only January to March 2027 remained in December 2026; from April 2027 the scenario lines
  disappear and only the baseline is left. Remove or redo the page before then.

> Practical rule: when the reporting month rolls over a half-year boundary, grep `index.qmd` and
> the forecast section of `data_preparation.R` for the previous anchor date (e.g. `2026-08`) and
> update every hit.

---

## 6. The auto git push can leave the repo wedged

`data_preparation.R` ends with `git stash → git pull --rebase → git stash pop → git add . →
git commit → git push` run via `system()`. If the rebase hits a conflict, or `stash pop`
conflicts, the script can leave the working tree **mid-operation**, and the next scheduled run
starts from a dirty state. If pushes stop appearing:

1. Open a terminal in the repo and run `git status` — look for an in-progress rebase or stash
   conflict.
2. Resolve/abort (`git rebase --abort`, then sort out the stash) and get back to a clean `main`.
3. Re-run the job (or just wait for the next scheduled run once the tree is clean).

Because `git add .` stages **everything**, the committed `data/` includes the debug HTML dumps
and any stray files — that's expected, not a mistake.

---

## 7. The CI render environment (Docker) and packages

The GitHub render runs in `ghcr.io/hagdeild/verdbolguskyrsla:latest`, built from the
[Dockerfile](../Dockerfile): `rocker/tidyverse:4.5.0` + Quarto `1.5.57` + a fixed package list
installed with `pak`.

- **There is no `renv`/lockfile.** Package versions are pinned only by (a) the rocker base image
  tag and (b) whatever `pak` resolves at image-build time. The Docker package list and the local
  PC's installed packages are **two separate, unsynchronised** dependency sets.
- **If `index.qmd` starts using a new package**, you must add it to the `pak::pkg_install(...)`
  list in the Dockerfile **and** push (which triggers `build-image.yml` to rebuild the image),
  or the CI render will fail with a "there is no package called …" error.
- The Dockerfile's package list is broader than what the *render* strictly needs (it includes
  modeling packages used by the local pipeline). That's fine; it just makes the image bigger.

To rebuild the image manually: trigger the **Build R/Quarto Image** workflow (workflow_dispatch),
or push any change to `Dockerfile`.

---

## 8. The `FRED_API_KEY` red herring

`publish.yml` sets `FRED_API_KEY` from repository secrets, and several scripts `library(fredr)`.
**But `fredr` is never actually called anywhere in the codebase** (verified by search). No FRED
data is used. The secret and the `library(fredr)` lines are leftovers. You do **not** need a FRED
key for anything to work. (Left documented so you don't go hunting for where it's "used.")

The secret you *do* need is **`GH_PAT`** — a GitHub personal access token used by
`trigger-deploy.yml` to poke the `hagdeild/dashboard-portal` repo. If the portal stops updating,
check that this token hasn't expired.

---

## 9. Post-run checklist (what to verify after each day)

1. **Did it push?** `git log --oneline -3` should show a fresh "Auto update data" commit dated
   today.
2. **Did the site deploy?** Check the **Quarto Publish** Action run is green, and the public
   Pages site shows today's date in the headline.
3. **Did the portal rebuild?** If the external dashboard portal is also stale, check the
   **Trigger Rebuild** Action and the `GH_PAT` validity.
4. **Read the `KEYRSLA:` summary** at the end of `R/data_preparation.log` and
   `R/althjodleg_data.log`. "allt gekk upp" means everything is fresh; otherwise it lists which
   sources fell back to a cached copy (`AFRIT`) and which tables/values are from an earlier run
   (`ELDRI`). The scripts finish either way, so this is the only place a failure shows up.
5. **Sanity-check the forecast** around month boundaries: if the 6m/12m figures look frozen,
   bump the hardcoded anchor dates (§5).

---

## Open questions

These could not be determined from the repository alone and are genuine handover gaps:

1. **The exact manual-update procedure for `verdbolguskyrsla_data.xlsx`** (and the two
   expectations workbooks): which report columns map to which sheet/columns, how new months are
   appended, and the per-source cadence. The *download sources* are known (§2); the *data-entry
   mechanics* are not in the repo.
2. **Whether the Task Scheduler jobs are currently registered and active** on the VM, and under
   which user account. `R/schedule.R` *defines* them, but the live state of Windows Task Scheduler
   can't be read from the repo. Confirm with `Get-ScheduledTask` / Task Scheduler GUI on the VM.
3. **What `hagdeild/dashboard-portal` does** with the `dashboard-updated` dispatch, and where that
   portal is hosted/consumed. It's a separate repo, out of scope here.
4. **Provenance of the data in `data/greiningar/`** (the oil-price scenario CSVs and historical
   analyst forecasts) — these appear to be produced by ad-hoc analysis (possibly the
   `R/tilfallandi/` scripts or external work), not by the daily pipeline. How/when they get
   refreshed is unclear.
5. **The private `vrmodel` package** used by `R/retune_forecast.R` — where it lives and how to
   install it. Not needed for the daily dashboard, but required if you want to re-tune the model.
