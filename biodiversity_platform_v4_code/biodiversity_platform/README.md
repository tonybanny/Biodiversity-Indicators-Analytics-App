# Biodiversity Indicator Analytics Platform — v4.0

This is an R/Shiny platform for monitoring, analysing and reporting biodiversity change, built for policy, research and teaching. It is a full rebuild of v18. `AUDIT.md` lists every v18 defect and how it was fixed.

## Quick start

```r
# 1. once: install packages (R ≥ 4.1)
source("scripts/install_packages.R")
# optional, for PDF reports:  tinytex::install_tinytex()

# 2. run (from this folder)
shiny::runApp()
```

The app starts immediately with **real data only**: a built-in library of about 391,000 observations (125 indicators, 250 countries and areas, 1990–2025). On the first launch it also tries to refresh from the World Bank WDI, the UN SDG Global Database and GBIF (cached in `data/platform.sqlite`); offline, the library is used as is. You can refresh later with **Data → Live data**, or on a schedule with `Rscript scripts/refresh_data.R`. Synthetic (modelled) series are switched off; indicators without open data are shown as *awaiting data*.

## What's inside

| Module | Highlights |
|---|---|
| **Home** | Animated network hero, live counters, headline-signal ticker, catalogue sunburst, provenance donut |
| **Explorer** | 236 indicators (searchable; only those with real data for the chosen country are offered). Mann-Kendall/Sen status; LOESS (CV span), GAM (k-checked), OLS and Sen trends; breakpoints; policy overlay; shared notes; forecasting with ARIMA, ETS, Theta, linear, drift and an ensemble, plus hold-out accuracy and stationarity diagnostics; biodiversity stripes; data download; reproducible R code; OpenAlex literature |
| **Compare** | Custom, all-country, regional or megadiverse sets; absolute, indexed, %, z-score, per-capita and per-area values; lines, small multiples, slope chart, ranking, animated bubble chart |
| **Lab** | Direction-aligned radar profiles, scorecard heatmaps, correlation matrix and network (with differencing and FDR), clustering with PCA, composite indices with a sensitivity check, Chart Studio |
| **Spatial** | Any indicator on the map; animated years; classification options; bivariate maps; Getis-Ord Gi\* hotspots; user layers; keyboard navigation |
| **Global** (new) | World dashboard of global series (forest, CO₂, temperature, sea level, RLI, fish stocks, PA coverage…); global trends of any indicator across ~250 countries (median/IQR, weighted means, balanced panel, regional trends, distributions, share of countries improving, largest changes); spatial analytics (level and change maps, global Moran's I with permutation test, LISA clusters, Gi\* hot/cold spots, Moran scatterplot, latitudinal gradient, Gini concentration) |
| **Policy & Impact** | Curated policy database plus user additions; keyword, type and date search; interrupted time series (GLS with AR(1)); difference-in-differences |
| **Scenarios & Targets** | What-if scenarios (direct or panel-elasticity); GBF, SDG and Aichi target tracker; ecosystem-service valuation with editable unit values |
| **Data** | Multi-file upload: CSV, TSV, Excel, JSON, GeoJSON, GPKG, KML, Shapefile (.zip), GeoTIFF, NetCDF. Column mapping, validation with a quality score, custom indicators and countries, live refresh, bulk export (CSV, Excel, JSON, Frictionless data package), history, API info |
| **Reference** (new) | The Biodiversity Indicators Global Reference Database: Overview (Read Me, coverage charts by IPBES component, SDG goal and GBF target), Master Register (112 entries, 19 annotated fields, linked to platform indicators), Biodiversity Data Sources (24, each with the access the platform established), Organisations & Sources, Framework Crosswalk, Definitions; downloads |
| **Reports** | Full assessments or policy briefs in HTML, Word or PDF, with new *Global context & spatial patterns* and *Indicator reference metadata* sections, branding, AI/auto/custom narrative, figure pack, data package and BibTeX/RIS citations |
| **AI** | Chat grounded in the current selection. Works with Anthropic or any OpenAI-compatible model; falls back to an offline insight engine |
| **Learn / About** | Guided tour, case studies, glossary, quiz, indicator explainers, methods, limitations, citation |

The role selector (gear menu) tailors which modules are shown: Researcher, Policymaker, Educator, Student or General public. Dark mode and "Save & share this view" (a bookmark URL) are next to it.

## Data provenance — please read

**v4.0 uses real data only.** The internal data library (`inst/extdata/library/`, rebuilt with `Rscript data-raw/build_data_library.R`) holds **391,260 observations for 125 indicators and 250 countries/areas, 1990–2025**. Together with the live API feeds, **126 of the 236 catalogue indicators have real data**; the other 110 are shown as *awaiting data* with the sources from which they can be obtained (no synthetic values). Full details in `DATA_LIBRARY.md`.

| Provider | Indicators | Route |
|---|---|---|
| World Bank WDI | 64 | Gapminder open-numbers GitHub mirror |
| UN SDG Global Database | 27 | open-numbers mirror (2020 vintage) |
| Ocean Health Index 2012–2025 | 8 | OHI-Science/ohi-global |
| FAO FRA 2020, IUCN 2020 (vertebrates and invertebrates), FAOSTAT, Meijer et al. 2021 | 9 | OWID dataset archive |
| Human Footprint 2000–2013 (Williams et al. 2020) | 2 | national means computed from the published 1-km rasters (`data-raw/derive_human_footprint.R`) |
| NASA GISTEMP v4, NOAA Mauna Loa CO₂, EPA/NOAA sea level | 3 | datahub core datasets |
| FAO SOFIA fish stocks, Jambeck et al. plastic waste | 2 | TidyTuesday mirrors of OWID extracts |
| Yale EPI 2024, ND-GAIN 2023, Germanwatch CRI 2025, Ecological Footprint & Biocapacity (NFBA 2025 ed.) | 5 | values mined from published tables or portals |
| Literature: LPR 2024, Copernicus pH, Jambeck 2015, Eriksen 2023, Deutz 2020 | 5 | transcribed, with citations |

* **observed** values come from the data library (`library:<provider>`) or a live API refresh; **user** values from uploads.
* Precedence for each country-indicator series is **user > live API > data library**; series are never spliced.
* The optional teaching mode `BIODIV_MODELLED=true` restores the old illustrative series; it is off by default.

**Reference database.** `data-raw/Biodiversity_Indicators_Global_Reference_Database.xlsx` (all six sheets) is converted by `data-raw/build_reference_db.py` into `inst/extdata/reference/*.csv`. Every catalogue indicator linked to a register entry carries its custodian, method, scale, SDG/GBF linkage, IPBES, NCP and CICES relationships, maturity and limitations. 32 indicators were added in v4.0: 18 with real data (e.g. Human Footprint intact land, Climate Risk Index, surface-water extent, fossil-fuel subsidies, IAS legislation, Nagoya Protocol, SEEA, domestic material consumption, endemic invertebrates, mismanaged plastic, urban land, global fish stocks and sea level) and 14 register indicators awaiting open data (RLE, EAI, EHI, BHI, SSII, MTI, water footprint, public awareness, spatial planning, business disclosure, gender, MSA, biodiversity footprint, soil biodiversity).

**Case study and template.** `inst/extdata/case_study/Liberia_biodiversity_case_study.xlsx`: 1,846 real observations for 99 indicators (1990–2025) and 11 dated Liberian policies; importable as is and usable as a template.

**Portal registry.** Data → Source library → Portal registry lists 704 databases from `Biodiversity_Data_Portals_UKEU_Global.xlsx`.

## Configuration (environment variables)

| Variable | Default | Purpose |
|---|---|---|
| `BIODIV_AUTO_FETCH` | `true` | Fetch live data on the first run (retried at most daily) |
| `BIODIV_DATA_DIR` | `data` | Location of the SQLite store and caches |
| `BIODIV_MODELLED` | `true` | Generate modelled placeholders |
| `BIODIV_YEAR_MIN` | `1990` | First year shown |
| `BIODIV_YEAR_MAX` | `2025` | Last year shown |
| `BIODIV_MODELLED` | `false` | Illustrative synthetic series for teaching (off = real data only) |
| `BIODIV_LIBRARY` | `true` | Load the built-in real-data library |
| `ANTHROPIC_API_KEY` | – | Enables the AI assistant (model set by `BIODIV_AI_MODEL`) |
| `OPENAI_API_KEY`, `BIODIV_OPENAI_BASE_URL`, `BIODIV_OPENAI_MODEL` | – | Any OpenAI-compatible endpoint, e.g. a local Ollama at `http://localhost:11434/v1` |
| `BIODIV_CONTACT` | example address | Shown in reports |

Keys are read only on the server and are never sent to the browser. The AI receives summary statistics and metadata, never uploaded files.

## Project layout

```
app.R                 UI shell (page_navbar) + server wiring
bootstrap.R           load the platform outside Shiny (tests, scripts, API)
R/00-17_*.R           engine: config, catalogue, data sources, store, data library (09), reference database (09b), global analytics (18), validation, import,
                      analytics, policy, spatial, charts, AI, learning content, reports
R/20-43_*.R           UI helpers and 14 Shiny modules (42 = Global trends & spatial analytics, 43 = Reference database)
reports/templates/    assessment.Rmd, policy_brief.Rmd, report.css
www/                  styles.css, app.js (hero animation, counters, guided tour), logo.svg
api/plumber.R         REST API: /catalogue /countries /data /summary /health
scripts/              install_packages.R, refresh_data.R
tests/                testthat suite (run: Rscript tests/testthat.R)
data-raw/             build_data_library.R, derive_human_footprint.R, build_reference_db.py, build_source_registry.py,
                      build_case_study_liberia.{R,py}, the two source workbooks
inst/extdata/         library/ (observations, manifest, mined, derived & literature values), reference/ (6 sheets),
                      source_registry.csv, case_study/
```

## REST API

```bash
Rscript -e 'plumber::pr_run(plumber::pr("api/plumber.R"), port = 8001)'
curl "localhost:8001/data?indicator=forest_pct,pa_total&country=BRA,COL&from=2010&format=csv"
```

## Extending

* **New indicator with a live feed:** add an `ind(...)` row in `R/03_catalogue.R` with its `wdi` or `sdg_series` code. It will be fetched on the next refresh.
* **New indicator without a feed:** register it in Data → Indicator catalogue, then upload data for it.
* **New country:** Data → Countries (live data are fetched immediately).
* **New target:** add a row to `TARGET_LIBRARY` in `R/10_analytics.R`, or use "Custom target" in the app.

## Limitations

* National aggregates hide sub-national variation; upload sub-national data where you have it.
* Most indicators are published 1–3 years late, and source definitions change over time.
* Correlation, interrupted time series and difference-in-differences give evidence, not proof, of causal effects.
* Projections assume current dynamics continue.
* Curated policy dates should be checked against primary legal texts before formal citation.
* 110 catalogue indicators have no open national data yet and show no values until you upload them.
* Some library values are snapshots (EPI 2024, ND-GAIN 2023, CRI 2025, Ecological Footprint 2022) or periodic (Human Footprint 2000–2013); they support comparison, not trend analysis. The UN SDG mirror is the 2020 vintage.
* Spatial statistics treat countries of very different size as equal units; LISA p-values are not adjusted for multiple testing.

Code is released under the MIT licence; each data source keeps its own licence.
