# Audit of v18 (`Bioiversity_Indicators_Dashboard_REALDATA_v18_final.R`) and how v3.0 resolves it

Line numbers refer to the uploaded v18 file (5,465 lines). Items marked **[R]** were raised in the review you supplied; the others were found while reading the code. Every item is fixed in v3.0. Where a review item asked for a feature, the "Fix" column says which module provides it.

## 1. Defects that crash the app or give wrong answers

| # | Problem in v18 | Where | Fix in v3.0 |
|---|---|---|---|
| 1 | `WDI()` is called directly with no error handling for forest, species, wetland, pollution, land use, population and GDP. Any network or API error stops the app at start-up. **[R]** | L227, 733, 757, 782, 807, 896, 921 | `05_sources.R` calls the World Bank v2 API itself, with timeouts. It never throws, stops early when offline, and logs every request. The app always starts. |
| 2 | `ER.RLI` is not a WDI indicator, so the Red List Index always fell back to synthetic values. | L110 | RLI is now fetched from the UN SDG Global Database (series `ER_RSK_LST`, SDG 15.5.1). |
| 3 | Mislabelled data. "Wetland Extent" was marine protected areas (`ER.MRN.PTMR.ZS`). "Species Richness" was threatened mammals (`EN.MAM.THRD.NO`, which has a single year). "Land Use Change" was a land share, not a change. `EN.ATM.CO2E.PC` is archived. | L757–774, 733–750, 807–824, 945 | Each WDI code now carries its true name and unit in the catalogue. Retired codes have a fallback (`wdi_alt`). Old names are mapped to the new IDs in `LEGACY_NAME_MAP`. |
| 4 | **Synthetic data presented as real.** L253–680 create `runif()` series (no seed, so different numbers on every launch), write them to `data/*.csv`, and read them back as "real data" (LPI, ND-GAIN, spending, EPI, restoration). The file is even named `REALDATA`. **[R]** | L253–680, 691–888 | Every row carries `data_type` (observed / modelled / user / imputed). Modelled series are deterministic, labelled in every chart, table and report, can be switched off, and are never spliced into observed series. |
| 5 | The "fixed sections" fallbacks (L1429–1720) never run, because the CSVs were written moments earlier. They also run *after* `bind_rows()` at L1107, so they had no effect on the data. | L1421–1720 | Removed. A single pipeline handles fallbacks (`init_platform()`). |
| 6 | Countries were joined by name. The World Bank returns "Russian Federation" and "Egypt, Arab Rep.", so Russia and Egypt had no WDI data. On the map, "United States" did not match "United States of America", and France/Norway have `iso_a3 = -99`, so these countries disappeared. | L52, 4900, 5244 | Everything is keyed on ISO3 (`02_countries.R`). Natural Earth is matched on `iso_a3_eh`/`adm0_a3`. Uploads accept any spelling or ISO2/ISO3 code. |
| 7 | Lookup names did not match data names ("Forest Cover Percentage" vs "Forest Cover", and others). After `thematic_lookup <- thematic_lookup_complete` (L2979), **14 of the 19 data-backed indicators could no longer be selected** in the UI. | L2606, 2979 | There is one catalogue with stable IDs. Every scheme (theme, macro, DPSIR, GBF, SDG) is a column of it, so menus cannot drift away from the data. |
| 8 | Real-data rows had no `category`, `unit` or `data_source`. Summaries grouped by `category` produced an NA group. | L1107, 2660 | Observations follow a single schema; metadata is joined from the catalogue. |
| 9 | Global totals were applied to each country ±20% (e.g. 37,000 invasions, 52.4 bn USD funding, global temperature anomaly per country). In the first version every country also got the same factor (`first(country_factor)`). **[R]** | L2503–2543 | Global aggregates exist only for "World" (`scale = "global"`). National modelled series use plausible national ranges, and only for eligible countries (coastal, tropical, boreal…). |
| 10 | CIs were fabricated as fixed ±% of the value. For negative indicators (insect decline) lower > upper, and observed data got invented uncertainty. **[R]** | throughout, e.g. L2531 | No CI is invented for observed data. Reported bounds are kept. Model bands are computed on logit/log scales and clipped to physical bounds. |
| 11 | Percent change divided by the first value, so it was undefined at 0 and had the wrong sign for negative bases. | L5032, 5146, 2710 | `pct_change()` uses `|first|` and returns NA near zero. Trend calls use Mann-Kendall and Sen's slope. |
| 12 | `create_decomposition_plot()` called `stl()` on annual (frequency 1) series, which always errors. `autoplot` was not loaded. | L2795–2821 | Replaced by break detection, residual ACF and "biodiversity stripes". |

## 2. Code duplication and dead code [R]

| # | Problem | Where | Fix |
|---|---|---|---|
| 13 | `generate_policy_events()` defined twice; `generate_indicator_data_from_framework()` three times. | L1146/1341; L2503/2828/3028 | Each function is defined once, in a module file. |
| 14 | The 80-indicator dataset was regenerated three times (each with new random numbers); lookups were rebuilt three times; exports were written four times. | L2545–2599, 2871–2925, 3071–3125; L1241, 2656, 2986, 3186, 3229 | A single cached build. No files are written at start-up. |
| 15 | `output$download_template` defined twice. | L4669, 4743 | Defined once (now a documented, multi-sheet template). |
| 16 | `output$comparison_plot` defined twice. The second one wins, which silently dropped user data **and** the comparison method. | L4796, 5086 | One renderer, which honours every method. |
| 17 | `spatial_data()` defined twice; the second dropped user data. | L4863, 5221 | One reactive, using `leafletProxy`. |
| 18 | Two observers both wrote `rv$selected_data`. The one using `generate_biodiversity_data()` ignores uploads, so "Use my data" never reached the trend plot. | L4764, 4999 | One shared selection state; user data are merged into the data view. |
| 19 | Two observers updated indicator choices; another reset the country list and fired notifications on every invalidation. | L4695–4740, 4988 | Choice updates are event-bound (`bindEvent`) and loop-safe. |
| 20 | Chat text and instructions were left inside the code ("## optimize the code…", "Fix the error…", "continue the code from…"). The truncated `base_years` section was flagged in the review. **[R]** | L1150, 1421, 2487–2494, 5457–5465 | Clean codebase: 32 files, every function documented by section. |
| 21 | Duplicate `library()` calls (`sf`, `rnaturalearth`); unused packages (`rvest`, `purrr`, `ggrepel` used once); `bsicons` used but not declared. | L7–33, 3837 | `00_packages.R` checks required and optional packages and gives install instructions. Missing optional packages degrade gracefully. |

## 3. UI/UX and accessibility [R]

| # | Problem | Where | Fix |
|---|---|---|---|
| 22 | `page_sidebar()` closed right after the sidebar, so the accordion sat *outside* the layout. Page functions were nested (fluidPage › navbarPage › page_sidebar), and the theme was applied to the outer page. | L3722–3823, 3361 | A single `page_navbar()` with `layout_sidebar()` per module. |
| 23 | The home stats row had 5 × `column(3)` (15 > 12 columns) and showed "19 Biodiversity Indicators" twice, contradicting "80+" elsewhere. | L3624–3655 | The counters are computed from the data and animated. |
| 24 | The About page used three `column(6)` (18 columns). It claimed bootstrap CIs, Monte Carlo, ensembles, Tukey outlier screening and quarterly updates that the code did not do, and showed a hard-coded "Version 2.0.0 (January 2024)". | L4081–4544 | Rewritten. The provenance figures are live, and the methods described are the methods implemented. |
| 25 | Dark "cyborg" theme with gradient text: low contrast. | L3364–3576 | Accessible light theme with an optional dark mode. Okabe-Ito/Tol palettes, plus dash and marker shapes so meaning never depends on colour alone. |
| 26 | No search across 80 indicators; date pickers used for annual data. | L3817–3821 | Searchable, grouped pickers for 176 indicators; year sliders. |
| 27 | No ARIA labels and no keyboard support on the map. | — | Skip link, visible focus, ARIA-labelled controls, keyboard-enabled Leaflet, screen-reader chart summaries, `prefers-reduced-motion`. |
| 28 | Placeholders and inputs that did nothing: `critical_indicators` was hard-coded "2 of 15"; `forecast_horizon`, `show_impacts` and `show_3d` were unused; `refresh_map` cleared the map and stopped. | L5044, 3874, 3944, 3985, 5444 | Every control is wired to a calculation. |
| 29 | The list of comparison countries always excluded "United States", even when it was not the selected country. | L3897 | Choose any set: custom, all monitored, a region, or the megadiverse countries. |

## 4. Performance [R]

| # | Problem | Fix |
|---|---|---|
| 30 | All data built and re-exported at every start-up; `ne_countries()` re-read on every input change; the whole map re-rendered each time. | Geometry is cached once; modelled data are cached on disk; observed and user data live in an indexed SQLite store; data are split by indicator for O(1) lookup; maps update through `leafletProxy`; heavy reactives use `bindCache()` and debounced inputs. |
| 31 | Policy events regenerated on every country change. | The curated policy database is static, and user additions are stored in SQLite. |

## 5. Statistics [R]

| Review item | Fix (`10_analytics.R`) |
|---|---|
| ARIMA without stationarity tests | ADF and KPSS tests plus `ndiffs` in the forecast diagnostics |
| No AIC/BIC shown | AIC, AICc and BIC table for every model |
| Forecast intervals too narrow, fixed at 95% | User-chosen levels (50–99%), fan charts, logit/log transforms for bounded indicators, interval coverage checked on the hold-out |
| No out-of-sample validation | Rolling hold-out: RMSE, MAE, MAPE, MASE; best model chosen automatically |
| GAM basis dimension not tuned | REML fit; k checked with `k.check()` and raised if it is too small; manual override |
| LOESS span hard-coded | Leave-one-out cross-validated span, or a manual slider |
| No breakpoint detection | Bai-Perron (`strucchange`) with BIC, overlaid on the policy dates |
| No link from policies to impacts | Interrupted time series (GLS with AR(1) errors) and difference-in-differences (two-way fixed effects, clustered SEs, pre-trend test) |
| No correlation or clustering | Correlation on levels, differences or detrended series with FDR control, plus a network view; Ward/k-means clustering with silhouette-optimal k; PCA biplot; composite index with a weight-sensitivity check |

## 6. Missing features requested in the review and in your brief

| Request | Where it is now |
|---|---|
| Report generation (PDF/Word/HTML, combined visuals, citations, metadata) **[R]** | **Reports** module and `reports/templates/`. Full assessments and 2–4-page policy briefs in HTML, Word or PDF, with AI or custom narrative and branding. Also a 300-dpi figure pack, a Frictionless data package, and BibTeX/RIS citations. |
| JSON, Shapefile, NetCDF uploads; batch upload; full validation **[R]** | **Data Hub**: CSV, TSV, Excel (any sheet), JSON, GeoJSON, GPKG, KML, zipped Shapefile, GeoTIFF and NetCDF (summarised per country). Multiple files at once, column mapping, and long/wide layout detection. Validation covers schema, ranges, units, gaps, outliers and duplicates, and gives a quality score. |
| Custom indicators, countries and geospatial data | Register indicators with full metadata; add any of 249 countries (live data fetched automatically); save vector layers as map overlays. |
| All countries, multi-indicator, correlation, clustering **[R]** | **Compare** and **Indicator Lab** |
| More map layers, computed hotspots, time animation, zoom **[R]** | **Spatial**: any indicator; animated year slider; quantile, equal, pretty, SD or continuous classes; bivariate maps; Getis-Ord Gi\* hotspots; zoom-to-region; satellite and dark base maps; user layers |
| Policy search, date filters, impact quantification **[R]** | **Policy & Impact**: keyword, type and year filters; add or bulk-upload policies; ITS and DiD |
| Scenario modelling, SDG/GBF target tracking, economic valuation, role-based views **[R]** | **Scenarios & Targets** (direct or elasticity-based scenarios; GBF/SDG/Aichi target library; benefit-transfer valuation) and the role selector |
| Guided tour, case studies, quiz, glossary, saving and sharing **[R]** | **Learn** module, a built-in accessible tour, and server-side bookmarking (shareable URLs) |
| API access, reproducibility, version tracking, annotations, literature **[R]** | `api/plumber.R` REST API; "Reproduce" tab with R code; analysis history; shared chart notes; literature search through OpenAlex |
| Animated home page, innovative graphics, creative control | Living network hero, animated counters and insight ticker. Charts include stripes, slope, bump, animated bubble, radar, scorecard heatmap, correlation network, PCA biplot, Sankey and sunburst catalogue views, fan charts, ITS/DiD, target bullets and valuation. **Chart Studio** offers 8 chart types, 4 palettes, titles, annotations, log axes, animation, and SVG/PNG/JPEG/WebP export at up to 6×. |
| AI assistance | **AI Assistant**: Anthropic or any OpenAI-compatible endpoint (including local models). It receives summary statistics only, flags modelled data, and can draft report narratives. An offline insight engine answers when no key is set. |
| Larger indicator database and more categories | 176 indicators (from 80) in 13 themes (from 4). Also macro-category, DPSIR, Kunming-Montreal GBF (23 targets) and SDG views. 53 indicators have live API feeds. |


## 7. Optimization 2: real data instead of simulation (v3.1)

| Request | Implementation |
|---|---|
| Replace simulated data with real data from open databases, literature and portals | Internal **data library** (`R/09_library.R`, `inst/extdata/library/`, built by `data-raw/build_data_library.R`) with 376,662 real observations for 103 indicators and 250 countries. Sources: WDI, UN SDG, OHI, FAO FRA, IUCN, FAOSTAT, Meijer 2021, NASA GISTEMP and NOAA CO₂ through open GitHub mirrors; EPI 2024 and ND-GAIN 2023 mined from published tables; LPR 2024, Copernicus pH, Jambeck 2015, Eriksen 2023 and Deutz 2020 from the literature. For the 40 default countries, 47% of country-indicator series are now real. See `DATA_LIBRARY.md`. |
| Use the attached portal registry to find more indicators and databases | The registry is converted into a searchable **Source library → Portal registry** tab (704 entries linked to platform indicators and flagged by library status). It guided 28 new real-data indicators: KBA marine coverage, forest certification, management, biomass and protection, net forest change, threatened endemics, Meijer plastic, 5 OHI goals, LULUCF/deforestation CO₂, N₂O, agricultural CH₄, agricultural water, fisheries, low-elevation population, precipitation, depletion and damage, the crop index, land area, global forest and CO₂ ppm. The catalogue grows from 176 to 204 indicators. |
| Case-study spreadsheet for a country not in the app, usable as an import template | `inst/extdata/case_study/Liberia_biodiversity_case_study.xlsx` (README, Data, Indicators, Sources, Policies, Data_dictionary, QA_notes) has 1,444 real observations and 11 dated policies. It can be downloaded from Data → Import. The importer now opens the `Data` sheet (or `long_format`) by default, and the policy upload uses a `Policies` sheet. This also fixes v3.0's documented template, which opened on README. |
| Keep modelled data where none exist, explaining the derivation | Every modelled indicator has a `model_method` text giving its range, trend, noise, band, v18 provenance and where to find real data. It appears in the Explorer provenance box and About tab, in Data → Source library → Modelled indicators, in the report methods section (with a per-indicator provenance table) and in the case study's QA sheet. New real-data indicators are never simulated (`model = FALSE`). |
| Precedence | user > live API > library > modelled, never spliced (tested). |


## 8. Optimization 3: reference database, real data only, global analytics (v4.0)

| Request | Implementation |
|---|---|
| Use the attached reference workbook to update the indicators, adding new ones | All 112 Master Register entries are crosswalked to catalogue ids (`data-raw/build_reference_db.py`; 105 linked, 7 are frameworks or classifications). 32 indicators were added (catalogue now 236): 18 with real data and 14 register indicators awaiting open data. Every linked indicator carries its register metadata (custodian, method, scale, SDG/GBF, IPBES, NCP, CICES, inputs, transferability, maturity, limitations), shown in Explorer → About, the Reference module, the AI context and reports. |
| Use the "Biodiversity Data Sources" tab: access all sources, identify new ones, establish access to real datasets | Each of the 24 sources was reviewed and given an access status: 6 in the data library, 1 live API, 9 substituted by an equivalent open dataset, 8 reference only, with route and rationale (`inst/extdata/reference/data_sources.csv`). New real datasets: Human Footprint 2000–2013 (national means and % intact land, computed from the published rasters), Germanwatch CRI 2025, Ecological Footprint and Biocapacity (NFBA 2025 edition), EPA/NOAA sea level, JRC surface water, wetland extent, fossil-fuel subsidies, IAS legislation, Nagoya Protocol, SEEA, small-scale fisheries, IUU instruments, domestic material consumption (UN SDG), endemic and threatened invertebrates (IUCN), global fish stocks (FAO), mismanaged plastic (Jambeck), urban land and low-elevation land (WDI). Library: 391,260 observations, 125 indicators, 250 countries, now from 1990. |
| Replace all synthetic data with real data | Synthetic generation is off by default (`BIODIV_MODELLED=false`). Views contain observed and user data only (tested). Indicators without open data show "Awaiting data" with sources; pickers list only indicators with data; "(modelled)" labels were removed from publisher names; reports state that all values are real. |
| Add a section for global trends and spatial analytics | New **Global** module (`R/18_global.R`, `R/42_mod_global.R`): world dashboard, global trends (median/IQR, weighted means, balanced panel, regional trends, distributions, % of countries improving, largest changes), spatial analytics (level/change maps, global Moran's I with permutation test, LISA, Gi*, Moran scatterplot, latitudinal gradient, Gini), data and methods. Covers every library country. |
| Update the rest of the app, documentation, methodology and reports | New **Reference** module covering all six sheets. Home cards and texts, tour, case studies and glossary (including the Definitions sheet) updated. About/methods expanded. Reports gain *Global context & spatial patterns* and *Indicator reference metadata* sections, world maps of all countries, a real-data methods statement, and table rendering for snapshot indicators. README, DATA_LIBRARY and this audit updated; Liberia case study rebuilt (1,846 observations, 99 indicators). |
| Rename the main title | "Biodiversity Indicator Analytics Platform" (navbar, window title, About, reports, citation, API, AI prompt). |
