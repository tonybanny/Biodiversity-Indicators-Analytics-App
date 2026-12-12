# =============================================================================
# 16_learn.R — teaching content: glossary, case studies, quiz, guided tour
# =============================================================================

GLOSSARY <- tibble::tribble(
  ~term, ~definition, ~category,
  "Biodiversity", "The variability among living organisms from all sources, including diversity within species, between species and of ecosystems (CBD Article 2).", "Concepts",
  "Indicator", "A measurable variable used to track the state of, or change in, a system relative to a reference or target.", "Concepts",
  "Essential Biodiversity Variables", "A minimum set of measurements (genetic composition, species populations, species traits, community composition, ecosystem structure and function) needed to study and report biodiversity change.", "Concepts",
  "DPSIR", "Drivers–Pressures–State–Impact–Response: a causal framework linking human activities (drivers) to environmental pressures, the resulting state of nature, impacts on people and nature, and societal responses.", "Frameworks",
  "Kunming-Montreal Global Biodiversity Framework", "The 2022 CBD agreement with 4 long-term goals (A–D) and 23 action-oriented targets for 2030, including the '30x30' conservation target (Target 3).", "Frameworks",
  "30x30", "GBF Target 3: effectively conserve and manage at least 30% of terrestrial, inland water, coastal and marine areas by 2030.", "Frameworks",
  "Aichi Targets", "The 20 CBD targets of the Strategic Plan for Biodiversity 2011–2020; most were not fully met.", "Frameworks",
  "SDG 15", "Sustainable Development Goal 15, Life on Land: protect, restore and promote sustainable use of terrestrial ecosystems and halt biodiversity loss.", "Frameworks",
  "Red List Index", "Aggregate measure of extinction risk across fully assessed species groups; 1 = all species Least Concern, 0 = all Extinct (SDG 15.5.1).", "Indicators",
  "Living Planet Index", "Average relative change in population sizes of monitored vertebrate populations since 1970.", "Indicators",
  "Key Biodiversity Area", "Site contributing significantly to the global persistence of biodiversity, identified with standard criteria (KBA).", "Indicators",
  "OECM", "Other effective area-based conservation measure: a non-protected area governed and managed in ways that achieve long-term conservation outcomes.", "Indicators",
  "Biodiversity Intactness Index", "Estimated average abundance of originally present species relative to an intact reference state.", "Indicators",
  "Protected area", "A clearly defined geographical space, recognised, dedicated and managed to achieve long-term conservation of nature (IUCN).", "Indicators",
  "Modelled data", "In this platform: illustrative series generated deterministically for indicators without an open API. Useful for learning the workflow; not evidence.", "Data",
  "Observed data", "Values retrieved from the cited primary source (World Bank WDI, UN SDG Database, GBIF) or uploaded by users.", "Data",
  "Gap filling", "Estimating missing values between observations (linear, spline or last-observation-carried-forward). Filled values are flagged.", "Data",
  "Mann-Kendall test", "Non-parametric test for a monotonic trend; robust to non-normality and outliers.", "Statistics",
  "Sen's slope", "Median of all pairwise slopes — a robust estimate of the rate of change per year.", "Statistics",
  "LOESS", "Locally weighted regression smoothing; the span controls how local (wiggly) the fit is. The platform can choose it by leave-one-out cross-validation.", "Statistics",
  "GAM", "Generalised additive model: a regression with smooth functions; the basis dimension k caps flexibility and is checked with the k-index.", "Statistics",
  "Confidence interval", "Range expected to contain the true parameter (e.g. the trend line) in a stated share of repeated samples.", "Statistics",
  "Prediction interval", "Range expected to contain a future observation; wider than a confidence interval.", "Statistics",
  "Stationarity", "A series whose statistical properties do not change over time. Tested with ADF (null: non-stationary) and KPSS (null: stationary).", "Statistics",
  "ARIMA", "AutoRegressive Integrated Moving Average time-series model; order selected by AICc.", "Statistics",
  "ETS", "Error–Trend–Seasonality exponential smoothing state-space model.", "Statistics",
  "MASE", "Mean absolute scaled error: forecast error relative to a naive forecast; < 1 beats the naive method.", "Statistics",
  "AIC", "Akaike information criterion: trades off fit and complexity; lower is better (compare only models on the same data).", "Statistics",
  "Structural break", "A point where the level or slope of a series changes abruptly; detected with the Bai-Perron method (strucchange).", "Statistics",
  "Interrupted time series", "Segmented regression estimating level and slope changes after an intervention compared with a counterfactual trend.", "Statistics",
  "Difference-in-differences", "Compares the change in a treated unit with the change in comparison units over the same period; requires parallel pre-trends.", "Statistics",
  "False discovery rate", "Expected share of false positives among significant results; controlled with the Benjamini-Hochberg adjustment.", "Statistics",
  "Getis-Ord Gi*", "Local spatial statistic identifying clusters of high (hotspots) or low (coldspots) values among neighbours.", "Statistics",
  "Composite index", "Aggregation of normalised indicators with weights; results depend on normalisation, weighting and aggregation choices.", "Statistics",
  "Benefit transfer", "Estimating ecosystem-service values by applying unit values from other studies to new areas; gives order-of-magnitude estimates.", "Economics",
  "Natural capital", "The stock of renewable and non-renewable natural resources that yields a flow of benefits to people.", "Economics"
)

# Terms from the reference database's Definitions sheet + v4 spatial terms
GLOSSARY <- dplyr::bind_rows(
  GLOSSARY,
  tibble::tribble(~term, ~definition, ~category,
    "Moran's I", "Global measure of spatial autocorrelation: positive when neighbouring countries have similar values, negative when dissimilar; tested by random permutation.", "Spatial",
    "LISA", "Local Indicators of Spatial Association (local Moran's I): flags High-High and Low-Low clusters and High-Low / Low-High outliers for each country.", "Spatial",
    "Balanced panel", "A set of countries that report in (nearly) every year, so that changes in an aggregate are not caused by countries entering or leaving the sample.", "Statistics",
    "Human Footprint", "Cumulative human pressure on land (0-50) combining built environments, population density, night-time lights, cropland, pasture, roads, railways and navigable waterways.", "Pressures"),
  if (nrow(REFERENCE$definitions)) tibble::tibble(term = REFERENCE$definitions[[1]], definition = REFERENCE$definitions[[2]],
                                                  category = "Reference database") else NULL
)
GLOSSARY <- GLOSSARY[!duplicated(tolower(GLOSSARY$term)), ]

CASE_STUDIES <- list(
  list(id = "brazil_forest", title = "Deforestation policy in the Brazilian Amazon",
       level = "Policy · Intermediate", country = "BRA", indicator = "forest_pct", module = "policy",
       text = "Brazil's PPCDAm (2004) and the revised Forest Code (2012) are classic cases for intervention analysis. Open the forest-area series, overlay policy events and run an interrupted time-series at 2004. Ask: did the rate of forest loss change? What else changed at the same time (commodity prices, enforcement)?"),
  list(id = "pa_30x30", title = "Are countries on track for 30x30?",
       level = "Policy · Beginner", country = "COL", indicator = "pa_total", module = "targets",
       text = "Use Scenarios & Targets with the GBF Target 3 preset. Compare the required annual increase in protected-area coverage with the observed Sen slope. Which countries would reach 30% by 2030 at current rates?"),
  list(id = "air_quality", title = "Air pollution and development",
       level = "Research · Intermediate", country = "IND", indicator = "pm25", module = "lab",
       text = "Explore PM2.5 exposure against GDP per capita in the animated bubble chart (Compare → Bubble). Is there evidence of an environmental Kuznets curve? Why are cross-country correlations not causal?"),
  list(id = "renewables", title = "Energy transition as a biodiversity response",
       level = "Teaching · Beginner", country = "DEU", indicator = "renew_cons", module = "explorer",
       text = "Look at renewable energy consumption since 2000. Fit linear, LOESS and GAM trends — how do the conclusions differ? Then forecast to 2033 and compare model accuracy (MASE)."),
  list(id = "fisheries", title = "Fisheries pressure in coastal states",
       level = "Research · Advanced", country = "IDN", indicator = "aquaculture", module = "compare",
       text = "Compare aquaculture and capture-fisheries production across South-East Asian countries using indexed values (base year = 100). What does the divergence imply for wild-stock pressure and for mangroves?"),
  list(id = "global_footprint", title = "Is human pressure spatially clustered?",
       level = "Research · Intermediate", country = "BRA", indicator = "human_fp", module = "global",
       text = "Open Global → Spatial analytics with the Human Footprint Index (2013). Is Moran's I significant? Where are the High-High clusters, and are there low-pressure outliers inside high-pressure regions? Repeat with 'Change between two years' (2000→2013): which regions are intensifying fastest?"),
  list(id = "global_forest", title = "How is the world's forest cover changing?",
       level = "Teaching · Beginner", country = "WLD", indicator = "forest_pct", module = "global",
       text = "In Global → Global trends, compare the world median with the land-area-weighted mean of forest cover since 1990. Why do they differ? Tick 'Balanced panel' — does the trend change? What share of countries in each region is losing forest?"),
  list(id = "hotspots", title = "Where do pressures and poor state coincide?",
       level = "Research · Intermediate", country = "MDG", indicator = "forest_pct", module = "spatial",
       text = "Open Spatial → Hotspots. The composite risk score combines direction-aligned State and Pressure indicators, and the Getis-Ord Gi* statistic finds clusters. Which regions emerge? Then open Global → Spatial analytics: do the LISA clusters of the Human Footprint coincide with them?")
)

QUIZ <- list(
  list(q = "In the DPSIR framework, 'Fertilizer consumption' is best classified as a…", options = c("Driver", "Pressure", "State", "Response"), answer = 2,
       why = "Fertilizer use is a direct pressure on ecosystems (nutrient loading); agricultural demand would be the driver."),
  list(q = "A Red List Index value moving from 0.80 to 0.76 means…", options = c("Species are, on average, moving towards extinction", "More species were assessed", "Protected areas increased", "Populations grew"), answer = 1,
       why = "The RLI declines when species move to higher threat categories."),
  list(q = "Which test does the platform use to judge whether a trend is statistically clear?", options = c("Chi-squared", "Mann-Kendall", "Shapiro-Wilk", "Levene"), answer = 2,
       why = "Mann-Kendall is a robust non-parametric test for monotonic trends; Sen's slope gives its magnitude."),
  list(q = "GBF Target 3 commits countries to conserve at least … of land and sea by 2030.", options = c("17%", "20%", "30%", "50%"), answer = 3,
       why = "The '30x30' target replaced Aichi Target 11's 17% terrestrial / 10% marine goals."),
  list(q = "Two indicators that both trend upward over time will often show high correlation even if unrelated. The platform's remedy is…", options = c("Use more decimals", "Correlate first differences or detrended series", "Remove outliers", "Use Pearson instead of Spearman"), answer = 2,
       why = "Differencing or detrending removes shared trends that cause spurious correlation."),
  list(q = "A MASE of 0.6 for a forecast model means…", options = c("60% accuracy", "Errors are 60% of a naive forecast's errors", "The model is overfitted", "The forecast is biased"), answer = 2,
       why = "MASE < 1 means the model beats the naive (random-walk) benchmark out of sample."),
  list(q = "Values flagged 'Modelled (illustrative)' in this platform are…", options = c("Official national statistics", "Satellite observations", "Deterministic placeholders for indicators without an open API", "User uploads"), answer = 3,
       why = "They let you practise the workflow, but must not be cited as evidence."),
  list(q = "Difference-in-differences relies primarily on which assumption?", options = c("Normal errors", "Parallel pre-intervention trends", "Stationarity", "Equal sample sizes"), answer = 2,
       why = "Without parallel pre-trends, post-policy divergence cannot be attributed to the policy."),
  list(q = "A Getis-Ord Gi* 'Hotspot 95%' means…", options = c("The country has the single highest value", "High values cluster among neighbours more than expected by chance", "The country is a CI biodiversity hotspot", "Data are 95% complete"), answer = 2,
       why = "Gi* tests local clustering of high (or low) values among spatial neighbours."),
  list(q = "Benefit-transfer valuation of ecosystem services is best used for…", options = c("Precise national accounts", "Order-of-magnitude awareness and scenario comparison", "Legal compensation claims", "Tax calculations"), answer = 2,
       why = "Global unit values ignore local context; they indicate scale, not precise value.")
)

TOUR_STEPS <- list(
  list(tab = "home", sel = "#nav_settings", title = "Choose your role", text = "Open the gear menu: Researcher, Policymaker, Educator, Student or General public — the platform adapts which modules and how much statistical detail you see."),
  list(tab = "home", sel = ".bslib-input-dark-mode, #dark", title = "Light or dark", text = "Switch theme here. The gear menu lets you choose your role, switch light/dark theme, and bookmark the current view as a shareable link."),
  list(tab = "explorer", sel = "#explorer-country-label", title = "Pick a country", text = "40 countries are pre-loaded; any other country can be added from the Data Hub."),
  list(tab = "explorer", sel = "#explorer-indicator-label", title = "Search 230+ indicators", text = "Type to search; only indicators with real data for the chosen country are listed. Group them by theme, DPSIR role, GBF target or SDG with the selector above."),
  list(tab = "explorer", sel = "#explorer-trend_plot", title = "Interactive trend", text = "Filled markers are observations from the data library or live APIs; squares are your uploads. Hover for details; use the camera icon to export PNG/SVG."),
  list(tab = "explorer", sel = "#explorer-kpis", title = "Robust statistics", text = "Status calls use the Mann-Kendall test and Sen's slope, aligned with the indicator's desirable direction."),
  list(tab = "global", sel = ".nav-link[data-value='global']", title = "Global trends & spatial analytics", text = "World and regional aggregates for ~250 countries, the share of countries improving, and spatial statistics (Moran's I, LISA clusters, Gi* hot spots)."),
  list(tab = "reference", sel = ".nav-link[data-value='reference']", title = "Indicator reference database", text = "112 annotated indicators and frameworks with SDG, GBF, IPBES, NCP and CICES links, plus the 24 data sources and how the platform accesses each."),
  list(tab = "reports", sel = ".nav-link[data-value='reports']", title = "Generate reports", text = "Build HTML, Word or PDF assessments and policy briefs with figures, targets, policy timelines, projections and citations."),
  list(tab = "ai", sel = ".nav-link[data-value='ai']", title = "Ask the AI assistant", text = "Plain-language interpretations grounded in the data you are viewing — with an offline engine when no API key is set.")
)
