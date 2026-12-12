test_that("catalogue is consistent", {
  cat <- CATALOGUE_CORE
  expect_gt(nrow(cat), 150)
  expect_false(anyDuplicated(cat$id) > 0)
  expect_true(all(cat$theme %in% THEMES))
  expect_true(all(cat$dpsir %in% DPSIR_LEVELS))
  expect_true(all(cat$dir %in% c(-1, 0, 1)))
  expect_true(all(cat$min_b <= cat$max_b))
  codes <- unlist(strsplit(stats::na.omit(cat$gbf), ";"))
  expect_true(all(codes %in% names(GBF_LABELS)))
  expect_true(all(unname(LEGACY_NAME_MAP) %in% cat$id))
})

test_that("country matching handles names, codes and World Bank spellings", {
  expect_equal(match_country(c("Russian Federation", "Egypt, Arab Rep.", "USA", "br", "Côte d'Ivoire", "World")),
               c("RUS", "EGY", "USA", "BRA", "CIV", "WLD"))
  expect_true(is.na(match_country("Atlantis")))
})

test_that("modelled data are deterministic, bounded and flagged", {
  m1 <- generate_modelled(CATALOGUE_CORE[CATALOGUE_CORE$id %in% c("rli", "forest_pct", "insect_trend", "g_temp"), ], c("BRA", "KEN", "WLD"), 2000:2023)
  m2 <- generate_modelled(CATALOGUE_CORE[CATALOGUE_CORE$id %in% c("rli", "forest_pct", "insect_trend", "g_temp"), ], c("BRA", "KEN", "WLD"), 2000:2023)
  expect_identical(m1$value, m2$value)
  expect_true(all(m1$data_type == "modelled"))
  rli <- m1[m1$indicator_id == "rli", ]
  expect_true(all(rli$value >= 0 & rli$value <= 1 & rli$lower >= 0 & rli$upper <= 1))
  expect_true(all(m1$lower <= m1$value & m1$value <= m1$upper))
  expect_equal(unique(m1$iso3[m1$indicator_id == "g_temp"]), "WLD")          # global aggregates only for World
  expect_false("WLD" %in% m1$iso3[m1$indicator_id == "forest_pct"])
})

test_that("build_view never splices observed and modelled series", {
  mod <- generate_modelled(CATALOGUE_CORE[CATALOGUE_CORE$id == "forest_pct", ], c("BRA", "KEN"), 2000:2023)
  obs <- conform_obs(tibble::tibble(iso3 = "BRA", indicator_id = "forest_pct", year = 2015:2020, value = 60, data_type = "observed"))
  v <- build_view(obs, mod, NULL, CATALOGUE_CORE)
  bra <- get_obs(v, "forest_pct", "BRA")
  expect_equal(unique(bra$data_type), "observed")
  expect_equal(nrow(bra), 6)
  expect_equal(unique(get_obs(v, "forest_pct", "KEN")$data_type), "modelled")
  expect_equal(nrow(get_obs(v, "forest_pct", c("BRA", "KEN"), include_modelled = FALSE)), 6)
})

test_that("Mann-Kendall / Sen slope recover a known trend", {
  set.seed(42); x <- 2000:2022; y <- 10 + 0.5 * (x - 2000) + rnorm(23, 0, 0.3)
  mk <- mann_kendall(x, y)
  expect_lt(mk$p, 0.001); expect_equal(mk$slope, 0.5, tolerance = 0.05)
  expect_true(mk$slope_lo < 0.5 && mk$slope_hi > 0.5)
  flat <- mann_kendall(x, rnorm(23)); expect_gt(flat$p, 0.01)
  s <- series_summary(tibble::tibble(year = x, value = y, data_type = "observed"), list(dir = -1))
  expect_equal(s$status, "Deteriorating")
})

test_that("percent change is safe for zero and negative bases", {
  expect_true(is.na(pct_change(0, 5)))
  expect_equal(pct_change(-2, -1), 50)
  expect_equal(pct_change(10, 5), -50)
})

test_that("smoothers, breaks and forecasts behave", {
  set.seed(1); x <- 2000:2023; y <- c(0.8 - 0.002 * (0:11), 0.75 - 0.006 * (0:11)) + rnorm(24, 0, 0.002)
  for (m in c("linear", "loess", "gam", "sen")) {
    f <- fit_trend(x, y, m, min_b = 0, max_b = 1)
    expect_true(all(f$fit$lo >= 0 & f$fit$hi <= 1)); expect_true(nchar(f$info$label) > 10)
  }
  b <- detect_breaks(x, y); expect_true(any(abs(b$years - 2012) <= 2))
  fs <- forecast_suite(x, y, 10, c(80, 95), min_b = 0, max_b = 1)
  expect_null(fs$error)
  expect_true(all(fs$fc$lo >= 0 & fs$fc$hi <= 1))                 # bounded intervals
  expect_true(all(c("RMSE", "MASE") %in% names(fs$accuracy)))
  expect_true(fs$best %in% FORECAST_MODELS)
  expect_true(all(fs$fc$lo[fs$fc$level == 95] <= fs$fc$lo[fs$fc$level == 80] + 1e-12))
})

test_that("interrupted time series detects a level shift", {
  set.seed(3); x <- 2000:2022; y <- 50 + 0.2 * (x - 2000) + ifelse(x >= 2010, -5, 0) + rnorm(23, 0, 0.5)
  its <- interrupted_ts(x, y, 2010)
  expect_lt(its$coefs$estimate[3], -3); expect_lt(its$coefs$p_value[3], 0.01)
  expect_match(interrupted_ts(x, y, 2001)$error, "Need")
})

test_that("difference-in-differences recovers a treatment effect", {
  set.seed(5)
  panel <- expand.grid(iso3 = c("AAA", "BBB", "CCC", "DDD"), year = 2000:2020, stringsAsFactors = FALSE)
  panel$value <- 10 + 0.1 * (panel$year - 2000) + rnorm(nrow(panel), 0, 0.2) + ifelse(panel$iso3 == "AAA" & panel$year >= 2012, 2, 0)
  d <- did_estimate(panel, "AAA", 2012)
  expect_gt(d$att, 1); expect_lt(d$p, 0.05)
})

test_that("target assessment classifies progress", {
  x <- 2010:2023
  on <- target_assess(x, 10 + 1.5 * (x - 2010), 40, 2030, 2015); expect_equal(on$status, "On track")
  away <- target_assess(x, 20 - 0.5 * (x - 2010), 30, 2030, 2015); expect_equal(away$status, "Moving away")
  done <- target_assess(x, 10 + 2 * (x - 2010), 30, 2030, 2015); expect_equal(done$status, "Achieved")
  above <- target_assess(x, 38 + 0.1 * (x - 2010), 30, 2030, 2020, "increase"); expect_equal(above$status, "Achieved"); expect_equal(above$progress, 100)
  cut <- target_assess(x, 100 - 1 * (x - 2010), 50, 2030, 2020, "decrease"); expect_true(cut$status %in% c("Moderate progress", "Insufficient progress", "On track"))
})

test_that("correlation, clustering and composite index", {
  set.seed(2); w <- data.frame(a = cumsum(rnorm(20)), b = cumsum(rnorm(20)), c = rnorm(20))
  w$d <- w$a * 2 + rnorm(20, 0, .1)
  cr <- correlation_analysis(w, "pearson", "levels")
  expect_gt(cr$r["a", "d"], 0.95); expect_equal(dim(cr$p), c(4, 4))
  M <- matrix(c(rnorm(10, 0), rnorm(10, 5), rnorm(10, 0), rnorm(10, 5)), ncol = 2, dimnames = list(paste0("C", 1:20), c("x", "y")))
  cl <- cluster_countries(M, "auto"); expect_true(cl$k >= 2)
  ci <- composite_index(M, c(x = 1, y = 1), c(x = 1, y = -1)); expect_equal(length(ci$score), 20)
  expect_true(all(ci$score >= 0 & ci$score <= 100))
})

test_that("validation flags common problems", {
  df <- tibble::tibble(iso3 = c("BRA", "BRA", NA, "KEN", "KEN"), subunit = NA, indicator_id = c("forest_pct", "forest_pct", "forest_pct", "rli", "rli"),
                       year = c(2020, 2020, 2021, 2020, 1800), value = c(50, 51, 40, 1.5, 0.8), lower = NA, upper = NA)
  v <- validate_observations(df, CATALOGUE_CORE, c("Brazil", "Brazil", "Atlantis", "Kenya", "Kenya"))
  st <- stats::setNames(v$summary$status, v$summary$check)
  expect_equal(st[["Country names"]], "fail"); expect_equal(st[["Years"]], "fail")
  expect_equal(st[["Duplicates"]], "warn"); expect_equal(st[["Physical bounds"]], "fail")
  expect_lt(v$score, 60)
})

test_that("importer detects layouts and standardises", {
  wide <- data.frame(country = c("Colombia", "PER"), indicator = "Wetland Extent Index", `2018` = c(.7, .6), `2019` = c(.69, .59), check.names = FALSE)
  expect_equal(detect_layout(wide), "wide_years")
  s <- standardise_upload(wide, guess_mapping(wide), "wide_years")
  expect_equal(sort(unique(s$iso3)), c("COL", "PER")); expect_equal(unique(s$indicator_id), "wetland"); expect_equal(nrow(s), 4)
  long <- data.frame(Country = "Kenya", Variable = "Brand new metric", Year = c("2020-06-30", "2021-06-30"), Value = c("1,200", "1,300"))
  s2 <- standardise_upload(long, guess_mapping(long), detect_layout(long))
  expect_equal(s2$year, c(2020L, 2021L)); expect_equal(s2$value, c(1200, 1300)); expect_true(startsWith(s2$indicator_id[1], "u_"))
  nr <- new_indicator_rows(s2); expect_equal(nrow(nr), 1); expect_true(nr$custom)
})

test_that("gap filling flags imputed values", {
  d <- tibble::tibble(iso3 = "BRA", subunit = NA, indicator_id = "x", year = c(2000L, 2001L, 2004L, 2010L), value = c(1, 2, 5, 11),
                      lower = NA, upper = NA, data_type = "observed", source = "s", dataset = "d", retrieved = NA)
  g <- gap_fill(d, "linear", 3)
  expect_equal(sum(g$data_type == "imputed"), 2)       # 2002-2003 filled, 2005-2009 gap too long
  expect_equal(g$value[g$year == 2002], 3)
})

test_that("policy search and hotspot statistic work", {
  p <- policies_for(POLICY_CURATED, "BRA", 2000:2023, query = "forest")
  expect_true(any(grepl("Forest Code", p$title)))
  expect_true(all(p$scope %in% c("National", "Global", "Regional")))
  set.seed(9); lon <- runif(20, -60, 60); lat <- runif(20, -40, 40); x <- ifelse(lon > 30, 5, 0) + rnorm(20, 0, .3)
  z <- getis_ord_gi_star(x, lon, lat, 4); expect_gt(mean(z[lon > 30]), mean(z[lon <= 30]))
})

test_that("citations and offline AI produce text", {
  cs <- cite_sources(CATALOGUE_CORE[CATALOGUE_CORE$id %in% c("forest_pct", "rli"), ])
  expect_true(all(grepl("@misc", cs$bibtex))); expect_true(all(grepl("TY  - DATA", cs$ris)))
  ctx <- list(country = "Brazil", indicator = "Forest area", unit = "%", theme = "Terrestrial Ecosystems", n_obs = 20, period = "2000-2020",
              first_value = 60, latest_value = 58, pct_change = -3.3, sen_slope_per_year = -0.1, mann_kendall_p = 0.001,
              status = "Deteriorating", direction = "higher is better", data_types = "modelled", gbf_targets = "T1", sdg_target = "15.1.1")
  a <- ai_offline_answer("What policies could help?", ctx, CATALOGUE_CORE)
  expect_match(a, "T1|T2|T3"); expect_match(ai_offline_answer("Explain the trend", ctx), "modelled placeholders")
})

test_that("data library loads real observations with provenance", {
  lib <- load_library(c("BRA", "LBR", "WLD"))
  expect_gt(nrow(lib), 3000)
  expect_true(all(lib$data_type == "observed"))
  expect_true(all(startsWith(lib$dataset, "library:")))
  expect_true(all(c("forest_pct", "rli", "epi", "nd_vuln", "ohi") %in% lib$indicator_id))
  expect_true(all(LIBRARY_MANIFEST$indicator_id %in% CATALOGUE_CORE$id))
  # EPI 2024 and ND-GAIN 2023 values mined from the published tables
  expect_equal(lib$value[lib$iso3 == "LBR" & lib$indicator_id == "epi"], 34.1)
  expect_equal(lib$value[lib$iso3 == "LBR" & lib$indicator_id == "nd_vuln"], 0.538)
  expect_true(all(CATALOGUE_CORE$in_library[CATALOGUE_CORE$id %in% LIBRARY_MANIFEST$indicator_id]))
})

test_that("precedence is user > live API > library > modelled, never spliced", {
  cat <- CATALOGUE_CORE[CATALOGUE_CORE$id == "forest_pct", ]
  mod <- generate_modelled(cat, c("BRA", "KEN", "LBR"), 2000:2023)
  lib <- load_library(c("BRA", "KEN"), "forest_pct")
  api <- conform_obs(tibble::tibble(iso3 = "KEN", indicator_id = "forest_pct", year = 2018:2020, value = 6, data_type = "observed", dataset = "api:wdi"))
  usr <- conform_obs(tibble::tibble(iso3 = "BRA", indicator_id = "forest_pct", year = 2020, value = 50, data_type = "user", dataset = "u1"))
  v <- build_view(api, mod, usr, CATALOGUE_CORE, lib)
  expect_equal(unique(get_obs(v, "forest_pct", "BRA")$data_type), "user")
  expect_equal(unique(get_obs(v, "forest_pct", "KEN")$dataset), "api:wdi")
  expect_equal(unique(get_obs(v, "forest_pct", "LBR")$data_type), "modelled")
  v2 <- build_view(NULL, mod, NULL, CATALOGUE_CORE, lib)
  expect_true(all(startsWith(get_obs(v2, "forest_pct", "KEN")$dataset, "library:")))
})

test_that("v4 is real-data only and every indicator documents its data status", {
  expect_false(isTRUE(CONFIG$generate_modelled))
  cat <- CATALOGUE_CORE
  expect_true(all(nzchar(cat$model_method)))
  expect_true(all(cat$feed %in% c("Library", "Library + live API", "Live API", "Awaiting data")))
  aw <- cat[cat$feed == "Awaiting data", ]
  expect_true(all(grepl("^Awaiting data", aw$model_method)))
  expect_false(any(grepl("\\.\\.", aw$model_method)))
  P <- init_platform()
  expect_false(any(dplyr::bind_rows(P$view$by_ind)$data_type == "modelled"))
  expect_gt(length(P$view$by_ind), 100)
})

test_that("reference database: all six sheets load and link to the catalogue", {
  expect_equal(nrow(REFERENCE$register), 112)
  expect_equal(nrow(REFERENCE$data_sources), 24)
  expect_gt(nrow(REFERENCE$organisations), 20)
  expect_gt(nrow(REFERENCE$crosswalk), 10)
  expect_gt(nrow(REFERENCE$definitions), 10)
  expect_gt(nrow(REFERENCE$readme), 8)
  expect_true(all(REGISTER_LINKS$indicator_id %in% CATALOGUE_CORE$id))
  cov <- register_coverage(CATALOGUE_CORE)
  expect_gt(sum(cov$platform_status == "Real data in platform"), 45)
  expect_true(all(c("rle", "mti", "msa", "water_fp", "intact_land", "cri") %in% CATALOGUE_CORE$id))
  rli <- CATALOGUE_CORE[CATALOGUE_CORE$id == "rli", ]
  expect_equal(rli$ref_id, "G002"); expect_true(nzchar(rli$ref_ipbes)); expect_true(nzchar(rli$ref_limits))
  expect_true(all(REFERENCE$data_sources$`Platform access status` %in%
    c("In data library", "Live API", "Substituted by equivalent open data", "Reference only (no open national data)")))
})

test_that("new real datasets from the data-source tab are in the library", {
  lib <- load_library(c("BRA", "NLD", "LBR"))
  hf <- lib[lib$indicator_id == "human_fp", ]
  expect_true(all(c(2000, 2005, 2010, 2013) %in% hf$year))
  expect_true(all(hf$value >= 0 & hf$value <= 50))
  expect_gt(hf$value[hf$iso3 == "NLD" & hf$year == 2013], hf$value[hf$iso3 == "BRA" & hf$year == 2013])
  expect_equal(lib$value[lib$iso3 == "LBR" & lib$indicator_id == "cri"], 0.130484, tolerance = 1e-6)
  w <- load_library("WLD")
  expect_true(all(c("g_sea_level", "g_fish_stocks", "g_temp", "g_co2") %in% w$indicator_id))
})

test_that("global trends and spatial analytics engine", {
  P <- init_platform()
  pn <- global_panel(P, "forest_pct", c(2000, 2020))
  expect_gt(length(unique(pn$iso3)), 180)
  a <- global_aggregate(pn, "pop", balanced = TRUE)
  expect_true(all(a$q25 <= a$median & a$median <= a$q75))
  expect_true(all(a$wmean >= a$min & a$wmean <= a$max, na.rm = TRUE))
  tc <- trend_classes(pn, 1, c(2000, 2020))
  expect_true(all(tc$class %in% c("Improving", "Deteriorating", "No significant trend")))
  v <- pn[pn$year == 2015, ]
  s <- spatial_stats(v, ind_meta(P$catalogue, "forest_pct"), k = 6, nsim = 199)
  expect_true(s$moran$I > 0 && s$moran$p < 0.05)
  expect_true(all(s$values$cluster %in% names(LISA_COLS)))
  # Moran's I on a random field is near its expectation
  set.seed(3); W <- knn_weights(runif(80, -180, 180), runif(80, -60, 70), 5)
  expect_lt(abs(morans_i(rnorm(80), W, 199)$I), 0.25)
  ch <- change_between(pn, 2000, 2020)
  expect_true(all(ch$year_2 > ch$year_1))
  cc <- concentration(c(rep(1, 9), 91)); expect_gt(cc$gini, 0.8); expect_equal(cc$top10, 91)
  gs <- global_indicator_summary(P)
  expect_true(all(c("g_temp", "g_co2", "g_rli") %in% gs$id))
})

test_that("Liberia case-study workbook imports as a template", {
  f <- file.path(APP_ROOT, "inst", "extdata", "case_study", "Liberia_biodiversity_case_study.xlsx")
  expect_true(file.exists(f))
  expect_equal(default_data_sheet(f), "Data")
  df <- read_table_any(f)
  expect_equal(detect_layout(df), "long")
  s <- standardise_upload(df, guess_mapping(df), "long")
  expect_true(all(s$iso3 == "LBR"))
  expect_false(any(is.na(s$value)))
  expect_gt(length(unique(s$indicator_id)), 60)
  expect_equal(length(unique(s$indicator_id[startsWith(s$indicator_id, "u_")])), 2)
  v <- validate_observations(s, CATALOGUE_CORE, df$country)
  expect_true(is.list(v) || is.data.frame(v))
  pol <- read_table_any(f, sheet = "Policies")
  expect_true(all(c("country", "year", "title", "type", "description", "url") %in% names(pol)))
  expect_true(all(match_country(pol$country) == "LBR"))
  # the documented upload template now opens on its data sheet, not README
  tmp <- tempfile(fileext = ".xlsx"); write_upload_template(tmp, CATALOGUE_CORE)
  expect_equal(default_data_sheet(tmp), "long_format")
})

test_that("source registry is built from the portal workbook", {
  r <- readr::read_csv(file.path(APP_ROOT, "inst", "extdata", "source_registry.csv"), show_col_types = FALSE)
  expect_gt(nrow(r), 500)
  expect_true(all(c("scope", "source", "url", "indicator_ids", "library_status") %in% names(r)))
  ids <- unique(unlist(strsplit(stats::na.omit(r$indicator_ids), ";")))
  expect_true(all(ids %in% CATALOGUE_CORE$id))
})
