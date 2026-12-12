# =============================================================================
# data-raw/build_data_library.R — build the internal data library
#
# Creates  inst/extdata/library/library_observations.csv.xz  (all countries)
#          inst/extdata/library/library_manifest.csv          (provenance)
# from openly licensed sources that are mirrored as plain CSV on GitHub, so the
# library can be rebuilt anywhere without API keys or interactive portals:
#
#   WDI  World Bank World Development Indicators — Gapminder open-numbers mirror
#        github.com/open-numbers/ddf--open_numbers--world_development_indicators
#   SDG  UN SDG Global Database — Gapminder open-numbers mirror (2020 vintage)
#        github.com/open-numbers/ddf--unstats--sdg_indicators
#   OHI  Ocean Health Index global scores 2012-2025 — github.com/OHI-Science/ohi-global
#   OWID Our World in Data dataset archive (FAO FRA 2020, IUCN 2020, FAO organic,
#        Meijer et al. 2021) — github.com/owid/owid-datasets
#   DH   datahub core datasets (NASA GISTEMP, NOAA Mauna Loa CO2) — github.com/datasets
#   MINED values extracted from published portals/report tables (ND-GAIN 2023,
#        EPI 2024 Table ES-1) — inst/extdata/library/mined_*.txt
#   LIT  literature values with full citations — inst/extdata/library/literature_values.csv
#
# Run from the project root:   Rscript data-raw/build_data_library.R
# Rebuild whenever you want fresher data (WDI mirror is refreshed regularly).
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(tidyr) })
source("R/00_config.R"); source("R/01_utils.R"); source("R/02_countries.R")
options(timeout = 300)
OUT <- "inst/extdata/library"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
YEARS <- 1990:2025
RETRIEVED <- format(Sys.Date())
GH <- "https://raw.githubusercontent.com"
WDI_BASE <- file.path(GH, "open-numbers/ddf--open_numbers--world_development_indicators/master")
SDG_BASE <- file.path(GH, "open-numbers/ddf--unstats--sdg_indicators/master")

get_csv <- function(url) {
  for (i in 1:3) {
    x <- tryCatch(readr::read_csv(url, show_col_types = FALSE, guess_max = 1e5, progress = FALSE), error = function(e) NULL)
    if (!is.null(x)) return(x)
    Sys.sleep(2)
  }
  message("  ! failed: ", url); NULL
}
valid_iso <- setdiff(COUNTRY_REGISTRY$iso3, "WLD")
manifest <- list(); obs <- list()
add <- function(d, id, provider, publisher, code, mirror, vintage, licence, method = "") {
  if (is.null(d) || !nrow(d)) { message("  - no data for ", id); return(invisible()) }
  keep_years <- if (provider == "literature") 1970:2030 else YEARS
  d <- d |> filter(is.finite(value), year %in% keep_years) |>
    mutate(indicator_id = id, dataset = paste0("library:", provider), source = publisher, retrieved = RETRIEVED)
  for (nm in c("lower", "upper")) if (!nm %in% names(d)) d[[nm]] <- NA_real_
  obs[[length(obs) + 1]] <<- d[, c("iso3", "indicator_id", "year", "value", "lower", "upper", "source", "dataset", "retrieved")]
  manifest[[length(manifest) + 1]] <<- tibble(indicator_id = id, provider = provider, publisher = publisher, original_code = code,
    mirror = mirror, vintage = vintage, licence = licence, method = method, n_countries = n_distinct(d$iso3),
    n_obs = nrow(d), first_year = min(d$year), last_year = max(d$year))
  message(sprintf("  + %-16s %6d obs, %3d countries, %d-%d", id, nrow(d), n_distinct(d$iso3), min(d$year), max(d$year)))
}

# ---------------------------------------------------------------- WDI ----------
WDI_MAP <- c(
  forest_pct = "AG.LND.FRST.ZS", forest_km2 = "AG.LND.FRST.K2", pa_total = "ER.PTD.TOTL.ZS", pa_land = "ER.LND.PTLD.ZS",
  mpa = "ER.MRN.PTMR.ZS", thr_mam = "EN.MAM.THRD.NO", thr_bird = "EN.BIR.THRD.NO", thr_fish = "EN.FSH.THRD.NO",
  thr_plant = "EN.HPT.THRD.NO", agri_land = "AG.LND.AGRI.ZS", arable = "AG.LND.ARBL.ZS", perm_crop = "AG.LND.CROP.ZS",
  fert = "AG.CON.FERT.ZS", pm25 = "EN.ATM.PM25.MC.M3", pm25_exceed = "EN.ATM.PM25.MC.ZS", co2_pc = "EN.GHG.CO2.PC.CE.AR5",
  ghg_total = "EN.GHG.ALL.MT.CE.AR5", ch4 = "EN.GHG.CH4.MT.CE.AR5", renew_cons = "EG.FEC.RNEW.ZS", renew_elec = "EG.ELC.RNEW.ZS",
  fw_withdraw = "ER.H2O.FWTL.ZS", water_stress = "ER.H2O.FWST.ZS", fw_internal = "ER.H2O.INTR.PC", water_prod = "ER.GDP.FWTL.M3.KD",
  pop_growth = "SP.POP.GROW", pop = "SP.POP.TOTL", pop_density = "EN.POP.DNST", urban = "SP.URB.TOTL.IN.ZS",
  gdp_pc = "NY.GDP.PCAP.CD", gdp_growth = "NY.GDP.MKTP.KD.ZG", energy_pc = "EG.USE.PCAP.KG.OE", fossil = "EG.USE.COMM.FO.ZS",
  agri_va = "NV.AGR.TOTL.ZS", nr_rents = "NY.GDP.TOTL.RT.ZS", cereal_yield = "AG.YLD.CREL.KG", food_prod = "AG.PRD.FOOD.XD",
  livestock = "AG.PRD.LVSK.XD", irrigated = "AG.LND.IRIG.AG.ZS", undernourish = "SN.ITK.DEFC.ZS", fish_capture = "ER.FSH.CAPT.MT",
  aquaculture = "ER.FSH.AQUA.MT", forest_depl = "NY.ADJ.DFOR.GN.ZS", forest_rents = "NY.GDP.FRST.RT.ZS", mineral_depl = "NY.ADJ.DMIN.GN.ZS",
  energy_depl = "NY.ADJ.DNGY.GN.ZS", adj_savings = "NY.ADJ.SVNG.GN.ZS", water_access = "SH.H2O.SMDW.ZS",
  # new in v3.1
  co2_lulucf = "EN.GHG.CO2.LU.MT.CE.AR5", co2_defor = "EN.GHG.CO2.LU.DF.MT.CE.AR5", n2o = "EN.GHG.N2O.MT.CE.AR5",
  ch4_ag = "EN.GHG.CH4.AG.MT.CE.AR5", fw_agri = "ER.H2O.FWAG.ZS", fish_total = "ER.FSH.PROD.MT", pop_low_elev = "EN.POP.EL5M.ZS",
  precip = "AG.LND.PRCP.MM", nat_depl = "NY.ADJ.DRES.GN.ZS", co2_damage = "NY.ADJ.DCO2.GN.ZS", pm_damage = "NY.ADJ.DPEM.GN.ZS",
  crop_prod = "AG.PRD.CROP.XD", land_area = "AG.LND.TOTL.K2",
  # new in v4.0 (reference database data sources: World Settlement Footprint / C3S proxies)
  urban_land = "AG.LND.TOTL.UR.K2", land_low_elev = "AG.LND.EL5M.ZS")
message("WDI (World Bank via Gapminder open-numbers mirror)")
for (id in names(WDI_MAP)) {
  code <- WDI_MAP[[id]]; f <- tolower(gsub("\\.", "_", code))
  d <- get_csv(sprintf("%s/datapoints/ddf--datapoints--%s--by--geo--time.csv", WDI_BASE, f))
  if (is.null(d)) next
  d <- tibble(iso3 = toupper(d$geo), year = as.integer(d$time), value = as.numeric(d[[f]])) |> filter(iso3 %in% valid_iso)
  add(d, id, "wdi", "World Bank World Development Indicators", code,
      "github.com/open-numbers/ddf--open_numbers--world_development_indicators", "WDI mirror (2026-10)", "CC BY 4.0")
}
# Global aggregates from WDI
for (p in list(c("g_pa", "ER.LND.PTLD.ZS"), c("g_forest", "AG.LND.FRST.ZS"))) {
  f <- tolower(gsub("\\.", "_", p[2]))
  d <- get_csv(sprintf("%s/datapoints/ddf--datapoints--%s--by--global--time.csv", WDI_BASE, f))
  if (!is.null(d)) add(tibble(iso3 = "WLD", year = as.integer(d$time), value = as.numeric(d[[f]])), p[1], "wdi",
                       "World Bank World Development Indicators (world aggregate)", p[2],
                       "github.com/open-numbers/ddf--open_numbers--world_development_indicators", "WDI mirror (2026-10)", "CC BY 4.0")
}

# ---------------------------------------------------------------- SDG ----------
SDG_MAP <- list(
  rli = list("er_rsk_lsti", 1), kba_terr = list("er_ptd_terrs", 1), kba_fw = list("er_ptd_frwrt", 1),
  kba_mtn = list("er_ptd_motn", 1), kba_mar = list("er_mrn_mpa", 1), mgci = list("er_mtn_grncvi", 1),
  land_degraded = list("ag_lnd_dgrd", 1), forest_cert = list("ag_lnd_frstcert", 1), forest_mgmt = list("ag_lnd_frstmgt", 1),
  forest_biomass = list("ag_lnd_frstbiopha", 1), forest_protected = list("ag_lnd_frstprct", 1), bio_oda = list("dc_oda_bdvl", 1),
  breeds_risk = list("er_rsk_lbreds", 1), pgr_access = list("er_grf_plntstor", 1 / 1000),
  water_quality = list("en_h2o_wbambq", 1), eutroph = list("en_mar_chldev", 1),
  # new in v4.0
  surface_water = list("en_wbe_pmnr", 1), water_body_pct = list("en_wbe_pmpr", 1), wetland_km2 = list("en_wbe_ndwtl", 1),
  ffs_gdp = list("er_ffs_prtspr", 1), ias_legis = list("er_ias_legis", 1), nagoya = list("er_cbd_nagoya", 1),
  seea_impl = list("er_bdy_seea", 1), ssf_access = list("er_reg_ssfrar", 1), iuu_impl = list("er_reg_unfcim", 1),
  dmc_pc = list("en_mat_domcmpc", 1, "alp"))
message("UN SDG Global Database (via Gapminder open-numbers mirror)")
sdg_dp <- jsonlite::fromJSON(file.path(SDG_BASE, "datapackage.json"))$resources$path
pick_dims <- function(d, key, prefer = NULL) {
  extra <- setdiff(names(d), c("geo_area", "year", key))
  for (e in extra) {
    tab <- sort(table(d[[e]]), decreasing = TRUE)
    pref <- intersect(c(prefer, "_T", "ALLAREA", "_Z", "BOTHSEX", names(tab)[1]), names(tab))[1]
    d <- d[d[[e]] == pref, ]
  }
  d
}
for (id in names(SDG_MAP)) {
  key <- SDG_MAP[[id]][[1]]; mult <- SDG_MAP[[id]][[2]]
  path <- sdg_dp[grepl(paste0("--", key, "--"), sdg_dp)][1]
  if (is.na(path)) { message("  - no file for ", key); next }
  d <- get_csv(file.path(SDG_BASE, path)); if (is.null(d)) next
  d <- pick_dims(d, key, if (length(SDG_MAP[[id]]) > 2) SDG_MAP[[id]][[3]])
  iso <- COUNTRY_REGISTRY$iso3[match(as.integer(d$geo_area), COUNTRY_REGISTRY$m49)]
  iso[as.integer(d$geo_area) == 1] <- "WLD"
  dd <- tibble(iso3 = iso, year = as.integer(d$year), value = as.numeric(d[[key]]) * mult) |>
    filter(!is.na(iso3)) |> group_by(iso3, year) |> summarise(value = mean(value), .groups = "drop")
  if (id == "rli") add(dd[dd$iso3 == "WLD", ], "g_rli", "sdg", "IUCN / UN SDG Global Database (world)", toupper(key),
                       "github.com/open-numbers/ddf--unstats--sdg_indicators", "SDG database mirror (2020-10)", "UN terms of use")
  add(dd[dd$iso3 != "WLD", ], id, "sdg", "UN SDG Global Database", toupper(key),
      "github.com/open-numbers/ddf--unstats--sdg_indicators", "SDG database mirror (2020-10)", "UN terms of use")
}

# ---------------------------------------------------------------- OHI ----------
message("Ocean Health Index (OHI-Science/ohi-global)")
ohi <- get_csv(file.path(GH, "OHI-Science/ohi-global/draft/eez/scores.csv"))
rg <- get_csv(file.path(GH, "OHI-Science/ohi-global/draft/eez/spatial/regions_list.csv"))
if (!is.null(ohi) && !is.null(rg)) {
  rg <- rg[rg$territory == "no" & !is.na(rg$eez_iso3), c("rgn_id", "eez_iso3")]
  OHI_MAP <- c(ohi = "Index", marine_bio = "BD", coastal_qual = "HAB", ohi_spp = "SPP", ohi_cw = "CW",
               ohi_cs = "CS", ohi_cp = "CP", ohi_fis = "FIS")
  for (id in names(OHI_MAP)) {
    d <- ohi[ohi$goal == OHI_MAP[[id]] & ohi$dimension == "score", ]
    d$iso3 <- rg$eez_iso3[match(d$region_id, rg$rgn_id)]
    d <- tibble(iso3 = d$iso3, year = as.integer(d$year), value = as.numeric(d$score)) |> filter(iso3 %in% valid_iso)
    if (id %in% c("marine_bio", "coastal_qual")) d$value <- d$value / 100   # catalogue unit 0-1
    add(d, id, "ohi", "Ocean Health Index (NCEAS, UC Santa Barbara)", paste0("goal ", OHI_MAP[[id]]),
        "github.com/OHI-Science/ohi-global (draft/eez/scores.csv)", "OHI global assessment 2012-2025", "CC BY 4.0",
        "Year = OHI assessment year (status uses the most recent data available to that assessment).")
  }
}

# ---------------------------------------------------------------- OWID ---------
message("Our World in Data dataset archive")
OWID <- file.path(GH, "owid/owid-datasets/master/datasets")
owid <- function(name) get_csv(file.path(OWID, utils::URLencode(name), utils::URLencode(paste0(name, ".csv"))))
fra <- owid("Forest land, deforestation and change (FAO, 2020)")
if (!is.null(fra)) {
  # FRA reports annual averages per period (OWID dates them at the period start, in thousand ha);
  # we place each value at the period mid-point so trends are not shifted.
  MID <- c(`1990` = 1995L, `2000` = 2005L, `2010` = 2012L, `2015` = 2017L)
  fra <- fra[!is.na(fra$Deforestation) | !is.na(fra$`Annual net change in forest area`), ]
  fra <- fra[as.character(fra$Year) %in% names(MID), ]
  fra$Year <- MID[as.character(fra$Year)]
  fra$iso3 <- match_country(fra$Entity)
  PER <- "FRA 2020 period averages (1990-2000, 2000-2010, 2010-2015, 2015-2020) placed at period mid-points (1995, 2005, 2012, 2017)."
  add(fra |> transmute(iso3, year = as.integer(Year), value = Deforestation) |> filter(iso3 %in% valid_iso), "defor", "owid",
      "FAO Global Forest Resources Assessment 2020", "Deforestation (thousand ha/yr)", "github.com/owid/owid-datasets", "FRA 2020", "CC BY 4.0", PER)
  add(fra |> transmute(iso3, year = as.integer(Year), value = `Annual net change in forest area`) |> filter(iso3 %in% valid_iso),
      "forest_netchange", "owid", "FAO Global Forest Resources Assessment 2020", "Net change in forest area (thousand ha/yr)",
      "github.com/owid/owid-datasets", "FRA 2020", "CC BY 4.0", PER)
  w <- fra[fra$Entity == "World", ]
  add(tibble(iso3 = "WLD", year = as.integer(w$Year), value = w$Deforestation / 1000), "g_defor", "owid",
      "FAO Global Forest Resources Assessment 2020 (world)", "Deforestation", "github.com/owid/owid-datasets", "FRA 2020", "CC BY 4.0")
}
end <- owid("Endemic vertebrate species by country (IUCN, 2020)")
if (!is.null(end)) {
  end$iso3 <- match_country(end$Entity)
  tot <- grep("total endemic", names(end), value = TRUE); thr <- grep("threatened endemic", names(end), value = TRUE)
  add(tibble(iso3 = end$iso3, year = as.integer(end$Year), value = rowSums(end[, tot], na.rm = TRUE)) |> filter(iso3 %in% valid_iso),
      "endemic", "owid", "IUCN Red List (2020) via Our World in Data", "Endemic vertebrates", "github.com/owid/owid-datasets", "IUCN 2020-1", "IUCN terms",
      "Sum of endemic species in comprehensively assessed vertebrate groups (mammals, birds, amphibians, selected reptiles, sharks & rays, etc.).")
  add(tibble(iso3 = end$iso3, year = as.integer(end$Year), value = rowSums(end[, thr], na.rm = TRUE)) |> filter(iso3 %in% valid_iso),
      "endemic_thr", "owid", "IUCN Red List (2020) via Our World in Data", "Threatened endemic vertebrates", "github.com/owid/owid-datasets", "IUCN 2020-1", "IUCN terms")
}
org <- owid("Share of arable land which is organic - OWID based on FAO")
if (!is.null(org)) {
  org$iso3 <- match_country(org$Entity)
  add(tibble(iso3 = org$iso3, year = as.integer(org$Year), value = org[[3]]) |> filter(iso3 %in% valid_iso), "organic", "owid",
      "FAOSTAT via Our World in Data", "Organic share of arable land", "github.com/owid/owid-datasets", "FAOSTAT (OWID archive)", "CC BY 4.0")
}
mei <- owid("Plastic ocean pollution (Meijer et al. 2021)")
if (!is.null(mei)) {
  mei$iso3 <- match_country(mei$Entity)
  add(tibble(iso3 = mei$iso3, year = as.integer(mei$Year), value = mei[["Mismanaged waste emitted to the ocean (metric tons year-1)"]]) |>
        filter(iso3 %in% valid_iso), "plastic_ocean", "owid", "Meijer et al. 2021, Science Advances", "Plastic emitted to ocean",
      "github.com/owid/owid-datasets", "Meijer et al. 2021 (2015 estimate)", "CC BY 4.0", "Modelled river and coastal emissions of plastic to the ocean (2015).")
}

inv <- owid("Endemic and threatened invertebrate species by country (IUCN, 2020)")
if (!is.null(inv)) {
  inv$iso3 <- match_country(inv$Entity)
  tot <- grep("endemic", names(inv), value = TRUE, ignore.case = TRUE); tot <- tot[!grepl("threatened", tot, ignore.case = TRUE)]
  thr <- grep("threatened endemic", names(inv), value = TRUE, ignore.case = TRUE)
  if (length(tot)) add(tibble(iso3 = inv$iso3, year = as.integer(inv$Year), value = rowSums(inv[, tot, drop = FALSE], na.rm = TRUE)) |> filter(iso3 %in% valid_iso),
      "endemic_inv", "owid", "IUCN Red List (2020) via Our World in Data", "Endemic invertebrates", "github.com/owid/owid-datasets", "IUCN 2020-1", "IUCN terms")
  if (length(thr)) add(tibble(iso3 = inv$iso3, year = as.integer(inv$Year), value = rowSums(inv[, thr, drop = FALSE], na.rm = TRUE)) |> filter(iso3 %in% valid_iso),
      "endemic_inv_thr", "owid", "IUCN Red List (2020) via Our World in Data", "Threatened endemic invertebrates", "github.com/owid/owid-datasets", "IUCN 2020-1", "IUCN terms")
}

# ---------------------------------------------------------------- TidyTuesday (OWID/FAO extracts) ---
message("TidyTuesday mirrors of OWID/FAO extracts")
TT <- file.path(GH, "rfordatascience/tidytuesday/master/data")
fs <- get_csv(file.path(TT, "2021/2021-10-12/fish-stocks-within-sustainable-levels.csv"))
if (!is.null(fs)) {
  w <- fs[fs$Entity == "World", ]
  add(tibble(iso3 = "WLD", year = as.integer(w$Year), value = as.numeric(w[[grep("sustainable", names(w), ignore.case = TRUE)[1]]])),
      "g_fish_stocks", "tidytuesday", "FAO State of World Fisheries and Aquaculture (SOFIA 2020) via OWID", "SDG 14.4.1 (world)",
      "github.com/rfordatascience/tidytuesday (2021-10-12)", "SOFIA 2020", "CC BY 4.0")
}
mp <- get_csv(file.path(TT, "2019/2019-05-21/per-capita-mismanaged-plastic-waste-vs-gdp-per-capita.csv"))
if (!is.null(mp)) {
  col <- grep("mismanaged", names(mp), ignore.case = TRUE, value = TRUE)[1]
  mp$iso3 <- toupper(mp$Code)
  add(tibble(iso3 = mp$iso3, year = as.integer(mp$Year), value = as.numeric(mp[[col]])) |> filter(iso3 %in% valid_iso),
      "plastic_mismanaged", "tidytuesday", "Jambeck et al. 2015, Science (via OWID)", "Per capita mismanaged plastic waste",
      "github.com/rfordatascience/tidytuesday (2019-05-21)", "Jambeck et al. 2015 (2010 estimate)", "CC BY 4.0",
      "Coastal-population estimate for 2010; kg per person per day.")
}

# ---------------------------------------------------------------- derived from rasters -------------
message("Human Footprint (Williams et al. 2020) — national zonal statistics computed from the published rasters")
hf <- file.path(OUT, "derived_hfp_williams2020.csv")
if (file.exists(hf)) {
  h <- readr::read_csv(hf, show_col_types = FALSE) |> filter(iso3 %in% valid_iso)
  NOTE <- paste("National mean of the 1-km Human Footprint rasters (Williams et al. 2020, One Earth; Venter et al. 2016 method) over",
                "Natural Earth 1:50m country polygons (Mollweide). Computed by data-raw/derive_human_footprint.R.")
  add(h |> transmute(iso3, year = as.integer(year), value = mean), "human_fp", "derived",
      "Williams et al. 2020, One Earth — Human Footprint 2000-2013", "hfp{2000,2005,2010,2013}_merisINT.tif",
      "github.com/scabecks/humanfootprint_2000-2013 (Git LFS)", "HFP 2000-2013", "CC BY 4.0", NOTE)
  add(h |> transmute(iso3, year = as.integer(year), value = 100 * intact), "intact_land", "derived",
      "Williams et al. 2020, One Earth — Human Footprint 2000-2013", "share of land with HFP < 4",
      "github.com/scabecks/humanfootprint_2000-2013 (Git LFS)", "HFP 2000-2013", "CC BY 4.0",
      "Share of each country's land with Human Footprint < 4 (the 'intact' threshold used by Williams et al. 2020).")
}

# ---------------------------------------------------------------- datahub ------
message("datahub core datasets")
gt <- get_csv(file.path(GH, "datasets/global-temp/main/data/annual.csv"))
if (!is.null(gt)) {
  gs <- gt |> filter(Source == "GISTEMP")
  off <- mean(gs$Mean[gs$Year >= 1880 & gs$Year <= 1900])   # GISTEMP baseline is 1951-1980
  add(gs |> transmute(iso3 = "WLD", year = as.integer(Year), value = Mean - off), "g_temp", "datahub",
      "NASA GISS Surface Temperature Analysis (GISTEMP v4)", "GISTEMP annual", "github.com/datasets/global-temp", "GISTEMP v4", "Public domain",
      sprintf("Re-baselined from 1951-1980 to an 1880-1900 proxy for pre-industrial by subtracting the GISTEMP 1880-1900 mean (%.3f degC).", off))
}
co2 <- get_csv(file.path(GH, "datasets/co2-ppm/main/data/co2-annmean-mlo.csv"))
if (!is.null(co2)) add(co2 |> transmute(iso3 = "WLD", year = as.integer(Year), value = Mean, lower = Mean - Uncertainty, upper = Mean + Uncertainty),
                       "g_co2", "datahub", "NOAA GML Mauna Loa CO2 record", "co2-annmean-mlo", "github.com/datasets/co2-ppm", "NOAA GML", "Public domain")

sl <- get_csv(file.path(GH, "datasets/sea-level-rise/main/data/epa-sea-level.csv"))
if (!is.null(sl)) add(sl |> filter(!is.na(`NOAA Adjusted Sea Level`)) |> transmute(iso3 = "WLD", year = as.integer(Year), value = `NOAA Adjusted Sea Level` * 25.4),
                      "g_sea_level", "datahub", "US EPA climate indicators: NOAA satellite altimetry (aligned to the CSIRO 1880 baseline)",
                      "epa-sea-level.csv", "github.com/datasets/sea-level-rise", "EPA 2024", "Public domain",
                      "Global mean sea level in mm relative to 1880 (EPA-adjusted NOAA altimetry series; converted from inches).")

# ---------------------------------------------------------------- mined --------
message("Values mined from published portals and report tables")
mined <- function(file, id, year, publisher, url, note) {
  x <- readr::read_delim(file.path(OUT, file), delim = "|", col_names = c("country", "value"), show_col_types = FALSE)
  x$iso3 <- match_country(x$country)
  add(tibble(iso3 = x$iso3, year = as.integer(year), value = as.numeric(x$value)) |> filter(iso3 %in% valid_iso),
      id, "mined", publisher, url, url, paste("mined", RETRIEVED), "see source", note)
}
mined("mined_ndgain_vulnerability_2023.txt", "nd_vuln", 2023, "Notre Dame Global Adaptation Initiative (ND-GAIN) Country Index",
      "https://gain-new.crc.nd.edu/ranking/vulnerability", "Vulnerability scores for 2023 transcribed from the ND-GAIN ranking page.")
mined("mined_epi_2024.txt", "epi", 2024, "Yale Environmental Performance Index 2024 (Block et al. 2024)",
      "https://epi.yale.edu (2024 EPI Report, Table ES-1)", "2024 EPI scores transcribed from Table ES-1 of the 2024 EPI report.")

mined("mined_cri_2025.txt", "cri", 2022, "Germanwatch Climate Risk Index 2025 (Adil et al. 2025)",
      "https://www.germanwatch.org/en/cri", "CRI score for 1993-2022 transcribed from the CRI 2025 report table; higher = more affected; dated 2022 (end of period).")
mined("mined_gfn_footprint_2025ed.txt", "eco_fp", 2022, "National Ecological Footprint and Biocapacity Accounts 2025 edition (York University / FoDaFo / GFN)",
      "https://en.wikipedia.org/wiki/List_of_countries_by_ecological_footprint", "Footprint of consumption per person (gha), 2025 edition results (data year 2022), as tabulated for 126 countries.")
mined("mined_gfn_biocap_2025ed.txt", "biocap", 2022, "National Ecological Footprint and Biocapacity Accounts 2025 edition (York University / FoDaFo / GFN)",
      "https://en.wikipedia.org/wiki/List_of_countries_by_ecological_footprint", "Biocapacity per person (gha), 2025 edition results (data year 2022), as tabulated for 126 countries.")

# ---------------------------------------------------------------- literature ---
lit <- readr::read_csv(file.path(OUT, "literature_values.csv"), show_col_types = FALSE, comment = "#")
message("Literature values: ", nrow(lit))
for (id in unique(lit$indicator_id)) {
  l <- lit[lit$indicator_id == id, ]
  add(l |> transmute(iso3, year = as.integer(year), value, lower, upper), id, "literature", paste(unique(l$citation), collapse = "; "),
      "literature", paste(unique(l$url), collapse = " "), "published values", "see citation", paste(unique(l$note), collapse = " "))
}

# ---------------------------------------------------------------- write --------
all <- bind_rows(obs) |> distinct(iso3, indicator_id, year, .keep_all = TRUE)
man <- bind_rows(manifest)
readr::write_csv(all, xzfile(file.path(OUT, "library_observations.csv.xz"), compression = 9), na = "")
readr::write_csv(man, file.path(OUT, "library_manifest.csv"), na = "")
writeLines(c(paste("built:", Sys.time()), paste("rows:", nrow(all)), paste("indicators:", n_distinct(all$indicator_id)),
             paste("countries:", n_distinct(all$iso3))), file.path(OUT, "BUILD_INFO.txt"))
message(sprintf("Library: %s rows, %d indicators, %d countries", format(nrow(all), big.mark = ","), n_distinct(all$indicator_id), n_distinct(all$iso3)))
