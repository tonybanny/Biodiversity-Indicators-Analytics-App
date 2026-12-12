# =============================================================================
# 09_library.R — internal data library (real data shipped with the platform)
#
# The library (inst/extdata/library/) holds real observations for ~250
# countries and 100+ indicators, harvested from openly licensed databases and
# from values transcribed from published portals and reports (see
# data-raw/build_data_library.R and library_manifest.csv). It is loaded at
# start-up as data_type = "observed" with dataset = "library:<provider>", so
# every chart, statistic and report treats it as real data.
#
# Precedence per (indicator, country): user upload > live API refresh >
# data library > modelled. Series are never spliced across these sources.
# =============================================================================

LIBRARY_DIR <- file.path(APP_ROOT, "inst", "extdata", "library")

PROVIDER_LABELS <- c(
  wdi = "World Bank WDI", sdg = "UN SDG Global Database", ohi = "Ocean Health Index",
  owid = "FAO / IUCN / Meijer et al. (via Our World in Data archive)", datahub = "NASA GISS / NOAA GML",
  mined = "Mined from published portals and report tables", literature = "Peer-reviewed and grey literature",
  tidytuesday = "FAO / Jambeck et al. (via TidyTuesday mirrors of OWID)", derived = "Derived by the platform from published rasters"
)

load_library_manifest <- function() {
  f <- file.path(LIBRARY_DIR, "library_manifest.csv")
  if (!file.exists(f)) return(tibble::tibble(indicator_id = character(), provider = character()))
  readr::read_csv(f, show_col_types = FALSE, progress = FALSE)
}
LIBRARY_MANIFEST <- load_library_manifest()

library_build_info <- function() {
  f <- file.path(LIBRARY_DIR, "BUILD_INFO.txt")
  if (file.exists(f)) readLines(f, warn = FALSE) else character()
}

# Full library as an observations table (cached as RDS keyed on file mtime)
load_library_all <- function() {
  f <- file.path(LIBRARY_DIR, "library_observations.csv.xz")
  if (!file.exists(f) || !isTRUE(CONFIG$use_library)) return(empty_obs())
  key <- hash_seed(as.character(file.mtime(f)), file.size(f), CONFIG$year_min)
  cache <- file.path(CONFIG$cache_dir, sprintf("library_%s.rds", key))
  if (file.exists(cache)) return(readRDS(cache))
  d <- readr::read_csv(f, show_col_types = FALSE, progress = FALSE,
                       col_types = readr::cols(iso3 = "c", indicator_id = "c", year = "i", value = "d",
                                               lower = "d", upper = "d", source = "c", dataset = "c", retrieved = "c"))
  d <- d[d$year >= CONFIG$year_min, ]
  d$data_type <- "observed"
  d$subunit <- NA_character_
  d <- conform_obs(d)
  dir.create(CONFIG$cache_dir, showWarnings = FALSE, recursive = TRUE)
  saveRDS(d, cache)
  d
}

load_library <- function(iso3s = NULL, ids = NULL) {
  d <- load_library_all()
  if (!is.null(iso3s)) d <- d[d$iso3 %in% iso3s, ]
  if (!is.null(ids)) d <- d[d$indicator_id %in% ids, ]
  d
}

# Countries the library covers (used by the "Add country" picker)
library_countries <- function() sort(unique(load_library_all()$iso3))

# Coverage of one country in the library
library_coverage <- function(iso3) {
  d <- load_library(iso3)
  if (!nrow(d)) return(tibble::tibble())
  d |> dplyr::group_by(indicator_id, dataset) |>
    dplyr::summarise(n = dplyr::n(), first = min(year), last = max(year), .groups = "drop")
}

# ---------------------------------------------------------------------------
# How each remaining modelled series is derived (shown in Explorer > About,
# the provenance box and the report methods appendix).
# ---------------------------------------------------------------------------
MODEL_WHERE <- c(  # where real data could be obtained (from the portal registry)
  lpi = "National LPIs are not published; the global LPI (WWF/ZSL) is in the library. Request national population data from livingplanetindex.org.",
  shi = "Map of Life Species Habitat Index — mol.org/indicators (interactive portal, no open bulk download).",
  spi = "Map of Life Species Protection Index — mol.org/indicators.",
  bii = "Natural History Museum Biodiversity Intactness Index — data.nhm.ac.uk (gridded; aggregate with the Spatial module).",
  eii = "Ecosystem Integrity Index (Hill et al. 2022) — gridded layers; aggregate with the Spatial module.",
  flii = "Forest Landscape Integrity Index (Grantham et al. 2020) — forestintegrity.com.",
  nd_ready = "ND-GAIN readiness — gain.nd.edu (CSV download after registration).",
  eco_fp = "Global Footprint Network — data.footprintnetwork.org (free account).",
  biocap = "Global Footprint Network — data.footprintnetwork.org (free account).",
  material_fp = "UN SDG 8.4.1/12.2.1 — national series in the UNEP IRP Global Material Flows Database.",
  ias = "GRIIS country checklists — griis.org; GBIF checklists.",
  pame = "Protected Planet PAME module — protectedplanet.net.",
  protconn = "JRC DOPA ProtConn — dopa-explorer.jrc.ec.europa.eu.",
  oecm = "Protected Planet WD-OECM — protectedplanet.net.",
  fish_stocks = "FAO SOFIA / SDG 14.4.1 (regional only for most countries).",
  mangrove = "Global Mangrove Watch — globalmangrovewatch.org.",
  coral = "GCRMN Status of Coral Reefs — gcrmn.net.",
  wetland = "Ramsar Wetland Extent Trends index — ramsar.org.",
  cons_spend = "OECD Environmental Protection Expenditure / national budgets; BIOFIN national finance plans.",
  restoration = "Restor.eco, FERI / Bonn Challenge pledges — national reporting.",
  pesticide = "FAOSTAT Pesticides Use (RP domain) — fao.org/faostat.",
  n_surplus = "OECD nutrient balances; FAOSTAT soil nutrient budget.",
  temp_anom = "Copernicus C3S / Berkeley Earth national series — see the portal registry (Copernicus ERA5).",
  harmful_sub = "OECD Inventory of Support Measures; IISD fossil-fuel subsidies tracker.",
  gbif_records = "GBIF occurrence API — retrieved live when the network allows (Data Hub > Live data)."
)

fnum <- function(x) {
  if (is.na(x)) return("NA")
  if (!is.finite(x)) return(if (x > 0) "Inf" else "-Inf")
  trimws(formatC(x, digits = 4, format = "fg", big.mark = ","))
}

awaiting_text <- function(meta) {
  meta <- as.list(meta)
  where <- MODEL_WHERE[meta$id]
  src <- if (!is.na(where)) where else if (!is.null(meta$ref_url) && !is.na(meta$ref_url)) paste0("see the custodian's methodology page (", meta$ref_url, ")")
         else sprintf("%s (%s)", meta$source, meta$url)
  paste0("Awaiting data: no openly licensed, machine-readable national series could be harvested for this indicator, ",
         "so the platform shows no values rather than synthetic ones. Where to obtain real data: ", sub("\\.+$", "", src),
         ". Upload national values via Data Hub > Import (the Liberia case-study workbook is a template).")
}

model_method_text <- function(meta) {
  meta <- as.list(meta)
  if (isTRUE(meta$custom)) return("User-defined indicator: values come only from your uploads.")
  if (!isTRUE(CONFIG$generate_modelled)) {
    if (isTRUE(meta$in_library) || isTRUE(meta$has_api))
      return("Real data only: countries without an observation are shown as missing (no synthetic fallback).")
    return(awaiting_text(meta))
  }
  if (identical(meta$model, FALSE)) return(if (isTRUE(meta$in_library) || isTRUE(meta$has_api))
    "Real data only: countries without an observation are shown as missing (no modelled fallback)." else awaiting_text(meta))
  unit <- meta$unit
  rng <- if (identical(meta$scale, "global")) sprintf("anchored on %s %s", fnum(meta$lo), unit)
         else sprintf("a stable, country-specific position within a plausible national range of %s–%s %s%s",
                      fnum(meta$lo), fnum(meta$hi), unit,
                      if (meta$lo > 0 && meta$hi / meta$lo > 20) " (drawn on a log scale)" else "")
  tr <- if (identical(meta$growth, "add")) sprintf("%s %s per year", fnum(meta$trend), unit)
        else sprintf("%s%% per year", fnum(100 * meta$trend))
  v18 <- if (meta$id %in% names(V18_PARAMS)) " For the 20 original v18 countries the baseline and trend are the values authored in v18 (source undocumented), kept so earlier analyses remain reproducible." else ""
  restr <- if (!is.na(meta$restrict)) sprintf(" Generated only for %s countries.", gsub("_", " & ", meta$restrict)) else ""
  where <- MODEL_WHERE[meta$id]
  where <- if (isTRUE(meta$in_library)) sprintf(" Real data: the data library holds %s (%s); only countries outside that coverage fall back to this model.",
                                                meta$lib_publisher, meta$lib_coverage) else if (!is.na(where)) paste0(" Real data: ", where) else
    " Real data: no openly licensed, machine-readable national series was found in the portal registry; upload one via Data Hub > Import."
  sprintf(paste0("Modelled (illustrative, not for citation). No real observation was available, so the series is generated deterministically from ",
                 "%s, a typical trend of %s scaled by a country factor between 0.4 and 1.6, and autocorrelated AR(1) noise ",
                 "(~1.2%% of the range). The band is ±1.96 × 3%% in logit/log space, clipped to physical bounds [%s, %s].%s%s%s"),
          rng, tr, fnum(meta$min_b), fnum(meta$max_b), restr, v18, where)
}

# Attach library metadata to the catalogue ----------------------------------
apply_library_metadata <- function(cat, manifest = LIBRARY_MANIFEST) {
  cat$in_library <- cat$id %in% manifest$indicator_id
  m <- manifest[match(cat$id, manifest$indicator_id), ]
  cat$lib_provider <- unname(PROVIDER_LABELS[m$provider])
  cat$lib_publisher <- m$publisher
  cat$lib_vintage <- m$vintage
  cat$lib_licence <- m$licence
  cat$lib_coverage <- ifelse(is.na(m$n_countries), NA_character_,
                             sprintf("%s, %s–%s", ifelse(cat$scale == "global", "World", paste(m$n_countries, "countries")), m$first_year, m$last_year))
  cat$lib_note <- m$method
  # Source text: real publisher replaces the old "(modelled)" label
  lib <- cat$in_library
  cat$source[lib] <- paste0(m$publisher[lib], " — internal data library")
  # Unit fixes where the real source defines the indicator differently
  fix <- c(organic = "% of arable land", eutroph = "% chlorophyll-a deviation (remote sensing)")
  for (k in names(fix)) cat$unit[cat$id == k] <- fix[[k]]
  cat$name[cat$id == "eutroph"] <- "Coastal eutrophication (chlorophyll-a deviation)"
  none <- if (isTRUE(CONFIG$generate_modelled)) "Modelled" else "Awaiting data"
  cat$feed <- ifelse(cat$custom, "Custom",
              ifelse(cat$in_library & cat$has_api, "Library + live API",
              ifelse(cat$in_library, "Library", ifelse(cat$has_api, "Live API", none))))
  cat$model_method <- vapply(seq_len(nrow(cat)), function(i) model_method_text(cat[i, ]), character(1))
  cat
}

CATALOGUE_CORE <- apply_library_metadata(CATALOGUE_CORE)

# Feed label usable on catalogues that include custom rows (columns may be NA)
feed_label <- function(cat) {
  out <- cat$feed
  if (is.null(out)) out <- rep(NA_character_, nrow(cat))
  out[is.na(out)] <- ifelse(cat$custom[is.na(out)] %in% TRUE, "Custom", if (isTRUE(CONFIG$generate_modelled)) "Modelled" else "Awaiting data")
  out
}

# Fill library/provenance columns for custom indicators after binding
finalize_catalogue <- function(cat) {
  cus <- cat$custom %in% TRUE
  cat$in_library[is.na(cat$in_library)] <- FALSE
  cat$model[is.na(cat$model)] <- !cus[is.na(cat$model)]
  cat$feed <- feed_label(cat)
  mm <- is.na(cat$model_method)
  cat$model_method[mm] <- ifelse(cus[mm], "User-defined indicator: values come only from your uploads.", "")
  cat
}

# Human-readable label for a dataset code
dataset_label <- function(ds) {
  ds <- as.character(ds)
  out <- ds
  lib <- !is.na(ds) & startsWith(ds, "library:")
  out[lib] <- paste0("Data library — ", PROVIDER_LABELS[sub("^library:", "", ds[lib])])
  out[!is.na(ds) & ds == "platform-modelled"] <- "Platform model (illustrative)"
  out[!is.na(ds) & startsWith(ds, "api:")] <- paste0("Live API — ", sub("^api:", "", ds[!is.na(ds) & startsWith(ds, "api:")]))
  out
}

# Provenance block used by the Explorer and the Country profile
provenance_ui <- function(d, meta) {
  meta <- as.list(meta)
  types <- unique(d$data_type)
  srcs <- unique(stats::na.omit(d$source[d$data_type != "modelled"]))
  dsl <- unique(stats::na.omit(dataset_label(d$dataset[d$data_type != "modelled"])))
  htmltools::div(class = "provenance-box",
    htmltools::strong("Provenance: "), data_type_badge(d$data_type),
    if (length(dsl)) htmltools::div(class = "small mt-1", shiny::icon("database"), " ", paste(dsl, collapse = "; ")),
    if (length(srcs)) htmltools::div(class = "small text-muted", paste(utils::head(srcs, 3), collapse = "; ")),
    if (isTRUE(meta$in_library) && !is.na(meta$lib_vintage %||% NA) && any(startsWith(dplyr::coalesce(d$dataset, ""), "library:")))
      htmltools::div(class = "small text-muted", sprintf("Vintage: %s · Licence: %s · Coverage: %s", meta$lib_vintage, meta$lib_licence %||% "see source", meta$lib_coverage %||% "")),
    if (!is.na(meta$lib_note %||% NA) && nzchar(meta$lib_note %||% "") && any(startsWith(dplyr::coalesce(d$dataset, ""), "library:")))
      htmltools::div(class = "small text-muted", shiny::icon("circle-info"), " ", meta$lib_note),
    if ("modelled" %in% types)
      htmltools::tags$details(class = "small mt-1",
        htmltools::tags$summary(shiny::icon("flask"), " How this modelled series was derived"),
        htmltools::p(class = "mb-0 mt-1", meta$model_method)),
    if (isTRUE(meta$scale == "global")) htmltools::div(class = "small mt-1", shiny::icon("globe"), " Global aggregate — shown for World."))
}
