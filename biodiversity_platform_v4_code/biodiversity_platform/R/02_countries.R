# =============================================================================
# 02_countries.R — country registry
# v18 matched countries by English *name*, so World Bank names such as
# "Russian Federation" or "Egypt, Arab Rep." silently failed to join and the
# map dropped "United States" (Natural Earth calls it "United States of
# America") and France (iso_a3 = -99). Everything is now keyed on ISO3.
# =============================================================================

# The 20 countries of v18 plus the remaining Mittermeier megadiverse countries
# and a few regional anchors (40 in total). Any other country can be added at
# run time from the Data Hub.
DEFAULT_ISO3 <- c(
  # v18 set
  "USA", "CAN", "MEX", "BRA", "ARG", "GBR", "FRA", "DEU", "ITA", "ESP",
  "RUS", "CHN", "IND", "JPN", "AUS", "ZAF", "EGY", "NGA", "KEN", "MAR",
  # megadiverse + regional anchors
  "COL", "PER", "ECU", "VEN", "BOL", "CRI", "CHL", "IDN", "MYS", "PHL",
  "PNG", "VNM", "THA", "COD", "MDG", "TZA", "ETH", "NOR", "SWE", "NZL"
)

MEGADIVERSE <- c("AUS", "BRA", "CHN", "COL", "COD", "ECU", "IND", "IDN", "MDG", "MYS",
                 "MEX", "PNG", "PER", "PHL", "ZAF", "USA", "VEN")

NAME_OVERRIDES <- c(COD = "DR Congo", COG = "Republic of the Congo", CIV = "Côte d'Ivoire",
                    TUR = "Türkiye", PSE = "Palestine", MMR = "Myanmar", CZE = "Czechia")

build_country_registry <- function() {
  cl <- as.data.frame(countrycode::codelist, stringsAsFactors = FALSE)
  cl <- cl[!is.na(cl$iso3c), c("iso3c", "iso2c", "country.name.en", "un", "region", "continent")]
  names(cl) <- c("iso3", "iso2", "name", "m49", "wb_region", "continent")
  cl$name <- ifelse(cl$iso3 %in% names(NAME_OVERRIDES), NAME_OVERRIDES[cl$iso3], cl$name)
  cl$name <- gsub("\u2019", "'", enc2utf8(cl$name), fixed = TRUE)
  # Analysis regions (8) — more balanced than World Bank regions for comparison
  cl$region <- dplyr::case_when(
    cl$wb_region == "North America" ~ "North America",
    cl$wb_region == "Latin America & Caribbean" ~ "Latin America & Caribbean",
    cl$wb_region == "Europe & Central Asia" & cl$continent == "Europe" ~ "Europe",
    cl$wb_region == "Europe & Central Asia" ~ "Central & West Asia",
    cl$wb_region == "Sub-Saharan Africa" ~ "Sub-Saharan Africa",
    grepl("Middle East", cl$wb_region) & cl$continent == "Africa" ~ "North Africa & Middle East",
    grepl("Middle East", cl$wb_region) & cl$iso3 %in% c("AFG", "PAK") ~ "South Asia",
    grepl("Middle East", cl$wb_region) ~ "North Africa & Middle East",
    cl$wb_region == "South Asia" ~ "South Asia",
    cl$wb_region == "East Asia & Pacific" & cl$continent == "Oceania" ~ "Oceania",
    cl$wb_region == "East Asia & Pacific" ~ "East & South-East Asia",
    TRUE ~ "Other"
  )
  cl$megadiverse <- cl$iso3 %in% MEGADIVERSE
  cl$default     <- cl$iso3 %in% DEFAULT_ISO3
  world <- data.frame(iso3 = "WLD", iso2 = NA, name = "World", m49 = 1, wb_region = "World",
                      continent = "World", region = "World", megadiverse = FALSE, default = TRUE)
  out <- dplyr::bind_rows(cl, world)
  out <- out[!duplicated(out$iso3), ]
  tibble::as_tibble(out)
}

COUNTRY_REGISTRY <- build_country_registry()

iso3_to_name <- function(iso3) {
  out <- COUNTRY_REGISTRY$name[match(iso3, COUNTRY_REGISTRY$iso3)]
  ifelse(is.na(out), iso3, out)
}

iso3_to_region <- function(iso3) {
  out <- COUNTRY_REGISTRY$region[match(iso3, COUNTRY_REGISTRY$iso3)]
  ifelse(is.na(out), "Other", out)
}

# Robust name -> ISO3 matching for user uploads. Accepts ISO2/ISO3 codes,
# English names and most local / alternative spellings (countrycode regex).
match_country <- function(x) {
  x <- trimws(as.character(x))
  out <- rep(NA_character_, length(x))
  up <- toupper(x)
  is3 <- nchar(up) == 3 & up %in% COUNTRY_REGISTRY$iso3
  out[is3] <- up[is3]
  is2 <- is.na(out) & nchar(up) == 2 & up %in% COUNTRY_REGISTRY$iso2
  out[is2] <- COUNTRY_REGISTRY$iso3[match(up[is2], COUNTRY_REGISTRY$iso2)]
  rest <- is.na(out) & nzchar(x)
  if (any(rest)) {
    out[rest] <- suppressWarnings(countrycode::countrycode(x[rest], "country.name", "iso3c",
                                                           custom_match = c(World = "WLD", Global = "WLD")))
  }
  out
}

# Natural Earth geometries keyed on ISO3 (loaded once, simplified for speed)
load_world_sf <- function() {
  cache <- file.path(CONFIG$cache_dir, "world_sf.rds")
  if (file.exists(cache)) return(readRDS(cache))
  if (!has_pkg("rnaturalearthdata")) {
    msg("rnaturalearthdata not installed — maps disabled")
    return(NULL)
  }
  w <- rnaturalearthdata::countries50
  w <- sf::st_as_sf(w)
  iso <- ifelse(w$iso_a3_eh %in% c("-99", NA), w$adm0_a3, w$iso_a3_eh)
  w <- sf::st_sf(iso3 = iso, ne_name = w$name, geometry = sf::st_geometry(w))
  w <- w[!duplicated(w$iso3) & w$iso3 != "ATA", ]
  sf::sf_use_s2(FALSE)
  w <- suppressWarnings(suppressMessages(sf::st_make_valid(w)))
  cent <- suppressWarnings(suppressMessages(sf::st_coordinates(sf::st_point_on_surface(w))))
  w$lon <- cent[, 1]; w$lat <- cent[, 2]
  w$name <- iso3_to_name(w$iso3)
  w$region <- iso3_to_region(w$iso3)
  saveRDS(w, cache)
  w
}

REGION_VIEWS <- list(
  "World"                       = c(lng = 10,   lat = 20,  zoom = 2),
  "Africa"                      = c(lng = 20,   lat = 2,   zoom = 3),
  "Europe"                      = c(lng = 15,   lat = 52,  zoom = 4),
  "North America"               = c(lng = -100, lat = 45,  zoom = 3),
  "Latin America & Caribbean"   = c(lng = -65,  lat = -12, zoom = 3),
  "East & South-East Asia"      = c(lng = 115,  lat = 15,  zoom = 3),
  "South Asia"                  = c(lng = 78,   lat = 22,  zoom = 4),
  "Oceania"                     = c(lng = 145,  lat = -25, zoom = 3),
  "North Africa & Middle East"  = c(lng = 30,   lat = 28,  zoom = 4)
)

# Loaded once per process (cached as RDS after the first run)
WORLD_SF <- load_world_sf()
