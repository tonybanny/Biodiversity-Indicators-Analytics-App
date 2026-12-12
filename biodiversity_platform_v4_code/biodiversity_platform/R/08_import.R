# =============================================================================
# 08_import.R — flexible multi-format import with column mapping
#
# Supported: CSV / TSV / TXT, Excel (xlsx/xls, any sheet), JSON (records or
# {data: [...]}), GeoJSON, GeoPackage, KML, zipped Shapefile (attributes +
# geometry), GeoTIFF and NetCDF rasters (zonal statistics per country).
# Long ("tidy"), wide-by-year and wide-by-indicator layouts are detected.
# Several files can be uploaded at once.
# =============================================================================

PATTERNS <- list(
  country   = "^(country|country_?name|nation|economy|area|geo|iso_?3|iso3c?|iso|country_?code|ref_area)$",
  subunit   = "^(region|province|state|subunit|sub_?national|admin_?1|admin1|district|county|department)$",
  indicator = "^(indicator|indicator_?name|variable|series|metric|measure|indicator_?id)$",
  year      = "^(year|yr|time|period|date|time_?period)$",
  value     = "^(value|obs_?value|amount|estimate|val|data)$",
  lower     = "^(lower|lower_?ci|lci|lo|lower_?bound|ci_?low)$",
  upper     = "^(upper|upper_?ci|uci|hi|upper_?bound|ci_?high)$",
  unit      = "^(unit|units|unit_?measure)$",
  source    = "^(source|data_?source|provider)$",
  theme     = "^(theme|category|group)$",
  dpsir     = "^(dpsir)$"
)

# Workbooks: use a sheet called "Data" (or "data", "Observations") when present,
# so documented templates with a README first sheet import without extra steps.
default_data_sheet <- function(path) {
  sh <- tryCatch(readxl::excel_sheets(path), error = function(e) character())
  hit <- match(c("data", "observations", "values", "long_format"), tolower(sh))
  hit <- hit[!is.na(hit)]
  if (length(hit)) sh[hit[1]] else 1
}

read_table_any <- function(path, name = basename(path), sheet = NULL) {
  ext <- tolower(tools::file_ext(name))
  switch(ext,
    csv = readr::read_csv(path, guess_max = 5000, show_col_types = FALSE),
    tsv = , tab = readr::read_tsv(path, guess_max = 5000, show_col_types = FALSE),
    txt = readr::read_delim(path, delim = NULL, guess_max = 5000, show_col_types = FALSE),
    xlsx = , xls = readxl::read_excel(path, sheet = sheet %||% default_data_sheet(path), guess_max = 5000),
    json = {
      js <- jsonlite::fromJSON(path, simplifyVector = TRUE, flatten = TRUE)
      if (is.data.frame(js)) js else if (is.list(js) && !is.null(js$data)) as.data.frame(js$data) else
        as.data.frame(js)
    },
    stop("Unsupported table format: .", ext)
  )
}

SPATIAL_EXT <- c("geojson", "gpkg", "kml", "shp", "zip", "gml")
RASTER_EXT  <- c("tif", "tiff", "nc", "nc4")

#' Read any supported upload.
#' @return list(kind, table, geometry, notes, name)
read_upload <- function(path, name, sheet = NULL, world = WORLD_SF) {
  ext <- tolower(tools::file_ext(name))
  notes <- character()
  if (ext %in% RASTER_EXT) {
    if (!has_pkg("terra")) stop("Package 'terra' is required for raster/NetCDF uploads")
    r <- terra::rast(path)
    lyr <- names(r)
    tm <- tryCatch(terra::time(r), error = function(e) NULL)
    yrs <- if (!is.null(tm) && !all(is.na(tm))) as.integer(format(as.Date(tm), "%Y")) else
      suppressWarnings(as.integer(stringr::str_extract(lyr, "(19|20)\\d{2}")))
    if (all(is.na(yrs))) yrs <- rep(as.integer(CONFIG$year_max), length(lyr))
    if (is.null(world)) stop("Country boundaries unavailable for zonal statistics")
    v <- terra::vect(sf::st_transform(world, terra::crs(r)))
    ex <- terra::extract(r, v, fun = mean, na.rm = TRUE)
    long <- tidyr::pivot_longer(as.data.frame(ex), -ID, names_to = "layer", values_to = "value")
    long$year <- yrs[match(long$layer, lyr)]
    var <- tools::file_path_sans_ext(name)
    tab <- tibble::tibble(country = world$iso3[long$ID], indicator = var, year = long$year, value = long$value) |>
      dplyr::group_by(country, indicator, year) |> dplyr::summarise(value = mean(value, na.rm = TRUE), .groups = "drop") |>
      dplyr::filter(is.finite(value))
    notes <- c(notes, sprintf("Raster with %d layer(s) summarised as the country mean (zonal statistics).", length(lyr)))
    return(list(kind = "raster", table = tab, geometry = NULL, notes = notes, name = name))
  }
  if (ext %in% SPATIAL_EXT) {
    if (ext == "zip") {
      dir <- file.path(tempdir(), paste0("shp_", as.integer(stats::runif(1) * 1e8)))
      utils::unzip(path, exdir = dir)
      shp <- list.files(dir, pattern = "\\.(shp|gpkg|geojson)$", recursive = TRUE, full.names = TRUE)
      if (!length(shp)) stop("No .shp/.gpkg/.geojson found inside the zip")
      path <- shp[1]
    }
    g <- sf::st_read(path, quiet = TRUE)
    g <- sf::st_transform(sf::st_make_valid(g), 4326)
    tab <- sf::st_drop_geometry(g)
    notes <- c(notes, sprintf("Vector layer: %d features, geometry type %s. Geometry kept as a map overlay.",
                              nrow(g), paste(unique(as.character(sf::st_geometry_type(g))), collapse = "/")))
    return(list(kind = "vector", table = tibble::as_tibble(tab), geometry = g, notes = notes, name = name))
  }
  list(kind = "table", table = tibble::as_tibble(read_table_any(path, name, sheet)), geometry = NULL,
       notes = notes, name = name)
}

is_year_name <- function(x) grepl("^[Xx]?(yr)?_?(19|20)\\d{2}$", x)

detect_layout <- function(df) {
  nm <- names(df)
  if (sum(is_year_name(nm)) >= 2) return("wide_years")
  g <- guess_mapping(df)
  if (!is.null(g$indicator) && !is.null(g$value)) return("long")
  num <- vapply(df, is.numeric, logical(1))
  if (!is.null(g$year) && sum(num) >= 2) return("wide_indicators")
  "long"
}

guess_mapping <- function(df) {
  nm <- names(df); low <- tolower(gsub("[ .-]", "_", nm))
  out <- lapply(PATTERNS, function(p) { i <- which(grepl(p, low)); if (length(i)) nm[i[1]] else NULL })
  if (is.null(out$country)) {   # fall back: first character column whose values look like countries
    for (c in nm[vapply(df, is.character, logical(1))]) {
      v <- utils::head(unique(stats::na.omit(df[[c]])), 25)
      if (length(v) && mean(!is.na(suppressWarnings(match_country(v)))) > 0.6) { out$country <- c; break }
    }
  }
  out
}

#' Convert any layout to the standard observation schema
#' @param mapping named list: country, indicator, year, value, (lower, upper, unit, subunit, source)
#' @param fixed list of fixed values when a column is absent (indicator name, year, unit, source)
standardise_upload <- function(df, mapping, layout = detect_layout(df), fixed = list(), catalogue = CATALOGUE_CORE) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  col <- function(k) { v <- mapping[[k]]; if (is.null(v) || identical(v, "") || !v %in% names(df)) NULL else v }
  if (is.null(col("country"))) stop("Please map the column containing country names or ISO codes")

  if (layout == "wide_years") {
    ycols <- names(df)[is_year_name(names(df))]
    idc <- setdiff(names(df), ycols)
    df <- tidyr::pivot_longer(df, dplyr::all_of(ycols), names_to = ".year", values_to = ".value")
    df$.year <- as.integer(stringr::str_extract(df$.year, "(19|20)\\d{2}"))
    mapping$year <- ".year"; mapping$value <- ".value"
  } else if (layout == "wide_indicators") {
    keep <- unlist(mapping[c("country", "year", "subunit", "source")])
    num <- setdiff(names(df)[vapply(df, is.numeric, logical(1))], keep)
    df <- tidyr::pivot_longer(df, dplyr::all_of(num), names_to = ".indicator", values_to = ".value")
    mapping$indicator <- ".indicator"; mapping$value <- ".value"
  }
  get <- function(k, default = NA) { c <- col(k); if (is.null(c)) rep(fixed[[k]] %||% default, nrow(df)) else df[[c]] }

  year_raw <- get("year")
  year <- suppressWarnings(as.integer(ifelse(grepl("^\\d{4}", as.character(year_raw)),
                                             substr(as.character(year_raw), 1, 4), year_raw)))
  value <- suppressWarnings(as.numeric(gsub(",", "", as.character(get("value")))))
  raw_country <- as.character(get("country"))
  ind_raw <- as.character(get("indicator", "Custom indicator"))

  out <- tibble::tibble(
    raw_country = raw_country,
    iso3 = match_country(raw_country),
    subunit = { s <- get("subunit"); s <- as.character(s); ifelse(is.na(s) | s == "", NA_character_, s) },
    indicator_raw = ind_raw,
    indicator_id = resolve_indicator_ids(ind_raw, catalogue),
    year = year, value = value,
    lower = suppressWarnings(as.numeric(get("lower"))),
    upper = suppressWarnings(as.numeric(get("upper"))),
    unit_in = as.character(get("unit")),
    source = as.character(get("source", "User-supplied")),
    theme_in = as.character(get("theme")),
    dpsir_in = as.character(get("dpsir"))
  )
  out
}

resolve_indicator_ids <- function(x, catalogue) {
  x <- as.character(x)
  id <- ifelse(x %in% catalogue$id, x, NA)
  nm <- match(tolower(trimws(x)), tolower(catalogue$name))
  id <- ifelse(is.na(id) & !is.na(nm), catalogue$id[nm], id)
  leg <- LEGACY_NAME_MAP[x]
  id <- ifelse(is.na(id) & !is.na(leg), unname(leg), id)
  ifelse(is.na(id), paste0("u_", slugify(x)), id)
}

# Build catalogue rows for new (custom) indicators found in an upload
new_indicator_rows <- function(std, defaults = list()) {
  new <- std[startsWith(std$indicator_id, "u_"), ]
  if (!nrow(new)) return(CATALOGUE_CORE[0, ])
  new |> dplyr::group_by(indicator_id) |>
    dplyr::summarise(name = dplyr::first(indicator_raw),
                     unit = dplyr::first(stats::na.omit(c(unit_in, defaults$unit %||% "Value"))),
                     theme = dplyr::first(stats::na.omit(c(intersect(theme_in, THEMES), defaults$theme %||% "Knowledge & Monitoring"))),
                     dpsir = dplyr::first(stats::na.omit(c(intersect(dpsir_in, DPSIR_LEVELS), defaults$dpsir %||% "State"))),
                     source = dplyr::first(stats::na.omit(c(source, "User-supplied"))),
                     lo = min(value, na.rm = TRUE), hi = max(value, na.rm = TRUE), .groups = "drop") |>
    dplyr::transmute(id = indicator_id, name, theme, dpsir, unit, dir = as.numeric(defaults$dir %||% 0),
                     lo, hi, trend = 0, min_b = -Inf, max_b = Inf, source, url = defaults$url %||% "",
                     wdi = NA_character_, wdi_alt = NA_character_, sdg_series = NA_character_,
                     gbf = defaults$gbf %||% NA_character_, sdg = NA_character_, scale = "national",
                     growth = "mult", restrict = NA_character_, year_from = CONFIG$year_min, step = 1L,
                     desc = defaults$desc %||% "User-defined indicator", macro = unname(THEME_TO_MACRO[theme]),
                     has_api = FALSE, custom = TRUE)
}

finalise_upload <- function(std, dataset_id, agg_duplicates = TRUE) {
  d <- std[!is.na(std$iso3) & is.finite(std$value) & !is.na(std$year), ]
  if (agg_duplicates) {
    d <- d |> dplyr::group_by(iso3, subunit, indicator_id, year) |>
      dplyr::summarise(value = mean(value), lower = suppressWarnings(min(lower, na.rm = TRUE)),
                       upper = suppressWarnings(max(upper, na.rm = TRUE)),
                       source = dplyr::first(source), .groups = "drop") |>
      dplyr::mutate(lower = ifelse(is.finite(lower), lower, NA), upper = ifelse(is.finite(upper), upper, NA))
  }
  d$data_type <- "user"; d$dataset <- dataset_id; d$retrieved <- format(Sys.time(), "%Y-%m-%d %H:%M")
  conform_obs(d)
}

# Template workbook with documentation (v18 template had 3 rows, no docs)
write_upload_template <- function(file, catalogue) {
  long <- tibble::tibble(
    country = c("Brazil", "Brazil", "Kenya", "Kenya", "Kenya"),
    region = c(NA, NA, NA, "Rift Valley", "Rift Valley"),
    indicator = c("Forest area (% of land)", "Forest area (% of land)", "Mangrove forest area",
                  "My new indicator", "My new indicator"),
    year = c(2020, 2021, 2021, 2020, 2021), value = c(59.4, 59.1, 540, 12.3, 12.9),
    lower = c(NA, NA, 510, 11.8, 12.2), upper = c(NA, NA, 570, 12.8, 13.6),
    unit = c("% of land area", "% of land area", "km²", "Score (0-100)", "Score (0-100)"),
    source = "Your organisation (year)")
  wide <- tibble::tibble(country = c("Colombia", "Peru"), indicator = "Wetland Extent Index",
                         `2018` = c(0.71, 0.66), `2019` = c(0.70, 0.66), `2020` = c(0.69, 0.65))
  docs <- tibble::tibble(
    column = c("country", "region (optional)", "indicator", "year", "value", "lower / upper (optional)",
               "unit (optional)", "source (optional)", "theme / dpsir (optional)"),
    description = c("Country name in any common spelling, or ISO2/ISO3 code. 'World' is accepted.",
                    "Sub-national unit (state, province, district). Leave empty for national values.",
                    "Catalogue name or id (see 'catalogue' sheet), or a NEW name to create a custom indicator.",
                    "Four-digit year (dates such as 2021-06-30 are truncated to the year).",
                    "Numeric value. Thousand separators are removed.",
                    "Reported uncertainty bounds. Leave blank if unknown — the platform will NOT invent them.",
                    "Checked against the catalogue unit; mismatches are reported.",
                    "Citation for your data; carried into reports and exports.",
                    paste("For new indicators. Themes:", paste(THEMES, collapse = " | "), "; DPSIR:", paste(DPSIR_LEVELS, collapse = " | "))))
  cat_sheet <- catalogue[, c("id", "name", "theme", "dpsir", "unit", "min_b", "max_b", "source")]
  sheets <- list(README = docs, long_format = long, wide_format = wide, catalogue = cat_sheet)
  if (has_pkg("writexl")) writexl::write_xlsx(sheets, file) else readr::write_csv(long, file)
}
