# =============================================================================
# 09b_reference.R — Biodiversity Indicators Global Reference Database
#
# Loads the six sheets of the reference workbook (converted by
# data-raw/build_reference_db.py into inst/extdata/reference/*.csv) and
# enriches the catalogue with each indicator's register metadata: framework,
# custodian, method, scale, SDG/GBF linkage, IPBES / NCP / CICES relationship,
# maturity, data inputs, transferability and interpretation limits.
# =============================================================================

REFERENCE_DIR <- file.path(APP_ROOT, "inst", "extdata", "reference")

read_ref <- function(name) {
  f <- file.path(REFERENCE_DIR, name)
  if (!file.exists(f)) return(tibble::tibble())
  readr::read_csv(f, show_col_types = FALSE, progress = FALSE, col_types = readr::cols(.default = "c"))
}

REFERENCE <- list(
  readme        = read_ref("readme.csv"),
  register      = read_ref("master_register.csv"),
  data_sources  = read_ref("data_sources.csv"),
  organisations = read_ref("organisations.csv"),
  crosswalk     = read_ref("framework_crosswalk.csv"),
  definitions   = read_ref("definitions.csv")
)

# Short column names for the register
REG_COLS <- c(
  ID = "ref_id", `Indicator / metric` = "ref_name", `Framework / family` = "ref_family",
  `Lead organisation / custodian` = "ref_custodian", `Primary domain` = "ref_domain",
  `What it measures (annotated description)` = "ref_measures", `Development / calculation approach` = "ref_method",
  `Typical spatial scale` = "ref_scale", `Typical temporal resolution` = "ref_temporal",
  `SDG linkage (direct / supporting)` = "ref_sdg", `GBF linkage (goal / target / indicator)` = "ref_gbf",
  `IPBES conceptual-framework relationship` = "ref_ipbes", `Relevant NCP(s) (indicative)` = "ref_ncp",
  `CICES relationship (indicative)` = "ref_cices", `Typical data inputs` = "ref_inputs",
  `Transferability / adoption notes` = "ref_transfer", `Maturity / status` = "ref_maturity",
  `Primary source / methodology URL` = "ref_url", `Interpretation / limitations` = "ref_limits",
  `Platform indicator ids` = "platform_ids"
)

register_tidy <- function(reg = REFERENCE$register) {
  if (!nrow(reg)) return(tibble::tibble())
  keep <- intersect(names(REG_COLS), names(reg))
  out <- reg[, keep]; names(out) <- unname(REG_COLS[keep])
  out
}
REGISTER <- register_tidy()

# Long table: register entry x platform indicator
register_links <- function(reg = REGISTER) {
  if (!nrow(reg)) return(tibble::tibble(ref_id = character(), indicator_id = character(), rank = integer()))
  l <- lapply(seq_len(nrow(reg)), function(i) {
    ids <- strsplit(dplyr::coalesce(reg$platform_ids[i], ""), ";")[[1]]
    ids <- trimws(ids[nzchar(ids)])
    if (!length(ids)) return(NULL)
    tibble::tibble(ref_id = reg$ref_id[i], indicator_id = ids, rank = seq_along(ids))
  })
  dplyr::bind_rows(l)
}
REGISTER_LINKS <- register_links()

# Attach the best-matching register entry to each catalogue row --------------
apply_reference_metadata <- function(cat, reg = REGISTER, links = REGISTER_LINKS) {
  meta_cols <- setdiff(unname(REG_COLS), "platform_ids")
  for (cc in meta_cols) cat[[cc]] <- NA_character_
  cat$ref_ids <- NA_character_
  if (!nrow(links)) return(cat)
  # primary entry = the one where the indicator is listed first (most specific)
  best <- links |> dplyr::arrange(indicator_id, rank, ref_id) |> dplyr::group_by(indicator_id) |>
    dplyr::summarise(primary = dplyr::first(ref_id), all = paste(unique(ref_id), collapse = ";"), .groups = "drop")
  k <- match(cat$id, best$indicator_id)
  cat$ref_ids <- best$all[k]
  r <- match(best$primary[k], reg$ref_id)
  for (cc in meta_cols) cat[[cc]] <- reg[[cc]][r]
  cat
}

CATALOGUE_CORE <- apply_reference_metadata(CATALOGUE_CORE)

# Register coverage summary (used by the Reference module and docs)
register_coverage <- function(cat = CATALOGUE_CORE, reg = REGISTER, links = REGISTER_LINKS) {
  if (!nrow(reg)) return(tibble::tibble())
  real <- cat$id[cat$in_library %in% TRUE | cat$has_api %in% TRUE]
  st <- links |> dplyr::group_by(ref_id) |>
    dplyr::summarise(n_linked = dplyr::n(), n_real = sum(indicator_id %in% real),
                     linked = paste(indicator_id, collapse = ", "), .groups = "drop")
  reg |> dplyr::left_join(st, by = "ref_id") |>
    dplyr::mutate(n_linked = dplyr::coalesce(n_linked, 0L), n_real = dplyr::coalesce(n_real, 0L),
                  platform_status = dplyr::case_when(
                    n_linked == 0 ~ "Framework / classification (no single indicator)",
                    n_real > 0 ~ "Real data in platform",
                    TRUE ~ "In catalogue — awaiting open data"))
}

# Card with register metadata for one indicator (Explorer > About, Reference)
reference_card <- function(m) {
  m <- as.list(m)
  if (is.null(m$ref_id) || is.na(m$ref_id)) return(htmltools::div(class = "small text-muted", "Not listed in the reference register."))
  row <- function(lbl, val) {
    ok <- if (inherits(val, c("shiny.tag", "shiny.tag.list"))) TRUE else length(val) == 1 && !is.na(val) && nzchar(val)
    if (ok) htmltools::tagList(htmltools::tags$dt(class = "col-sm-3", lbl), htmltools::tags$dd(class = "col-sm-9", val))
  }
  htmltools::tags$dl(class = "row small mb-0",
    row("Register entry", sprintf("%s — %s", m$ref_id, m$ref_name)),
    row("Framework / family", m$ref_family), row("Custodian", m$ref_custodian),
    row("What it measures", m$ref_measures), row("Calculation approach", m$ref_method),
    row("Spatial / temporal", paste(stats::na.omit(c(m$ref_scale, m$ref_temporal)), collapse = " · ")),
    row("SDG linkage", m$ref_sdg), row("GBF linkage", m$ref_gbf), row("IPBES framework", m$ref_ipbes),
    row("NCP (indicative)", m$ref_ncp), row("CICES (indicative)", m$ref_cices), row("Typical inputs", m$ref_inputs),
    row("Transferability", m$ref_transfer), row("Maturity", m$ref_maturity),
    row("Interpretation & limits", m$ref_limits),
    if (!is.null(m$ref_url) && !is.na(m$ref_url)) row("Methodology", htmltools::tags$a(href = m$ref_url, target = "_blank", rel = "noopener", m$ref_url)),
    if (!is.na(m$ref_ids) && grepl(";", m$ref_ids)) row("Also linked to", gsub(";", ", ", m$ref_ids)))
}
