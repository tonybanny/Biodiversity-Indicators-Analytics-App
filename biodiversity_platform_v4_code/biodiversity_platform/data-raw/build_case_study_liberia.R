# Export Liberia's library data + metadata to /tmp/cs, then build the workbook:
#   Rscript data-raw/build_case_study_liberia.R && python3 data-raw/build_case_study_liberia.py
suppressMessages(source("bootstrap.R"))
dir.create("/tmp/cs", showWarnings = FALSE)
ISO <- Sys.getenv("CASE_ISO3", "LBR"); NAME <- iso3_to_name(ISO)
d <- load_library_all(); d <- d[d$iso3 == ISO, ]; d <- d[order(d$indicator_id, d$year), ]
cat <- CATALOGUE_CORE; k <- match(d$indicator_id, cat$id)
out <- data.frame(country = NAME, region = NA, indicator = d$indicator_id, indicator_name = cat$name[k], year = d$year,
                  value = signif(d$value, 6), lower = d$lower, upper = d$upper, unit = cat$unit[k], source = d$source,
                  theme = cat$theme[k], dpsir = cat$dpsir[k], data_origin = sub("library:", "", d$dataset))
readr::write_csv(out, "/tmp/cs/lbr_data.csv", na = "")
m <- LIBRARY_MANIFEST[LIBRARY_MANIFEST$indicator_id %in% unique(d$indicator_id), ]
mm <- merge(m, cat[, c("id", "name", "theme", "dpsir", "unit", "dir", "url", "gbf", "sdg", "desc")], by.x = "indicator_id", by.y = "id")
readr::write_csv(mm, "/tmp/cs/lbr_meta.csv", na = "")
mod <- cat[cat$scale == "national" & !cat$id %in% unique(d$indicator_id), c("id", "name", "theme", "unit", "model_method")]
readr::write_csv(mod, "/tmp/cs/lbr_modelled.csv", na = "")
