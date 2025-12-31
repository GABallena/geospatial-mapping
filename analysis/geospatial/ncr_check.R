#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(sf); library(readxl); library(dplyr); library(janitor); library(stringr); library(readr)
})
options(sf_use_s2 = FALSE)

boundaries_dir <- "data/boundaries"
adm4_shp <- file.path(boundaries_dir, "admin_level4.shp")
metadata_dir <- "data/metadata"
census_xlsx <- file.path(metadata_dir, "census_population_admin4.xlsx")
gpkg_out <- file.path("output", "admin4_with_population.gpkg")

guess_region_col <- function(nms) {
  nms_low <- tolower(nms)
  prefs <- c("adm1_en","adm_1_en","region","reg_name","region_en")
  for (p in prefs) if (p %in% nms_low) return(nms[nms_low == p][1])
  ix <- grep("adm1.*(name|en)|region", nms_low)
  if (length(ix)) return(nms[ix[1]])
  NA_character_
}

guess_code_col <- function(nms) {
  nms_low <- tolower(nms)
  prefs <- c("adm4_pcode","pcode","psgc","psgc_code","adm_4_pcode","adm_4_code")
  for (p in prefs) if (p %in% nms_low) return(nms[nms_low == p][1])
  ix <- grep("(^|_)adm?4_?pcode$|^pcode$|^psgc(_code)?$", nms_low, perl = TRUE)
  if (length(ix)) return(nms[ix[1]])
  ix <- grep("pcode$", nms_low)
  if (length(ix)) return(nms[ix[1]])
  NA_character_
}

std_code <- function(x) {
  x <- as.character(x)
  x <- stringr::str_trim(x)
  x <- stringr::str_replace_all(x, "\\u00A0", " ")
  x <- stringr::str_replace_all(x, "\\s+", "")
  toupper(x)
}

cat("Reading inputs...\n")
adm4 <- suppressWarnings(st_read(adm4_shp, quiet = TRUE)) %>% clean_names()
census <- suppressMessages(readxl::read_excel(census_xlsx, guess_max = 1e5)) %>% clean_names()

adm4_reg <- guess_region_col(names(adm4))
census_reg <- guess_region_col(names(census))

adm4_ncr <- adm4 %>% mutate(.region_val = tolower(as.character(.data[[adm4_reg]]))) %>%
  filter(.region_val %in% c("national capital region","ncr") | grepl("national capital", .region_val))

census_ncr <- census %>% mutate(.region_val = tolower(as.character(.data[[census_reg]]))) %>%
  filter(.region_val %in% c("national capital region","ncr") | grepl("national capital", .region_val))

n_adm4 <- nrow(adm4_ncr)
n_cen <- nrow(census_ncr)

cat(sprintf("ADM4 NCR rows: %s\n", format(n_adm4, big.mark=",")))
cat(sprintf("Census NCR rows: %s\n", format(n_cen, big.mark=",")))

if (file.exists(gpkg_out)) {
  merged <- suppressWarnings(st_read(gpkg_out, layer = "adm4_with_population", quiet = TRUE)) %>% clean_names()
  merged_reg <- guess_region_col(names(merged))
  merged_ncr <- merged %>% mutate(.region_val = tolower(as.character(.data[[merged_reg]]))) %>%
    filter(.region_val %in% c("national capital region","ncr") | grepl("national capital", .region_val))
  cat(sprintf("Merged NCR rows: %s\n", format(nrow(merged_ncr), big.mark=",")))
}

# Recreate NCR merged table via join on PCODEs
adm4_code <- guess_code_col(names(adm4)); if (is.na(adm4_code)) stop("ADM4 PCODE column not found")
census_code <- guess_code_col(names(census)); if (is.na(census_code)) stop("Census PCODE column not found")

adm4 <- adm4 %>% mutate(adm4_pcode_join = std_code(.data[[adm4_code]]),
                        adm4_pcode_noph = stringr::str_remove(adm4_pcode_join, '^PH'))
census <- census %>% mutate(pcode_join = std_code(.data[[census_code]]),
                            pcode_noph = stringr::str_remove(pcode_join, '^PH'))

adm4_ncr <- adm4 %>% mutate(.region_val = tolower(as.character(.data[[adm4_reg]]))) %>%
  filter(.region_val %in% c("national capital region","ncr") | grepl("national capital", .region_val))
census_ncr <- census %>% mutate(.region_val = tolower(as.character(.data[[census_reg]]))) %>%
  filter(.region_val %in% c("national capital region","ncr") | grepl("national capital", .region_val))

# Try exact join, then fallback to no-PH
join_try <- function(by_left, by_right) {
  tmp <- adm4_ncr %>% left_join(select(census_ncr, all_of(c(by_right, setdiff(names(census_ncr), c("geometry"))))),
                                by = setNames(by_right, by_left))
  census_cols <- setdiff(intersect(names(tmp), names(census_ncr)), by_right)
  matched <- if (length(census_cols)) sum(rowSums(!is.na(tmp[, census_cols, drop=FALSE])) > 0) else 0
  rate <- matched / nrow(tmp)
  list(rate = rate, data = tmp)
}

res1 <- join_try("adm4_pcode_join", "pcode_join")
res <- res1
key <- "pcode"
if (res1$rate < 0.8) {
  res2 <- join_try("adm4_pcode_noph", "pcode_noph")
  if (res2$rate > res1$rate) { res <- res2; key <- "pcode_no_ph" }
}
merged_ncr_rebuilt <- res$data

out_dir <- "output"; if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
readr::write_csv(st_drop_geometry(merged_ncr_rebuilt), file.path(out_dir, "ncr_merged_table.csv"))
cat("Wrote: output/ncr_merged_table.csv\n")

# Manila-specific fallback: name-based join for unmatched Manila rows
std_bgy_name <- function(x) {
  x <- as.character(x)
  x <- stringr::str_to_upper(x)
  x <- stringr::str_replace_all(x, "\\u00A0", " ")
  x <- stringr::str_trim(x)
  x <- stringr::str_replace_all(x, "^\\s*(BRGY\\.?|BARANGAY)\\s+", "")
  x <- stringr::str_replace_all(x, "\\s+", " ")
  x <- stringr::str_replace_all(x, "\\.", "")
  x
}

try({
  # Identify candidate city and barangay name columns on census
  cen_city_cols <- intersect(names(census_ncr), c("mun_city","city_municipality","city","municipality","mun","city_mun"))
  cen_bgy_cols  <- intersect(names(census_ncr), c("barangay","bgy","brgy_name","barangay_name"))
  # Identify ADM4 barangay name column
  adm4_bgy_cols <- intersect(names(adm4_ncr), c("adm4_en","adm_4_en","adm4_name","adm_4_name"))
  adm3_city_cols <- intersect(names(adm4_ncr), c("adm3_en","adm_3_en","adm3_name","adm_3_name"))
  if (length(cen_city_cols) > 0 && length(cen_bgy_cols) > 0 && length(adm4_bgy_cols) > 0 && length(adm3_city_cols) > 0) {
    cen_city <- cen_city_cols[1]
    cen_bgy  <- cen_bgy_cols[1]
    adm_bgy  <- adm4_bgy_cols[1]
    adm_city <- adm3_city_cols[1]

    census_manila <- census_ncr %>%
      mutate(.city_val = tolower(as.character(.data[[cen_city]]))) %>%
      filter(grepl("manila", .city_val)) %>%
      mutate(.bgy_std = std_bgy_name(.data[[cen_bgy]])) %>%
      select(.bgy_std, all_of(setdiff(names(census_ncr), c("geometry"))))

    adm_lookup <- adm4_ncr %>%
      mutate(.city_val = tolower(as.character(.data[[adm_city]]))) %>%
      filter(grepl("manila", .city_val)) %>%
      mutate(.bgy_std = std_bgy_name(.data[[adm_bgy]])) %>%
      st_drop_geometry() %>%
      select(adm4_pcode_join, .bgy_std)

    if (nrow(census_manila) > 0 && nrow(adm_lookup) > 0) {
      nb_vals <- adm_lookup %>% distinct() %>% left_join(census_manila, by = ".bgy_std", suffix = c("", ".nb")) %>% select(-.bgy_std)
      merged_ncr_rebuilt <- merged_ncr_rebuilt %>% left_join(nb_vals, by = "adm4_pcode_join", suffix = c("", ".nb"))
      # Coalesce overlapping columns from .nb where original is NA
      for (col in intersect(names(census_manila), names(merged_ncr_rebuilt))) {
        nb_col <- paste0(col, ".nb")
        if (nb_col %in% names(merged_ncr_rebuilt)) {
          merged_ncr_rebuilt[[col]] <- dplyr::coalesce(merged_ncr_rebuilt[[col]], merged_ncr_rebuilt[[nb_col]])
          merged_ncr_rebuilt[[nb_col]] <- NULL
        }
      }
      # Save refreshed table
      readr::write_csv(st_drop_geometry(merged_ncr_rebuilt), file.path(out_dir, "ncr_merged_table.csv"))
      cat("Applied Manila fallback and refreshed: output/ncr_merged_table.csv\n")
    }
  }
}, silent = TRUE)

# Unmatched lists (recomputed after fallback)
joined_key_col <- if (key == "pcode") "pcode_join" else "pcode_noph"
joined_keys <- unique(na.omit(merged_ncr_rebuilt[[joined_key_col]]))
unmatched_census <- census_ncr %>% filter(!(!!sym(joined_key_col) %in% joined_keys))
if (nrow(unmatched_census) > 0) {
  readr::write_csv(unmatched_census, file.path(out_dir, "ncr_unmatched_census.csv"))
  cat("Wrote: output/ncr_unmatched_census.csv\n")
}

adm4_keys <- unique(na.omit(merged_ncr_rebuilt$adm4_pcode_join))
unmatched_adm4 <- adm4_ncr %>% filter(!(adm4_pcode_join %in% census_ncr$pcode_join))
if (nrow(unmatched_adm4) > 0) {
  readr::write_csv(st_drop_geometry(unmatched_adm4), file.path(out_dir, "ncr_unmatched_adm4.csv"))
  cat("Wrote: output/ncr_unmatched_adm4.csv\n")
}
