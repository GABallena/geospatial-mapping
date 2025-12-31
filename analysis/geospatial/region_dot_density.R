#!/usr/bin/env Rscript
# Portfolio-safe script (paths/identifiers generalized; inputs not included in repo)
# ------- Working directory handling -------
# When run via `Rscript`, set working directory to the script's directory.
try({
  args_all <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args_all, value = TRUE)
  if(length(file_arg) == 1){
    script_path <- normalizePath(sub("^--file=", "", file_arg))
    setwd(dirname(script_path))
  }
}, silent = TRUE)
cat("Working directory:", getwd(), "\n")


# -----------------------------------------------------------------------------
# TARGET_REGION DOT-DENSITY PLOT (Using pre-merged outputs)
# -----------------------------------------------------------------------------
# This script now assumes that a separate Python script `adm4_census_join.py`
# has already produced:
#   output/adm4_with_population.csv
#   output/adm4_with_population.gpkg (optional)
#   output/adm4_lookup.csv (optional)
# It loads the merged data, detects a population column, and (optionally)
# renders an TARGET_REGION dot-density plot.
#
# Environment variables:
#   MAKE_PLOTS   (default TRUE)
#   DOT_UNIT     (default 1000; people per dot)
#   TARGET_EPSG  (default 32651)
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(sf)
  library(readxl)
  library(dplyr)
  library(janitor)
  library(stringr)
  library(readr)
  library(ggplot2)
})

options(sf_use_s2 = FALSE)

# --- Config -------------------------------------------------------------------
TARGET_REGION_NAME <- tolower(Sys.getenv("TARGET_REGION_NAME", "target region"))
BOUNDARIES_DIR <- Sys.getenv("BOUNDARIES_DIR", "boundaries")  # outline layer (not included in repo)
OUT_DIR       <- "output"; if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, TRUE)
PLOT_DIR      <- file.path(OUT_DIR, "plots"); if (!dir.exists(PLOT_DIR)) dir.create(PLOT_DIR, TRUE)
MAKE_PLOTS    <- tolower(Sys.getenv("MAKE_PLOTS",  "true")) %in% c("1","true","yes","y")
DOT_UNIT      <- suppressWarnings(as.integer(Sys.getenv("DOT_UNIT",   "1000"))); if (is.na(DOT_UNIT) || DOT_UNIT<1) DOT_UNIT <- 1000
TARGET_EPSG   <- suppressWarnings(as.integer(Sys.getenv("TARGET_EPSG", "32651"))); if (is.na(TARGET_EPSG)) TARGET_EPSG <- 32651

# --- Small, flat helpers ------------------------------------------------------
msg  <- function(...) cat(sprintf(...), "\n")
fail <- function(...) stop(sprintf(...), call. = FALSE)

std_code <- function(x) {
  x |> as.character() |> str_replace_all("\u00A0"," ") |> str_trim() |> str_replace_all("\\s+","") |> toupper()
}

pick_code_col <- function(nms) {
  low <- tolower(nms)
  prefs <- c("adm4_pcode","pcode","psgc","psgc_code","adm_4_pcode","new_10_pcode","new_10_digit_psgc")
  for (p in prefs) { i <- which(low==p)[1]; if (!is.na(i)) return(nms[i]) }
  g <- grep("(^|_)adm?4_?pcode$|^pcode$|^psgc(_code)?$", low, perl=TRUE)
  if (length(g)) return(nms[g[1]])
  NA_character_
}

pick_region_col <- function(nms) {
  low <- tolower(nms)
  prefs <- c("adm1_en","adm_1_en","region","reg_name","region_en")
  for (p in prefs) { i <- which(low==p)[1]; if (!is.na(i)) return(nms[i]) }
  g <- grep("adm1.*(name|en)|region", low)
  if (length(g)) return(nms[g[1]])
  NA_character_
}

pick_pop_col <- function(df) {
  nms <- names(df); low <- tolower(nms)
  prefs <- c("total_population","population_total","total_pop","pop_total","population","pop")
  for (p in prefs) { i <- which(low==p)[1]; if (length(i) && is.numeric(df[[i]])) return(nms[i]) }
  nums <- nms[vapply(df, is.numeric, logical(1))]
  if (length(nums)) {
    sums <- vapply(df[nums], function(v) sum(v, na.rm=TRUE), numeric(1))
    return(nums[which.max(sums)])
  }
  NA_character_
}

norm_city <- function(x) {
  x <- as.character(x)
  x <- str_to_upper(x); x <- str_replace_all(x, "\u00A0"," ")
  x <- str_trim(x); x <- str_replace_all(x, "^CITY OF ", "")
  x <- str_replace_all(x, "\\.", ""); x <- str_replace_all(x, "\\s+"," ")
  x
}

norm_bgy <- function(x) {
  x <- as.character(x)
  x <- str_to_upper(x); x <- str_replace_all(x, "\u00A0"," ")
  x <- str_trim(x); x <- str_replace_all(x, "^(BRGY\\.?|BARANGAY)\\s+", "")
  x <- str_replace_all(x, "\\.", ""); x <- str_replace_all(x, "\\s+"," ")
  x
}

CSV_IN  <- file.path(OUT_DIR, "adm4_with_population.csv")
GPKG_IN <- file.path(OUT_DIR, "adm4_with_population.gpkg")
if (!file.exists(CSV_IN) && !file.exists(GPKG_IN)) {
  fail("Expected merged outputs not found. Run: python adm4_census_join.py")
}

merged <- NULL
if (file.exists(GPKG_IN)) {
  msg("Reading merged GPKG …")
  merged <- tryCatch(suppressWarnings(st_read(GPKG_IN, quiet=TRUE)), error=function(e) NULL)
}
if (is.null(merged) && file.exists(CSV_IN)) {
  msg("Reading merged CSV …")
  merged <- suppressMessages(readr::read_csv(CSV_IN, show_col_types = FALSE))
}
if (is.null(merged)) fail("Could not read merged dataset.")

attr_df <- tryCatch(st_drop_geometry(merged), error=function(e) merged)
POP_COL <- pick_pop_col(attr_df)
if (is.na(POP_COL)) msg("WARNING: No population column inferred; plots may be empty.")

# --- Plot (simple, only if we can) -------------------------------------------
if (MAKE_PLOTS && !is.na(POP_COL)) {
  reg_col <- pick_region_col(names(merged))
  if (!is.na(reg_col)) {
    mm <- merged |> mutate(.region = tolower(as.character(.data[[reg_col]])))
    ncr <- mm |> filter(.region %in% c("ncr","Target Region") | grepl("national capital", .region))
    if (nrow(ncr) > 0 && is.numeric(ncr[[POP_COL]])) {
      adm1_shp <- file.path(BOUNDARIES_DIR, "phl_admbnda_adm1_psa_namria_20231106.shp")
      if (file.exists(adm1_shp)) {
        adm1 <- suppressWarnings(st_read(adm1_shp, quiet = TRUE)) |> clean_names()
        adm1 <- adm1 |> mutate(.region = tolower(as.character(.data[[pick_region_col(names(adm1))]])))
        outline <- st_transform(adm1, TARGET_EPSG) |> filter(.region %in% c("ncr","Target Region") | grepl("national capital", .region)) |> st_union()
        ncrp <- st_transform(ncr, TARGET_EPSG)
        v <- ncrp[[POP_COL]]; v[is.na(v)] <- 0
        counts <- pmax(0, ceiling(v / DOT_UNIT)); counts[v>0 & counts==0] <- 1
        pts <- vector("list", length(counts))
        for (i in seq_along(counts)) if (counts[i] > 0) pts[[i]] <- st_sample(ncrp[i, ], size = counts[i])
        pts <- do.call(c, pts)
        if (length(pts) > 0) {
          p <- ggplot() +
            geom_sf(data = ncrp, fill = NA, color = "grey80", linewidth = 0.2) +
            geom_sf(data = st_sf(geometry = pts), color = "#A0153E", size = 0.2, alpha = 0.5) +
            geom_sf(data = outline, fill = NA, color = "black", linewidth = 0.4) +
            theme_minimal(base_size = 12) +
            theme(panel.grid = element_blank(), axis.title = element_blank(), axis.text = element_blank()) +
            labs(title = "TARGET_REGION dot‑density (population)", subtitle = sprintf("1 dot = %s people", format(DOT_UNIT, big.mark=",")), caption = "Administrative boundaries + census-derived population (inputs not included in repo)")
          out_png <- file.path(PLOT_DIR, sprintf("ncr_dot_density_%s.png", DOT_UNIT))
          ggsave(out_png, p, width = 8, height = 8, dpi = 300)
          msg("Saved plot: %s", out_png)
        }
      }
    }
  }
} else if (!MAKE_PLOTS) {
  msg("MAKE_PLOTS=FALSE — skipping plots.")
}

msg("Done.")
