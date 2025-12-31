
# ---- Config ----
AOI_BBOX <- Sys.getenv("AOI_BBOX", "")  # optional: "xmin,ymin,xmax,ymax" in lon/lat
OUT_DIR <- Sys.getenv("OUT_DIR", "results/figures/maps")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

#!/usr/bin/env Rscript
# Portfolio-safe script (paths/identifiers generalized; inputs not included).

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

# elevation_map.R — TARGET_REGION + Manila Bay (finalized per spec, patched)
# 1) Elevation map of TARGET_REGION (clipped to TARGET_REGION polygon)
# 2) Full DEM coverage maps (hillshade/elevation, slope, aspect, roughness) with a translucent
#    rectangular box showing the transect area — NO cropping; entire DEM extent
# 3) 3D plot aligned to the transect, with the band overlaid (robust fallback if overlay unsupported)


suppressWarnings({
  options(rgl.useNULL = TRUE)
  options(sf_use_s2 = FALSE)
})

suppressPackageStartupMessages({
  pkgs <- c("readr","stringr","sf","ggplot2","rlang",
            "ggnewscale","terra","raster","rayshader","rgl","optparse","rayrender")
  miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss)) install.packages(miss, repos = "https://cloud.r-project.org")
  invisible(lapply(pkgs, function(p) suppressWarnings(library(p, character.only = TRUE))))
})

# Silence NSE notes for ggplot2 aesthetics in scripts
utils::globalVariables(c(
  "x","y","elev","hill","slope","aspect","rough","level",
  "distance_km","elevation_m","col","name",".data"
))

fail <- function(...) stop(paste0(...), call. = FALSE)

# ------------------------- CLI -------------------------
opt_list <- list(
  optparse::make_option("--metadata_dir", type = "character", default = "philippine_metadata"),
  optparse::make_option("--dem_input",    type = "character", default = file.path("philippine_metadata","elevation","rasters_COP30","DEM.tif")),
  optparse::make_option("--adm1_dir",     type = "character", default = "phl_adm_psa_namria_20231106_shp"),
  optparse::make_option("--adm1_shp",     type = "character", default = "phl_admbnda_adm1_psa_namria_20231106.shp"),
  optparse::make_option("--sites_csv",    type = "character", default = "PROJECT DATA MASTERLIST - PROJECT Y1 DATA.tsv"),

  optparse::make_option("--utm_epsg",     type = "integer",   default = 32651),
  optparse::make_option("--spacing_m",    type = "double",    default = 30),
  optparse::make_option("--margin_m",     type = "double",    default = 1500),
  optparse::make_option("--zscale_2d",    type = "double",    default = 30),

  # stronger vertical exaggeration by default (smaller = more dramatic)
  optparse::make_option("--zscale_3d",    type = "double",    default = 1),

  optparse::make_option("--skip_3d",      type = "logical",   default = FALSE),
  optparse::make_option("--hq_3d",        type = "logical",   default = FALSE),
  optparse::make_option("--hq_samples",   type = "integer",   default = 256),
  optparse::make_option("--bg_color",     type = "character", default = "#f5f3ef"),

  # Viz controls
  optparse::make_option("--overlay_alpha",     type = "double",  default = 0.35),
  optparse::make_option("--overlay_outline",   type = "logical", default = TRUE),
  optparse::make_option("--full_res",          type = "double",  default = 0),     # 0 = native resolution for full DEM plots
  optparse::make_option("--contour_interval",  type = "double",  default = 50),


  # OSM water features
  optparse::make_option("--use_osm_water", type = "logical", default = TRUE),
  optparse::make_option("--osm_pbf",       type = "character", default = "TARGET_COUNTRY-latest.osm.pbf"),
  optparse::make_option("--river_width_m", type = "double",   default = 40),
  optparse::make_option("--river_depth_m", type = "double",   default = 3),
  optparse::make_option("--osm_bbox_buffer_km", type = "double", default = 15),
  optparse::make_option("--sea_level_m", type = "double", default = 0.5),

  # 3D camera/style — defaults set to view from SW, long-ways
  optparse::make_option("--theta_3d",     type = "double",    default = 225+90),
  optparse::make_option("--phi_3d",       type = "double",    default = 45),
  optparse::make_option("--zoom_3d",      type = "double",    default = 0.5),
  optparse::make_option("--w3d",          type = "integer",   default = 1200),
  optparse::make_option("--h3d",          type = "integer",   default = 800),

  # Memory/IO controls
  optparse::make_option("--tmp_dir",           type = "character", default = file.path("output","tmp")),
  optparse::make_option("--mem_frac",          type = "double",    default = 0.85),
  optparse::make_option("--gdal_cache_mb",     type = "integer",   default = 12000),
  optparse::make_option("--max_mat_dim",       type = "integer",   default = 3000),
  optparse::make_option("--raster_chunksize",  type = "double",    default = 4e7)
)
opt <- optparse::parse_args(optparse::OptionParser(option_list = opt_list))

# Water color used across 2D and 3D outputs
water_col <- "#09274b"

# ------------------------- Paths/CRS -------------------------
adm1_dir     <- opt$adm1_dir
adm1_shp     <- file.path(adm1_dir, opt$adm1_shp)
sites_csv    <- opt$sites_csv

target_crs <- sprintf("EPSG:%d", opt$utm_epsg)  # UTM 51N default
zscale_2d  <- opt$zscale_2d
zscale_3d  <- opt$zscale_3d

out_dir  <- "output"; dir.create(out_dir, FALSE, TRUE)
plot_dir <- file.path(out_dir, "plots");   dir.create(plot_dir, FALSE, TRUE)
vec_dir  <- file.path(out_dir, "vectors"); dir.create(vec_dir,  FALSE, TRUE)
data_dir <- file.path(out_dir, "data");    dir.create(data_dir, FALSE, TRUE)

# ------------------------- Memory config -------------------------
mem_config <- function(tmp_dir = opt$tmp_dir, mem_frac = opt$mem_frac,
                       gdal_cache_mb = opt$gdal_cache_mb, raster_chunksize = opt$raster_chunksize) {
  dir.create(tmp_dir, showWarnings = FALSE, recursive = TRUE)
  # Terra/raster temp and memory behavior
  try(terra::terraOptions(tempdir = tmp_dir, memfrac = mem_frac, progress = 0), silent = TRUE)
  try(raster::rasterOptions(tmpdir = tmp_dir, tmpprefix = "rs_", chunksize = raster_chunksize,
                            overwrite = TRUE, progress = ""), silent = TRUE)
  # GDAL cache (in MB)
  Sys.setenv(GDAL_CACHEMAX = as.character(gdal_cache_mb))
  # Make sure R uses the tmpdir as well
  Sys.setenv(TMPDIR = tmp_dir)
}
mem_cleanup <- function() {
  try(terra::tmpFiles(current = TRUE, remove = TRUE), silent = TRUE)
  invisible(gc())
}

# Convert DEM extent to an sf polygon in the DEM CRS
dem_extent_polygon <- function(dem_spatraster) {
  e <- terra::ext(dem_spatraster)
  crs_dem <- sf::st_crs(terra::crs(dem_spatraster))
  poly <- sf::st_polygon(list(rbind(c(e$xmin,e$ymin), c(e$xmax,e$ymin), c(e$xmax,e$ymax), c(e$xmin,e$ymax), c(e$xmin,e$ymin))))
  sf::st_sfc(poly, crs = crs_dem)
}

# Ensure OSM water features are polygons; polygonize linework if necessary
ensure_water_polygons <- function(x, to_crs = target_crs) {
  if (is.null(x) || !inherits(x, "sf") || nrow(x) == 0) return(NULL)
  x <- suppressWarnings(sf::st_make_valid(sf::st_transform(x, sf::st_crs(to_crs))))
  g <- sf::st_geometry(x)
  types <- unique(as.character(sf::st_geometry_type(g)))
  if (any(types %in% c("LINESTRING","MULTILINESTRING","GEOMETRYCOLLECTION"))) {
    ml <- try(suppressWarnings(sf::st_cast(x, "MULTILINESTRING")), silent = TRUE)
    if (!inherits(ml, "try-error")) {
      poly <- try(suppressWarnings(sf::st_polygonize(sf::st_union(sf::st_geometry(ml)))), silent = TRUE)
      if (!inherits(poly, "try-error")) {
        poly <- suppressWarnings(sf::st_collection_extract(poly, "POLYGON"))
        x_poly <- try(suppressWarnings(sf::st_as_sf(poly)), silent = TRUE)
        if (!inherits(x_poly, "try-error") && !is.null(x_poly) && nrow(x_poly) > 0) {
          x <- x_poly
        }
      }
    }
  }
  x <- suppressWarnings(sf::st_collection_extract(x, "POLYGON"))
  if (is.null(x) || nrow(x) == 0) return(NULL)
  suppressWarnings(sf::st_make_valid(x))
}

# Read OSM water features (rivers, lakes, reservoirs) clipped to the DEM extent
read_osm_water <- function(osm_pbf, extent_sfc, to_crs = target_crs, river_width_m = 40, buffer_m = 0) {
  if (!file.exists(osm_pbf)) return(NULL)

  # Prepare buffered bbox in WGS84 for fast GDAL clipping
  ext_poly <- extent_sfc
  if (isTRUE(buffer_m > 0)) {
    ext_poly <- try(suppressWarnings(sf::st_buffer(extent_sfc, buffer_m)), silent = TRUE)
    if (inherits(ext_poly, "try-error")) ext_poly <- extent_sfc
  }
  bb_wgs <- try(sf::st_bbox(sf::st_transform(ext_poly, 4326)), silent = TRUE)
  if (inherits(bb_wgs, "try-error")) return(NULL)
  spat <- as.character(unname(c(bb_wgs$xmin, bb_wgs$ymin, bb_wgs$xmax, bb_wgs$ymax)))

  # Speed up OSM read
  Sys.setenv(OGR_INTERLEAVED_READING = "YES", OSM_USE_CUSTOM_INDEXING = "YES")

  # Helpers
  to_chr <- function(x) if (is.factor(x)) as.character(x) else x
  low    <- function(x) tolower(to_chr(x))
  extract_tag <- function(ot, key) {
    m <- stringr::str_match(to_chr(ot), paste0('"', key, '"=>"?','([^"]+)', '"'))
    tolower(m[,2])
  }

  parts <- list()

  # 1) Multipolygons via GDAL clip
  tmp_mp <- tempfile(fileext = ".gpkg")
  invisible(try(sf::gdal_utils("vectortranslate", source = osm_pbf, destination = tmp_mp,
                               options = c("-f","GPKG","-spat", spat, "-nln","multipolygons","multipolygons")), silent = TRUE))
  if (file.exists(tmp_mp)) {
    mp <- try(sf::st_read(tmp_mp, layer = "multipolygons", quiet = TRUE), silent = TRUE)
    if (!inherits(mp, "try-error") && nrow(mp) > 0) {
      ot <- to_chr(mp$other_tags)
      natural2 <- if ("natural" %in% names(mp)) low(mp$natural) else NA_character_
      landuse2 <- if ("landuse" %in% names(mp)) low(mp$landuse) else NA_character_
      water2   <- extract_tag(ot, "water")
      waterway2<- if ("waterway" %in% names(mp)) low(mp$waterway) else NA_character_
      keep_mp <- (natural2 %in% c("water","bay","lagoon")) |
                 (landuse2 == "reservoir") |
                 (water2 %in% c("river","riverbank","lake","reservoir","lagoon","bay","pond","basin","harbour")) |
                 (waterway2 == "riverbank")
      if (any(keep_mp, na.rm = TRUE)) {
        sel <- mp[keep_mp %in% TRUE, , drop = FALSE]
        sel <- sf::st_transform(sel, sf::st_crs(to_crs))
        parts[[length(parts)+1]] <- sf::st_make_valid(sel)
      }
    }
  }

  # 2) other_relations sometimes contain lakes/bays
  tmp_rel <- tempfile(fileext = ".gpkg")
  invisible(try(sf::gdal_utils("vectortranslate", source = osm_pbf, destination = tmp_rel,
                               options = c("-f","GPKG","-spat", spat, "-nln","other_relations","other_relations")), silent = TRUE))
  if (file.exists(tmp_rel)) {
    rel <- try(sf::st_read(tmp_rel, layer = "other_relations", quiet = TRUE), silent = TRUE)
    if (!inherits(rel, "try-error") && nrow(rel) > 0) {
      ot_r <- to_chr(rel$other_tags)
      natural_r <- if ("natural" %in% names(rel)) low(rel$natural) else NA_character_
      landuse_r <- if ("landuse" %in% names(rel)) low(rel$landuse) else NA_character_
      water_r   <- extract_tag(ot_r, "water")
      keep_rel <- (natural_r %in% c("water","bay","lagoon")) |
                  (landuse_r == "reservoir") |
                  (water_r %in% c("river","riverbank","lake","reservoir","lagoon","bay","pond","basin","harbour"))
      if (any(keep_rel, na.rm = TRUE)) {
        sel <- rel[keep_rel %in% TRUE, , drop = FALSE]
        sel <- sf::st_transform(sel, sf::st_crs(to_crs))
        parts[[length(parts)+1]] <- sf::st_make_valid(sel)
      }
    }
  }

  # 3) Waterway lines (rivers/streams) buffered to width
  # Use st_read with wkt filter for lines to avoid extra tempfile
  bbox_geom <- try(sf::st_as_sfc(sf::st_bbox(sf::st_transform(ext_poly, 4326))), silent = TRUE)
  wkt <- try(sf::st_as_text(sf::st_geometry(bbox_geom)), silent = TRUE)
  read_lines <- suppressWarnings(try(sf::st_read(osm_pbf, layer = "lines", wkt_filter = wkt, quiet = TRUE), silent = TRUE))
  if (!inherits(read_lines, "try-error") && !is.null(read_lines) && nrow(read_lines) > 0) {
    wnames <- c("river","stream","canal","drain","ditch")
    v <- read_lines
    # tag helpers
    tag_in_values <- function(df, col, values) {
      if (!col %in% names(df)) return(rep(FALSE, nrow(df)))
      vv <- df[[col]]; if (is.factor(vv)) vv <- as.character(vv)
      tolower(vv) %in% values
    }
    other_tags_has <- function(df, pattern) {
      if (!"other_tags" %in% names(df)) return(rep(FALSE, nrow(df)))
      ot2 <- df$other_tags; if (is.factor(ot2)) ot2 <- as.character(ot2)
      grepl(pattern, ot2, ignore.case = TRUE)
    }
    keep_l <- rep(FALSE, nrow(v))
    keep_l <- keep_l | tag_in_values(v, "waterway", wnames)
    keep_l <- keep_l | other_tags_has(v, '\\"waterway\\"\\s*=>\\s*\\"(river|stream|canal|drain|ditch)\\"')
    if (any(keep_l)) {
      lsel <- v[keep_l, , drop = FALSE]
      lsel <- sf::st_transform(lsel, sf::st_crs(to_crs))
      lbuf <- suppressWarnings(sf::st_buffer(lsel, dist = river_width_m/2))
      parts[[length(parts)+1]] <- sf::st_make_valid(lbuf)
    }
  }

  if (!length(parts)) return(NULL)
  water <- do.call(rbind, lapply(parts, function(x) {
    tryCatch(sf::st_zm(x, drop = TRUE, what = "ZM"), error = function(e) x)
  }))
  water <- suppressWarnings(sf::st_make_valid(water))
  water <- suppressWarnings(sf::st_intersection(water, extent_sfc))
  if (inherits(water, "try-error") || is.null(water) || nrow(water) == 0) return(NULL)
  uni <- suppressWarnings(sf::st_union(water))
  if (inherits(uni, "try-error")) return(NULL)
  out <- sf::st_as_sf(uni)
  message(sprintf("OSM water features in bbox: %s feature(s)", nrow(out)))
  out
}

# Build water mask polygons (elevation <= 0), optionally buffered to smooth coastlines
build_ocean_and_inland_masks <- function(dem_spatraster, sea_level = 0.5, smooth = TRUE, buffer_m = 30) {
  # Base mask: cells <= sea_level
  below <- try(dem_spatraster <= sea_level, silent = TRUE)
  if (inherits(below, "try-error")) return(list(ocean=NULL, inland=NULL))
  p_below <- try(terra::as.polygons(below, dissolve = TRUE, values = TRUE), silent = TRUE)
  if (inherits(p_below, "try-error")) return(list(ocean=NULL, inland=NULL))
  vals_b <- try(terra::values(p_below)[,1], silent = TRUE)
  if (inherits(vals_b, "try-error")) return(list(ocean=NULL, inland=NULL))
  p_below <- p_below[vals_b == 1, drop = FALSE]

  # Additional mask: NA regions touching the outer DEM extent (treat as ocean)
  p_na_edge_sf <- NULL
  na_r <- try(is.na(dem_spatraster), silent = TRUE)
  if (!inherits(na_r, "try-error")) {
    p_na <- try(terra::as.polygons(na_r, dissolve = TRUE, values = TRUE), silent = TRUE)
    if (!inherits(p_na, "try-error") && nrow(terra::as.data.frame(p_na)) > 0) {
      vals_n <- try(terra::values(p_na)[,1], silent = TRUE)
      if (!inherits(vals_n, "try-error")) {
        p_na <- p_na[vals_n == 1, drop = FALSE]
        if (nrow(terra::as.data.frame(p_na)) > 0) {
          sf_na <- try(sf::st_as_sf(p_na), silent = TRUE)
          if (!inherits(sf_na, "try-error")) {
            sf_na <- suppressWarnings(sf::st_make_valid(sf_na))
            ext   <- dem_extent_polygon(dem_spatraster)
            edge  <- sf::st_boundary(ext)
            on_edge_na <- lengths(sf::st_intersects(sf_na, edge)) > 0
            if (any(on_edge_na)) p_na_edge_sf <- sf_na[on_edge_na, , drop = FALSE]
          }
        }
      }
    }
  }

  # Combine below-sea-level and edge-NA ocean candidates
  sfp <- NULL
  if (nrow(terra::as.data.frame(p_below)) > 0) {
    sfp <- try(sf::st_as_sf(p_below), silent = TRUE)
    if (!inherits(sfp, "try-error")) sfp <- suppressWarnings(sf::st_make_valid(sfp))
  }
  if (!is.null(p_na_edge_sf)) {
    if (is.null(sfp)) {
      sfp <- p_na_edge_sf
    } else {
      sfp <- try(suppressWarnings(sf::st_make_valid(rbind(sfp, p_na_edge_sf))), silent = TRUE)
      if (inherits(sfp, "try-error")) sfp <- suppressWarnings(sf::st_make_valid(sf::st_union(sfp)))
    }
  }
  if (is.null(sfp) || nrow(sfp) == 0) return(list(ocean=NULL, inland=NULL))

  if (isTRUE(smooth)) {
    sm <- try(sf::st_buffer(sf::st_buffer(sfp, buffer_m), -buffer_m), silent = TRUE)
    if (!inherits(sm, "try-error")) sfp <- sm
  }
  ext   <- dem_extent_polygon(dem_spatraster)
  edge  <- sf::st_boundary(ext)
  on_edge <- lengths(sf::st_intersects(sfp, edge)) > 0
  ocean  <- if (any(on_edge)) sfp[on_edge, , drop=FALSE] else NULL
  inland <- if (any(!on_edge)) sfp[!on_edge, , drop=FALSE] else NULL
  list(
    ocean  = if (!is.null(ocean))  suppressWarnings(sf::st_make_valid(ocean))  else NULL,
    inland = if (!is.null(inland)) suppressWarnings(sf::st_make_valid(inland)) else NULL
  )
}

# ------------------------- Helpers -------------------------
pick_dem <- function(path_or_dir) {
  if (file.exists(path_or_dir) && !dir.exists(path_or_dir)) {
    grepl("\\.(tif|tiff)$", path_or_dir, TRUE) || fail("DEM is not a GeoTIFF: ", path_or_dir)
    message("Using DEM: ", path_or_dir); return(path_or_dir)
  }
  dir.exists(path_or_dir) || fail("DEM folder not found: ", path_or_dir)
  tifs <- list.files(path_or_dir, "\\.(tif|tiff)$", TRUE, TRUE)
  length(tifs) > 0 || fail("No GeoTIFFs under: ", path_or_dir)
  dem_only <- tifs[grepl("_DEM\\.tif$", basename(tifs), TRUE)]
  if (!length(dem_only)) dem_only <- tifs[!grepl("hillshade|slope|aspect|rough|tri|tpi", basename(tifs), TRUE)]
  length(dem_only) > 0 || fail("No DEM candidate found (only viz rasters present).")
  dem_only[which.max(file.info(dem_only)$mtime)]
}

read_sites <- function(csv_path, to_crs = target_crs) {
  file.exists(csv_path) || fail("Sites table not found: ", csv_path)
  s <- readr::read_tsv(csv_path, show_col_types = FALSE)
  # local clean_names equivalent (avoid janitor dependency)
  clean_names <- function(n) {
    n <- tolower(gsub("[^A-Za-z0-9]+", "_", n))
    n <- gsub("^_+|_+$", "", n)
    make.unique(n, sep = "_")
  }
  names(s) <- clean_names(names(s))
  required <- c("sample_code", "longitude", "latitude")
  all(required %in% names(s)) || fail("Masterlist must contain: sample_code, longitude, latitude (after clean_names).")
  s <- s[, c("sample_code","longitude","latitude")]
  names(s) <- c("name","lon","lat")
  s$lon <- suppressWarnings(as.numeric(s$lon))
  s$lat <- suppressWarnings(as.numeric(s$lat))
  s <- s[is.finite(s$lon) & is.finite(s$lat),]
  nrow(s) > 1 || fail("Need ≥2 valid sites with lon/lat.")
  sf::st_as_sf(s, coords = c("lon","lat"), crs = 4326) |> sf::st_transform(to_crs)
}

# (removed site mask/geojson helpers)

read_ncr <- function(adm1_shp, to_crs = target_crs) {
  file.exists(adm1_shp) || fail("ADM1 shapefile not found: ", adm1_shp)
  adm1 <- sf::st_read(adm1_shp, quiet = TRUE)
  txt  <- toupper(apply(sf::st_drop_geometry(adm1), 1, paste, collapse=" "))
  ncr  <- adm1[grepl("NATIONAL CAPITAL|\\bNCR\\b", txt), ]
  nrow(ncr) > 0 || fail("TARGET_REGION polygon not found in ADM1.")
  sf::st_union(sf::st_transform(ncr, to_crs))
}

# Reproject DEM to UTM (meters) — NO cropping
prep_dem_full <- function(dem_path, to_crs = target_crs, res_m = 30) {
  r0 <- terra::rast(dem_path)
  terra::project(r0, to_crs, method = "bilinear", res = res_m)
}

# Transect from sites (NE→SW) and fat rectangle around it
transect_ne_sw <- function(sites_sf, margin_m = 1500) {
  crs_metric <- sf::st_crs(sites_sf)
  u <- c( 1/sqrt(2), -1/sqrt(2))
  v <- c( 1/sqrt(2),  1/sqrt(2))
  P <- sf::st_coordinates(sites_sf)[,1:2, drop=FALSE]
  t <- P %*% u; s <- P %*% v
  tmin <- min(t); tmax <- max(t)
  c0   <- stats::median(s)
  half_w <- max(abs(s - c0)) + margin_m
  p1 <- as.numeric(tmin * u + c0 * v)
  p2 <- as.numeric(tmax * u + c0 * v)
  line <- sf::st_sfc(sf::st_linestring(rbind(p1, p2)), crs = crs_metric) |> sf::st_as_sf()
  rect_ts <- rbind(
    c(tmin, c0 - half_w), c(tmax, c0 - half_w),
    c(tmax, c0 + half_w), c(tmin, c0 + half_w),
    c(tmin, c0 - half_w)
  )
  to_xy <- function(ts) cbind(ts[,1] %*% t(u) + ts[,2] %*% t(v))
  bar   <- sf::st_sfc(sf::st_polygon(list(to_xy(rect_ts))), crs = crs_metric) |> sf::st_as_sf()
  list(line = line, bar = bar)
}

# ------------------------- Rayshader 2D map -------------------------
render_rayshade_2d <- function(dem_spatraster, png_out, zscale = zscale_2d, osm_water = NULL) {
  r_dem <- raster::raster(dem_spatraster)
  mat   <- rayshader::raster_to_matrix(r_dem)
  amb   <- rayshader::ambient_shade(mat, zscale = zscale)
  ray   <- rayshader::ray_shade(mat, zscale = zscale, lambert = TRUE)
  img   <- rayshader::sphere_shade(
    mat, sunangle = 45,
    texture = rayshader::create_texture(
      light = "#f6f8fa", shadow = "#a0b4c8", left = "#6aa1c6", right = "#3e6d8c", center = "#d6e3ef"
    )
  ) |>
    rayshader::add_shadow(ray, 0.4) |>
    rayshader::add_shadow(amb, 0.3)

  # Optional OSM water overlay blended onto the shaded image
  if (!is.null(osm_water) && inherits(osm_water, "sf")) {
    try({
      water_vect <- terra::vect(sf::st_transform(osm_water, sf::st_crs(terra::crs(dem_spatraster))))
      water_ds <- terra::rasterize(water_vect, dem_spatraster, field = 1, background = 0, touches = TRUE)
      water_mat <- rayshader::raster_to_matrix(raster::raster(water_ds))
      aw <- 0.9 * pmin(pmax(water_mat, 0), 1)
      rgb <- as.numeric(grDevices::col2rgb(water_col))/255
      for (k in 1:3) {
        ch <- img[,,k]
        ch <- (1 - aw) * ch + aw * rgb[k]
        img[,,k] <- pmin(pmax(ch, 0), 1)
      }
    }, silent = TRUE)
  }

  grDevices::png(png_out, width = 2000, height = 2000, bg = "white")
  on.exit(grDevices::dev.off(), add = TRUE)
  rayshader::plot_map(img)
  message("Wrote: ", png_out)
}

# ------------------------- 2D Maps (ggplot) -------------------------
build_ncr_elevation_plot <- function(dem_full, ncr_union,
                                     res_m = 0,
                                     osm_water = NULL,
                                     sites_sf = NULL) {
  dem_crs <- sf::st_crs(terra::crs(dem_full))
  ncr_v <- terra::vect(sf::st_transform(ncr_union, dem_crs))
  dem_clip <- terra::mask(terra::crop(dem_full, ncr_v), ncr_v)
  masks <- build_ocean_and_inland_masks(dem_clip, sea_level = opt$sea_level_m)
  cur_res <- mean(terra::res(dem_clip))
  if (res_m > 0) {
    fact <- max(1, round(res_m / cur_res))
    dem_plot <- if (fact > 1) terra::aggregate(dem_clip, fact = fact, fun = mean, na.rm = TRUE) else dem_clip
  } else {
    dem_plot <- dem_clip
  }

  masks <- build_ocean_and_inland_masks(dem_plot, sea_level = opt$sea_level_m)
  slope  <- terra::terrain(dem_plot, v = "slope",  unit = "radians")
  aspect <- terra::terrain(dem_plot, v = "aspect", unit = "radians")
  # Hillshade from the east (90°) in radians mode
  hill   <- terra::shade(slope, aspect, angle = 40, direction = 90, normalize = TRUE)
  elev_df <- as.data.frame(dem_plot, xy = TRUE, na.rm = FALSE); names(elev_df) <- c("x","y","elev")
  hill_df <- as.data.frame(hill, xy = TRUE, na.rm = FALSE); names(hill_df) <- c("x","y","hill")

  ci <- opt$contour_interval
  rng <- suppressWarnings(terra::minmax(dem_plot))
  lvls <- try(seq(from = floor(rng[1]/ci)*ci, to = ceiling(rng[2]/ci)*ci, by = ci), silent = TRUE)
  cont_sf <- NULL
  if (!inherits(lvls, "try-error") && length(lvls) > 1) {
    ct <- try(terra::as.contour(dem_plot, levels = lvls), silent = TRUE)
    if (!inherits(ct, "try-error")) cont_sf <- try(sf::st_as_sf(ct), silent = TRUE)
  }

  ocean_layer  <- if (!is.null(masks$ocean))  ggplot2::geom_sf(data = masks$ocean,  inherit.aes = FALSE, fill = water_col, color = NA) else NULL
  inland_layer <- if (!is.null(masks$inland)) ggplot2::geom_sf(data = masks$inland, inherit.aes = FALSE, fill = ggplot2::alpha(water_col, 0.12), color = NA) else NULL
  osm_layer    <- if (!is.null(osm_water))    ggplot2::geom_sf(data = osm_water,    inherit.aes = FALSE, fill = water_col, color = NA) else NULL
  p <- ggplot2::ggplot() +
    ggplot2::geom_raster(data = elev_df, ggplot2::aes_string(x = "x", y = "y", fill = "elev")) +
    ggplot2::scale_fill_gradient(low = "black", high = "white", na.value = NA,
                                 guide = ggplot2::guide_colorbar(title = "Elevation (m)")) +
  ggplot2::geom_raster(data = hill_df, ggplot2::aes_string(x = "x", y = "y", alpha = "hill"), fill = "black") +
    ggplot2::scale_alpha(range = c(0, 0.35), guide = "none") +
  { if (!is.null(cont_sf) && inherits(cont_sf, "sf")) ggplot2::geom_sf(data = cont_sf, ggplot2::aes_string(color = "level"), linewidth = 0.2) else NULL } +
    { if (!is.null(cont_sf) && inherits(cont_sf, "sf")) ggplot2::scale_color_gradient(low = "#6D597A", high = "#B56576", guide = "none") else NULL } +
  { if (requireNamespace("ggnewscale", quietly = TRUE)) ggnewscale::new_scale_fill() else NULL } +
  inland_layer + ocean_layer + osm_layer +
  ggplot2::coord_sf(expand = FALSE) + ggplot2::theme_void()
  return(p)
}

# (A) Elevation map of TARGET_REGION (hypsometric + hillshade), clipped to TARGET_REGION polygon
plot_ncr_elevation <- function(dem_full, ncr_union,
                               out_png = file.path(plot_dir, "ncr_elevation_map.png"),
                               res_m = 0,
                               osm_water = NULL,
                               sites_sf = NULL) {
  p <- build_ncr_elevation_plot(dem_full, ncr_union, res_m = res_m, osm_water = osm_water)
  ggplot2::ggsave(out_png, p, width = 10, height = 10, dpi = 300, bg = "white")
  message("Wrote: ", out_png)
}

build_full_layer_plot <- function(dem_full, bar_sf, layer = c("hillshade","slope","aspect","roughness"),
                                  res_m = 0, contour_interval = 50,
                                  overlay_alpha = 0.35, overlay_outline = FALSE,
                                  osm_water = NULL,
                                  sites_sf = NULL) {
  dem_crs <- sf::st_crs(terra::crs(dem_full))
  bar_proj <- sf::st_transform(bar_sf, dem_crs)
  cur_res <- mean(terra::res(dem_full))
  if (res_m > 0) {
    fact <- max(1, round(res_m / cur_res))
    dem_plot <- if (fact > 1) terra::aggregate(dem_full, fact = fact, fun = mean, na.rm = TRUE) else dem_full
  } else {
    dem_plot <- dem_full
  }

  # Ocean/inland masks for full DEM extent
  masks <- build_ocean_and_inland_masks(dem_plot, sea_level = opt$sea_level_m)

  make_hill <- function(r) {
    s <- terra::terrain(r, v = "slope",  unit = "radians")
    a <- terra::terrain(r, v = "aspect", unit = "radians")
    terra::shade(s, a, angle = 40, direction = 90, normalize = TRUE)
  }

  hill <- make_hill(dem_plot)
  hill_df <- as.data.frame(hill, xy = TRUE, na.rm = FALSE); names(hill_df) <- c("x","y","hill")

  ci <- contour_interval
  rng <- suppressWarnings(terra::minmax(dem_plot))
  lvls <- try(seq(from = floor(rng[1]/ci)*ci, to = ceiling(rng[2]/ci)*ci, by = ci), silent = TRUE)
  cont_sf <- NULL
  if (!inherits(lvls, "try-error") && length(lvls) > 1) {
    ct <- try(terra::as.contour(dem_plot, levels = lvls), silent = TRUE)
    if (!inherits(ct, "try-error")) cont_sf <- try(sf::st_as_sf(ct), silent = TRUE)
  }

  ocean_layer  <- if (!is.null(masks$ocean))  ggplot2::geom_sf(data = masks$ocean,  inherit.aes = FALSE, fill = water_col, color = NA) else NULL
  inland_layer <- if (!is.null(masks$inland)) ggplot2::geom_sf(data = masks$inland, inherit.aes = FALSE, fill = ggplot2::alpha(water_col, 0.12), color = NA) else NULL
  osm_layer    <- if (!is.null(osm_water))    ggplot2::geom_sf(data = osm_water,    inherit.aes = FALSE, fill = water_col, color = NA) else NULL

  layer <- match.arg(layer)
  if (layer == "hillshade") {
    p <- ggplot2::ggplot() +
      ggplot2::geom_raster(data = hill_df, ggplot2::aes_string(x = "x", y = "y", fill = "hill")) +
      ggplot2::scale_fill_gradient(low = "#696969", high = "#DCDCDC", guide = "none") +
      { if (!is.null(cont_sf) && inherits(cont_sf, "sf")) ggplot2::geom_sf(data = cont_sf, ggplot2::aes_string(color = "level"), linewidth = 0.2) else NULL } +
      { if (!is.null(cont_sf) && inherits(cont_sf, "sf")) ggplot2::scale_color_gradient(low = "#6D597A", high = "#B56576", guide = "none") else NULL } +
      ggplot2::geom_sf(data = bar_proj, fill = ggplot2::alpha("red", overlay_alpha), color = if (overlay_outline) "black" else NA, linewidth = 0.6) +
      { if (requireNamespace("ggnewscale", quietly = TRUE)) ggnewscale::new_scale_fill() else NULL } +
  inland_layer + ocean_layer + osm_layer +
      ggplot2::coord_sf(expand = FALSE) + ggplot2::theme_void()
  } else if (layer == "slope") {
    slope <- terra::terrain(dem_plot, v = "slope", unit = "degrees")
    s_df <- as.data.frame(slope, xy = TRUE, na.rm = FALSE); names(s_df) <- c("x","y","slope")
    p <- ggplot2::ggplot() +
      ggplot2::geom_raster(data = s_df, ggplot2::aes_string(x = "x", y = "y", fill = "slope")) +
      ggplot2::scale_fill_gradient(low = "black", high = "white", na.value = NA,
                                   guide = ggplot2::guide_colorbar(title = "Slope (°)")) +
      ggplot2::geom_sf(data = bar_proj, fill = ggplot2::alpha("red", overlay_alpha), color = if (overlay_outline) "black" else NA, linewidth = 0.6) +
      { if (requireNamespace("ggnewscale", quietly = TRUE)) ggnewscale::new_scale_fill() else NULL } +
  inland_layer + ocean_layer + osm_layer +
      ggplot2::coord_sf(expand = FALSE) + ggplot2::theme_void()
  } else if (layer == "aspect") {
    aspect <- terra::terrain(dem_plot, v = "aspect", unit = "degrees")
    a_df <- as.data.frame(aspect, xy = TRUE, na.rm = FALSE); names(a_df) <- c("x","y","aspect")
    p <- ggplot2::ggplot() +
      ggplot2::geom_raster(data = a_df, ggplot2::aes_string(x = "x", y = "y", fill = "aspect")) +
      ggplot2::scale_fill_gradient(low = "black", high = "white", limits = c(0,360), na.value = NA,
                                   guide = ggplot2::guide_colorbar(title = "Aspect (°)")) +
      ggplot2::geom_sf(data = bar_proj, fill = ggplot2::alpha("red", overlay_alpha), color = if (overlay_outline) "black" else NA, linewidth = 0.6) +
      { if (requireNamespace("ggnewscale", quietly = TRUE)) ggnewscale::new_scale_fill() else NULL } +
  inland_layer + ocean_layer + osm_layer +
      ggplot2::coord_sf(expand = FALSE) + ggplot2::theme_void()
  } else if (layer == "roughness") {
    rough <- terra::terrain(dem_plot, v = "roughness")
    r_df <- as.data.frame(rough, xy = TRUE, na.rm = FALSE); names(r_df) <- c("x","y","rough")
    p <- ggplot2::ggplot() +
      ggplot2::geom_raster(data = r_df, ggplot2::aes_string(x = "x", y = "y", fill = "rough")) +
      ggplot2::scale_fill_gradient(low = "black", high = "white", na.value = NA,
                                   guide = ggplot2::guide_colorbar(title = "Roughness")) +
      ggplot2::geom_sf(data = bar_proj, fill = ggplot2::alpha("red", overlay_alpha), color = if (overlay_outline) "black" else NA, linewidth = 0.6) +
      { if (requireNamespace("ggnewscale", quietly = TRUE)) ggnewscale::new_scale_fill() else NULL } +
  inland_layer + ocean_layer + osm_layer +
      ggplot2::coord_sf(expand = FALSE) + ggplot2::theme_void()
  }
  return(p)
}

# (B) Full DEM coverage layers with rectangle overlay
plot_full_layers <- function(dem_full, bar_sf, res_m = 0, contour_interval = 50,
                             overlay_alpha = 0.35, overlay_outline = FALSE,
                             osm_water = NULL,
                             sites_sf = NULL) {
  p1 <- build_full_layer_plot(dem_full, bar_sf, layer = "hillshade", res_m = res_m, contour_interval = contour_interval,
                              overlay_alpha = overlay_alpha, overlay_outline = overlay_outline, osm_water = osm_water)
  ggplot2::ggsave(file.path(plot_dir, "dem_full_hillshade.png"), p1, width = 10, height = 10, dpi = 300, bg = "white")

  p2 <- build_full_layer_plot(dem_full, bar_sf, layer = "slope", res_m = res_m, contour_interval = contour_interval,
                              overlay_alpha = overlay_alpha, overlay_outline = overlay_outline, osm_water = osm_water)
  ggplot2::ggsave(file.path(plot_dir, "dem_full_slope.png"), p2, width = 10, height = 10, dpi = 300, bg = "white")

  p3 <- build_full_layer_plot(dem_full, bar_sf, layer = "aspect", res_m = res_m, contour_interval = contour_interval,
                              overlay_alpha = overlay_alpha, overlay_outline = overlay_outline, osm_water = osm_water)
  ggplot2::ggsave(file.path(plot_dir, "dem_full_aspect.png"), p3, width = 10, height = 10, dpi = 300, bg = "white")

  p4 <- build_full_layer_plot(dem_full, bar_sf, layer = "roughness", res_m = res_m, contour_interval = contour_interval,
                              overlay_alpha = overlay_alpha, overlay_outline = overlay_outline, osm_water = osm_water)
  ggplot2::ggsave(file.path(plot_dir, "dem_full_roughness.png"), p4, width = 10, height = 10, dpi = 300, bg = "white")
}

# ------------------------- 3D (rayshader) -------------------------
render_transect_3d <- function(dem_full, bar_sf,
                               out_png = file.path(plot_dir, "ncr_transect_3d.png"),
                               zscale = zscale_3d, overlay_alpha = 0.35,
                               osm_water = NULL,
                               sites_sf = NULL) {

  dem_crs <- sf::st_crs(terra::crs(dem_full))
  bar_proj <- sf::st_transform(bar_sf, dem_crs)
  bar_vect <- terra::vect(sf::st_buffer(bar_proj, 0))

  dem_crop <- terra::crop(dem_full, bar_vect)
  dem_crop <- terra::mask(dem_crop, bar_vect)

  nrow_est <- terra::nrow(dem_crop); ncol_est <- terra::ncol(dem_crop)
  maxdim <- opt$max_mat_dim
  fact <- max(1, ceiling(max(nrow_est, ncol_est) / maxdim))
  dem_use <- if (fact > 1) terra::aggregate(dem_crop, fact = fact, fun = mean, na.rm = TRUE) else dem_crop

  # Optionally carve river depth into the DEM before rendering
  dem_carved <- dem_use
  if (!is.null(osm_water) && inherits(osm_water, "sf")) {
    try({
      water_vect <- terra::vect(sf::st_transform(osm_water, sf::st_crs(terra::crs(dem_use))))
      water_ds <- terra::rasterize(water_vect, dem_use, field = 1, background = 0, touches = TRUE)
      dem_carved <- dem_use - (water_ds * opt$river_depth_m)
    }, silent = TRUE)
  }

  # For 3D: remove ocean coloring: don't adjust by sea level, render raw carved DEM
  dem0 <- dem_carved

  r_dem <- raster::raster(dem0)
  mat   <- rayshader::raster_to_matrix(r_dem)
  amb   <- rayshader::ambient_shade(mat, zscale = zscale)
  ray   <- rayshader::ray_shade(mat, zscale = zscale, lambert = TRUE)
  img   <- rayshader::sphere_shade(
    mat, texture = rayshader::create_texture(
      "#6D597A", "#09274b", "#B56576", "#E56B6F", "#EAAC8B"
    ), sunangle = 45
  ) |>
    rayshader::add_shadow(ray, max_darken = 0.5) |>
    rayshader::add_shadow(amb, max_darken = 0.3)

  ok_overlay <- FALSE
  # Helper to blend an alpha mask with a solid color into the img
  blend_mask <- function(a, col_hex) {
    if (is.null(a)) return(FALSE)
    # Ensure size matches image
    if (!all(dim(a) == dim(img)[1:2])) {
      a <- try(rayshader::resize_matrix(a, width = dim(img)[2], height = dim(img)[1]), silent = TRUE)
      if (inherits(a, "try-error")) return(FALSE)
    }
    a[!is.finite(a)] <- 0
    rgb <- as.numeric(grDevices::col2rgb(col_hex))/255
    for (k in 1:3) {
      ch <- img[,,k]
      ch <- (1 - a) * ch + a * rgb[k]
      img[,,k] <- pmin(pmax(ch, 0), 1)
    }
    TRUE
  }
  try({
    mask_ds <- terra::rasterize(bar_vect, dem_use, field = 1, background = 0, touches = TRUE)
    mask_mat <- rayshader::raster_to_matrix(raster::raster(mask_ds))
    a <- overlay_alpha * pmin(pmax(mask_mat, 0), 1)
    ok_overlay <- blend_mask(a, "#FF0000")
  }, silent = TRUE)

  # Skip OSM water drape in 3D to avoid colored ocean

  # Skip site overlays in 3D

  if (rgl::rgl.cur() == 0) rgl::open3d(useNULL = TRUE)
  # No water plane in 3D
  rayshader::plot_3d(heightmap = mat, hillshade = img, zscale = zscale,
                     fov = 0, theta = opt$theta_3d, phi = opt$phi_3d,
                     windowsize = c(opt$w3d, opt$h3d),
                     zoom = if (is.finite(opt$zoom_3d) && opt$zoom_3d > 0) opt$zoom_3d else 0.9,
                     background = opt$bg_color,
                     water = FALSE)
  try(rayshader::render_scalebar(linetype = 0), silent = TRUE)
  try(rayshader::render_ground(material = rayrender::diffuse(color = opt$bg_color),
                               ground_plane = TRUE, shadow = TRUE), silent = TRUE)
  try(rayshader::render_base(heightmap = mat, zscale = zscale, baseheight = min(mat, na.rm = TRUE) - 30,
                             material = rayrender::diffuse(color = "#2b2b2b"), sunangle = 45), silent = TRUE)
  try(rayshader::render_background(color = opt$bg_color), silent = TRUE)

  if (isTRUE(opt$hq_3d)) {
    rayshader::render_highquality(filename = out_png, samples = opt$hq_samples,
                                  clamp_value = 10, parallel = TRUE,
                                  width = opt$w3d, height = opt$h3d)
  } else {
    rayshader::render_snapshot(filename = out_png)
  }
  rgl::close3d()
  message("Wrote: ", out_png, if (!ok_overlay) " (overlay skipped — version compatibility)")
  mem_cleanup()
}

# ------------------------- Elevation profile -------------------------
elev_profile <- function(dem_spatraster, line_sf, spacing_m = 30,
                         out_png = file.path(plot_dir,"ncr_transect_profile.png"),
                         out_csv = file.path(data_dir,"ncr_transect_profile.csv")) {
  len <- as.numeric(sf::st_length(line_sf))
  n   <- max(2, ceiling(len / spacing_m))
  pts <- sf::st_line_sample(line_sf, n = n) |> sf::st_cast("POINT")
  xy  <- sf::st_coordinates(pts)
  seg <- sqrt(diff(xy[,1])^2 + diff(xy[,2])^2)
  dkm <- c(0, cumsum(seg))/1000

  res  <- terra::extract(dem_spatraster, xy, method = "bilinear")
  if (ncol(res) > 1 && names(res)[1] == "ID") {
    vals <- as.numeric(res[[2]])
  } else {
    vals <- as.numeric(res[[1]])
  }

  ok <- is.finite(vals)
  if (sum(ok) <= 1) fail("No finite elevation values extracted.")
  prof <- data.frame(distance_km = dkm[ok], elevation_m = vals[ok])

  p <- ggplot2::ggplot(prof, ggplot2::aes_string(x = "distance_km", y = "elevation_m")) +
    ggplot2::geom_area(fill = "#6aa1c6", alpha = 0.5) +
    ggplot2::geom_line(color = "#3e6d8c", linewidth = 0.9) +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = "TARGET_REGION Elevation Transect", x = "Distance (km)", y = "Elevation (m)")
  ggplot2::ggsave(out_png, p, width = 10, height = 4, dpi = 180, bg = "white")
  readr::write_csv(prof, out_csv)
  message("Wrote: ", out_png)
  message("Wrote: ", out_csv)
  invisible(prof)
}

build_composite_plot <- function(dem_full, bar_sf,
                                 res_m = 0, slope_max = 40,
                                 rough_q = c(0.05, 0.95), shade_alpha = 0.35,
                                 osm_water = NULL,
                                 sites_sf = NULL) {

  dem_crs  <- sf::st_crs(terra::crs(dem_full))
  bar_proj <- sf::st_transform(bar_sf, dem_crs)

  # Downsample if requested
  cur_res <- mean(terra::res(dem_full))
  r <- if (res_m > 0) {
    fact <- max(1, round(res_m / cur_res))
    if (fact > 1) terra::aggregate(dem_full, fact = fact, fun = mean, na.rm = TRUE) else dem_full
  } else {
    dem_full
  }

  # Layers
  aspect_deg <- terra::terrain(r, v = "aspect", unit = "degrees")
  slope_deg  <- terra::terrain(r, v = "slope",  unit = "degrees")
  rough      <- terra::terrain(r, v = "roughness")

  # Hillshade for relief (radians)
  slope_rad  <- terra::terrain(r, v = "slope",  unit = "radians")
  aspect_rad <- terra::terrain(r, v = "aspect", unit = "radians")
  hill       <- terra::shade(slope_rad, aspect_rad, angle = 40, direction = 270, normalize = TRUE)

  # ---- HSV components, computed cellwise via terra::app (avoids pmin/pmax on SpatRaster) ----
  h <- terra::app(aspect_deg, function(z) (z / 360) %% 1)

  s <- terra::app(slope_deg, function(z) {
    z <- z / slope_max
    z[z < 0] <- 0
    z[z > 1] <- 1
    z
  })

  # Robust stretch for roughness -> Value (guard against all-NA or zero-range)
  rvals <- terra::values(rough)
  if (!any(is.finite(rvals))) {
    v <- terra::app(rough, function(z) z*0)  # all NA -> value 0
  } else {
    rq <- stats::quantile(rvals[is.finite(rvals)], probs = rough_q, na.rm = TRUE, names = FALSE)
    if (any(!is.finite(rq)) || length(rq) < 2 || isTRUE(all.equal(rq[1], rq[2]))) {
      # fallback to min/max over finite values
      rng_min <- suppressWarnings(min(rvals[is.finite(rvals)]))
      rng_max <- suppressWarnings(max(rvals[is.finite(rvals)]))
      if (!is.finite(rng_min) || !is.finite(rng_max) || rng_min == rng_max) {
        v <- terra::app(rough, function(z) z*0)
      } else {
        v <- terra::app(rough, function(z) {
          z[z < rng_min] <- rng_min
          z[z > rng_max] <- rng_max
          (z - rng_min) / max(1e-9, rng_max - rng_min)
        })
      }
    } else {
      rng <- max(1e-9, rq[2] - rq[1])
      v <- terra::app(rough, function(z) {
        z[z < rq[1]] <- rq[1]
        z[z > rq[2]] <- rq[2]
        (z - rq[1]) / rng
      })
    }
  }
  # -------------------------------------------------------------------------------------------

  # To data frames
  hv_df   <- as.data.frame(h,    xy = TRUE, na.rm = FALSE); names(hv_df)    <- c("x","y","h")
  s_df    <- as.data.frame(s,    xy = TRUE, na.rm = FALSE); names(s_df)     <- c("x","y","s")
  v_df    <- as.data.frame(v,    xy = TRUE, na.rm = FALSE); names(v_df)     <- c("x","y","v")
  hill_df <- as.data.frame(hill, xy = TRUE, na.rm = FALSE); names(hill_df)  <- c("x","y","hill")
  masks <- build_ocean_and_inland_masks(r, sea_level = opt$sea_level_m)

  df <- Reduce(function(a,b) merge(a,b, by=c("x","y"), all=TRUE), list(hv_df, s_df, v_df))
  # Clamp and handle non-finite before hsv()
  ok <- is.finite(df$h) & is.finite(df$s) & is.finite(df$v)
  hh <- df$h; ss <- df$s; vv <- df$v
  hh[!ok] <- 0; ss[!ok] <- 0; vv[!ok] <- 0
  hh <- pmin(pmax(hh, 0), 1)
  ss <- pmin(pmax(ss, 0), 1)
  vv <- pmin(pmax(vv, 0), 1)
  df$col <- grDevices::hsv(h = hh, s = ss, v = vv)
  df$col[!ok] <- NA_character_

  ocean_layer  <- if (!is.null(masks$ocean))  ggplot2::geom_sf(data = masks$ocean,  inherit.aes = FALSE, fill = water_col, color = NA) else NULL
  inland_layer <- if (!is.null(masks$inland)) ggplot2::geom_sf(data = masks$inland, inherit.aes = FALSE, fill = ggplot2::alpha(water_col, 0.12), color = NA) else NULL
  osm_layer    <- if (!is.null(osm_water))    ggplot2::geom_sf(data = osm_water,    inherit.aes = FALSE, fill = water_col, color = NA) else NULL
  p <- ggplot2::ggplot() +
    ggplot2::geom_raster(data = df, ggplot2::aes_string(x = "x", y = "y", fill = "col")) +
    ggplot2::scale_fill_identity(guide = "none") +
    ggplot2::geom_raster(data = hill_df, ggplot2::aes_string(x = "x", y = "y", alpha = "hill"), fill = "black") +
    ggplot2::scale_alpha(range = c(0, shade_alpha), guide = "none") +
    ggplot2::geom_sf(data = bar_proj, fill = ggplot2::alpha("white", 0.10), color = "black", linewidth = 0.5) +
  { if (requireNamespace("ggnewscale", quietly = TRUE)) ggnewscale::new_scale_fill() else NULL } +
  inland_layer + ocean_layer + osm_layer +
  ggplot2::coord_sf(expand = FALSE) +
  ggplot2::theme_void()

  return(p)
}

# --- ONE-MAP COMPOSITE: aspect (H), slope (S), roughness (V) + hillshade + transect box ---
plot_composite_all <- function(dem_full, bar_sf,
                               out_png = file.path(plot_dir, "dem_full_composite.png"),
                               res_m = 0, slope_max = 40,
                               rough_q = c(0.05, 0.95), shade_alpha = 0.35,
                               osm_water = NULL,
                               sites_sf = NULL) {
  p <- build_composite_plot(dem_full, bar_sf, res_m = res_m, slope_max = slope_max,
                            rough_q = rough_q, shade_alpha = shade_alpha,
                            osm_water = osm_water)
  ggplot2::ggsave(out_png, p, width = 10, height = 10, dpi = 300, bg = "white")
  message("Wrote: ", out_png)
  mem_cleanup()
}

# ========================== MAIN ==========================

message("-- TARGET_REGION elevation + full DEM layers + 3D (finalized) --")

(file.exists(opt$dem_input) || dir.exists(opt$dem_input)) || fail("DEM file/folder missing: ", opt$dem_input)
file.exists(adm1_shp) || fail("Missing ADM1 shapefile: ", adm1_shp)
file.exists(sites_csv) || fail("Missing sites table: ", sites_csv)

mem_config()

sites_sf <- read_sites(sites_csv, to_crs = target_crs)
dem_path <- pick_dem(opt$dem_input)
message("Using DEM: ", dem_path)

dem_full  <- prep_dem_full(dem_path, to_crs = target_crs, res_m = 30)
ncr_union <- read_ncr(adm1_shp, to_crs = target_crs)

# Optional OSM water overlay
osm_water_full <- NULL
osm_water_ncr  <- NULL
if (isTRUE(opt$use_osm_water)) {
  message("Reading OSM water features (full extent; this may take a moment)...")
  dem_ext <- dem_extent_polygon(dem_full)
  osm_water_full <- try(read_osm_water(opt$osm_pbf, dem_ext, to_crs = target_crs, river_width_m = opt$river_width_m, buffer_m = opt$osm_bbox_buffer_km * 1000), silent = TRUE)
  if (inherits(osm_water_full, "try-error") || is.null(osm_water_full) || nrow(osm_water_full) == 0) {
    osm_water_full <- NULL
    message("OSM water (full extent) unavailable or empty.")
  } else {
    message("OSM water (full extent) loaded.")
  }

  # TARGET_REGION-clipped OSM for elevation-focused maps
  message("Clipping OSM water to TARGET_REGION extent...")
  dem_crs <- sf::st_crs(terra::crs(dem_full))
  ncr_poly <- sf::st_transform(ncr_union, dem_crs)
  if (!is.null(osm_water_full)) {
    tmp <- try(suppressWarnings(sf::st_intersection(osm_water_full, ncr_poly)), silent = TRUE)
    if (!(inherits(tmp, "try-error") || is.null(tmp) || nrow(tmp) == 0)) {
  osm_water_ncr <- suppressWarnings(sf::st_make_valid(tmp))
    }
  }
}

# Normalize OSM water geometry to polygons for reliable fill rendering
if (!is.null(osm_water_full)) osm_water_full <- ensure_water_polygons(osm_water_full, to_crs = target_crs)
if (!is.null(osm_water_ncr))  osm_water_ncr  <- ensure_water_polygons(osm_water_ncr,  to_crs = target_crs)

tr       <- transect_ne_sw(sites_sf, margin_m = opt$margin_m)
line_sf  <- tr$line
bar_sf   <- tr$bar

sf::st_write(line_sf, file.path(vec_dir, "ncr_transect_line.geojson"), delete_dsn = TRUE, quiet = TRUE)
sf::st_write(bar_sf,  file.path(vec_dir, "ncr_transect_bar.geojson"),  delete_dsn = TRUE, quiet = TRUE)

plot_ncr_elevation(dem_full, ncr_union, out_png = file.path(plot_dir, "ncr_elevation_map.png"), osm_water = osm_water_ncr)
mem_cleanup()

# Rayshaded elevation (TARGET_REGION-clipped)
{
  dem_crs <- sf::st_crs(terra::crs(dem_full))
  ncr_v <- terra::vect(sf::st_transform(ncr_union, dem_crs))
  dem_ncr <- terra::mask(terra::crop(dem_full, ncr_v), ncr_v)
  render_rayshade_2d(dem_ncr, file.path(plot_dir, "ncr_elevation_rayshade.png"), zscale = zscale_2d, osm_water = osm_water_ncr)
  mem_cleanup()
}

plot_full_layers(dem_full, bar_sf,
                 res_m = opt$full_res,
                 contour_interval = opt$contour_interval,
                 overlay_alpha = opt$overlay_alpha,
                 overlay_outline = opt$overlay_outline,
                 osm_water = osm_water_full)

elev_profile(dem_full, line_sf, spacing_m = opt$spacing_m,
             out_png = file.path(plot_dir, "ncr_transect_profile.png"),
             out_csv = file.path(data_dir, "ncr_transect_profile.csv"))

if (!isTRUE(opt$skip_3d)) {
  render_transect_3d(dem_full, bar_sf,
                     out_png = file.path(plot_dir, "ncr_transect_3d.png"),
                     zscale = zscale_3d, overlay_alpha = opt$overlay_alpha,
                     osm_water = osm_water_full)
}

plot_composite_all(
  dem_full, bar_sf,
  out_png = file.path(plot_dir, "dem_full_composite.png"),
  res_m = opt$full_res,      # 0 = native resolution
  slope_max = 40,            # saturation cap for slope->S channel
  rough_q = c(0.05, 0.95),   # robust scaling for V
  shade_alpha = 0.35,
  osm_water = osm_water_full
)
