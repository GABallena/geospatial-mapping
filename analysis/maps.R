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

# =========================================================================
# MANILA RIVER SYSTEMS VISUALIZATION - ENHANCED VERSION
# =========================================================================
# Current Date and Time (UTC): 2025-06-15 08:07:21
# User: <github_user>
# =========================================================================

# LOAD DATA AND LIBRARIES

# Load required libraries
library(sf)
library(tidyverse)
library(osmextract)
library(ggspatial)
library(cowplot)
library(scales)
library(grid)
library(ragg)

# ---- Config ----
SHAPEFILE_PATH <- Sys.getenv("SHAPEFILE_PATH", "data/shapefiles/region.shp")
POINTS_CSV <- Sys.getenv("POINTS_CSV", "data/points/points.csv")
OUT_DIR <- Sys.getenv("OUT_DIR", "results/figures/maps")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)


# Set working directory

# CONFIGURATION
config <- list(
  WORK_DIR = ".",
  OUTPUT_DIR = "output",
  BOUNDARY_ADM1 = "National Capital Region", # TARGET_REGION code is PH13
  CRS_TARGET = 4326, # WGS84
  RIVER_SYSTEMS = c("Pasig", "Marikina", "San Juan", "Parañaque", "Las Piñas", "Tullahan"),
  UTM_PROJ = 32651,  # UTM Zone 51N for TARGET_COUNTRY
  # Generation flags
  # Removed non-map ARG figures (sankey/heatmap/composition) per request
  GENERATE_ARG_FLOW_SPAGHETTI = FALSE,      # legacy left-side flow
  GENERATE_ARG_FLOW_DENDRO = FALSE,         # dendro/bundle variant
  GENERATE_ARG_FLOW_CLEAN = TRUE,           # keep the clean map
  GENERATE_ARG_FLOW_NOARROWS = TRUE,        # clean variant without flow lines
  # Flow map tunables
  FLOW_LEFT_EXPAND = 0.38,                  # left expansion as fraction of bbox width
  FLOW_JITTER_REL = 0.02,                   # jitter radius as fraction of bbox width (in meters)
  BUBBLE_SIZE_MODE = "absolute"            # "absolute" or "relative"
)

# Create output directory
dir.create(file.path(config$WORK_DIR, config$OUTPUT_DIR), showWarnings = FALSE, recursive = TRUE)
output_path <- file.path(config$WORK_DIR, config$OUTPUT_DIR)

# Publication configuration
publication_config <- list(
  width = 12,
  height = 9,
  units = "in",
  dpi = 300,
  compression = "lzw"
)

# DATA LOADING

# 1. Load administrative boundaries
adm4_file <- "phl_adm_psa_namria_20231106_shp/phl_admbnda_adm4_psa_namria_20231106.shp"
if(file.exists(adm4_file)) {
  adm4_shp <- st_read(adm4_file, quiet = TRUE)
} else {
  stop("Administrative boundaries file not found: ", adm4_file)
}

# 2. Load waterways from OSM PBF file
osm_file <- "TARGET_COUNTRY-latest.osm.pbf"
if (!file.exists(osm_file)) {
  stop("OSM PBF file not found: ", osm_file)
}

# Extract waterways from the OSM PBF file
waterways_data <- osmextract::oe_read(
  osm_file,
  layer = "lines",
  quiet = TRUE,
  query = "SELECT * FROM lines WHERE waterway IN ('river', 'stream', 'canal')"
)

# Transform to the same CRS
waterways_data <- st_transform(waterways_data, st_crs(adm4_shp))

# 3. Load sampling points
sampling_points <- read_tsv("PROJECT DATA MASTERLIST - PROJECT Y1 DATA.tsv") %>%
  filter(!is.na(LONGITUDE) & !is.na(LATITUDE)) %>%
  st_as_sf(coords = c("LONGITUDE", "LATITUDE"), crs = 4326) %>%
  st_transform(st_crs(adm4_shp))

# DATA PROCESSING

# Enhanced river styling function - FIXED to handle missing 'width' column
style_rivers <- function(rivers_sf) {
  rivers_sf %>%
    mutate(
      river_system = case_when(
        grepl("Pasig", name, ignore.case = TRUE) ~ "Pasig",
        grepl("Marikina", name, ignore.case = TRUE) ~ "Marikina",
        grepl("San Juan", name, ignore.case = TRUE) ~ "San Juan",
        grepl("Parañaque|Paranaque", name, ignore.case = TRUE) ~ "Parañaque",
        grepl("Las Piñas|Las Pinas", name, ignore.case = TRUE) ~ "Las Piñas",
        grepl("Tullahan", name, ignore.case = TRUE) ~ "Tullahan",
        TRUE ~ "Other"
      ),
      # Use waterway type to estimate importance
      importance = case_when(
        waterway == "river" ~ 3,
        waterway == "canal" ~ 2,
        waterway == "stream" ~ 1,
        TRUE ~ 1
      ),
      # Estimate flow based on waterway type only
      estimated_flow = case_when(
        waterway == "river" ~ 2.5,
        waterway == "canal" ~ 1.5,
        waterway == "stream" ~ 0.8,
        TRUE ~ 0.5
      ),
      # Calculate width factor based on river system and importance
      width_factor = case_when(
        river_system == "Pasig" ~ 3 + importance * 0.5,
        river_system == "Marikina" ~ 2.5 + importance * 0.4,
        river_system == "San Juan" ~ 2 + importance * 0.3,
        river_system == "Tullahan" ~ 2 + importance * 0.3,
        river_system == "Parañaque" ~ 1.5 + importance * 0.2,
        river_system == "Las Piñas" ~ 1.5 + importance * 0.2,
        TRUE ~ 0.5 + importance * 0.1
      )
    )
}

# Improved smart river labeling function - using manual placement for better results
create_smart_river_labels <- function(rivers_data, config) {
  tryCatch({
    # Define manual label positions for major river systems
    # Based on typical locations of these rivers in TARGET_REGION
    manual_positions <- tribble(
      ~river_system, ~lon, ~lat,
      "Pasig", 121.05, 14.58,
      "Marikina", 121.09, 14.63,
      "San Juan", 121.03, 14.60,
      "Tullahan", 120.98, 14.67,
      "Parañaque", 121.01, 14.52,
      "Las Piñas", 120.98, 14.48
    )
    
    # Convert to sf object
    manual_labels <- manual_positions %>%
      st_as_sf(coords = c("lon", "lat"), crs = 4326)
    
    # Get actual river systems present in the data
    present_rivers <- unique(rivers_data$river_system[rivers_data$river_system != "Other"])
    
    # Filter manual labels to only those river systems that are present
    filtered_labels <- manual_labels %>%
      filter(river_system %in% present_rivers)
    
    # If we're missing any river systems, try to generate them
    missing_rivers <- setdiff(present_rivers, filtered_labels$river_system)
    
    if (length(missing_rivers) > 0) {
      # For any missing rivers, compute centroids of their geometries
      message("Computing centroids for rivers: ", paste(missing_rivers, collapse = ", "))
      
      # Project to UTM for better centroid calculation
      utm_crs <- st_crs(config$UTM_PROJ)
      rivers_utm <- st_transform(rivers_data, utm_crs)
      
      # Calculate centroids in UTM
      missing_centroids <- rivers_utm %>%
        filter(river_system %in% missing_rivers) %>%
        group_by(river_system) %>%
        summarize(geometry = st_union(geometry)) %>%
        st_centroid() %>%
        # Transform back to WGS84
        st_transform(4326)
      
      # Combine with manual labels
      all_labels <- bind_rows(filtered_labels, missing_centroids)
    } else {
      all_labels <- filtered_labels
    }
    
    return(all_labels)
  }, error = function(e) {
    warning(paste("Error in creating smart labels:", e$message))
    # Fallback to simple method with no fancy operations
    sf_use_s2(FALSE) # Temporarily disable s2 to avoid issues
    centroids <- rivers_data %>% 
      filter(river_system != "Other") %>% 
      group_by(river_system) %>% 
      summarize(geometry = st_combine(geometry), .groups = "drop") %>%
      st_centroid()
    sf_use_s2(TRUE) # Re-enable s2
    return(centroids)
  })
}

# Process data function - sampling points for main map, TARGET_REGION only for inset
process_data <- function(adm4_shp, waterways_data, sampling_points, config) {
  # Filter for TARGET_REGION
  ncr_adm4_shp <- adm4_shp %>% 
    filter(ADM1_EN == config$BOUNDARY_ADM1 | ADM1_PCODE == "PH13")
  
  if (nrow(ncr_adm4_shp) == 0) {
    stop(sprintf("No data found for region: %s", config$BOUNDARY_ADM1))
  }
  
  # Create a buffer around TARGET_REGION to include nearby rivers
  ncr_buffer <- st_buffer(st_union(ncr_adm4_shp), dist = 0.05)
  
  # Filter rivers to those in or near TARGET_REGION
  rivers_sf <- st_intersection(waterways_data, ncr_buffer)
  
  # Apply enhanced river styling
  rivers_styled <- style_rivers(rivers_sf)
  
  # Create smart river labels with manual positioning
  river_labels <- create_smart_river_labels(rivers_styled, config)
  
  # Use ALL sampling points - don't filter them
  all_points <- sampling_points
  
  # Get TARGET_REGION bounding box
  ncr_bbox <- st_bbox(ncr_adm4_shp)
  
  # Create a bounding box based ONLY on sampling points (for main map)
  if (nrow(all_points) > 0) {
    # Get bbox of all points
    points_bbox <- st_bbox(all_points)
    
    # Use points bbox directly with small padding
    map_bbox <- points_bbox
    map_bbox["xmin"] <- points_bbox["xmin"] - 0.02
    map_bbox["xmax"] <- points_bbox["xmax"] + 0.02
    map_bbox["ymin"] <- points_bbox["ymin"] - 0.02
    map_bbox["ymax"] <- points_bbox["ymax"] + 0.02
  } else {
    map_bbox <- ncr_bbox
  }
  
  # Create context box for inset map - TARGET_REGION only with small buffer
  context_bbox <- ncr_bbox
  context_bbox["xmin"] <- ncr_bbox["xmin"] - 0.03
  context_bbox["xmax"] <- ncr_bbox["xmax"] + 0.03
  context_bbox["ymin"] <- ncr_bbox["ymin"] - 0.03
  context_bbox["ymax"] <- ncr_bbox["ymax"] + 0.03
  
  list(
    ncr_shp = ncr_adm4_shp,
    points = all_points,  # Use ALL points
    rivers = rivers_styled,
    river_labels = river_labels,
    bbox = map_bbox,
    context_bbox = context_bbox
  )
}

# Process the data
processed_data <- process_data(adm4_shp, waterways_data, sampling_points, config)

# Run garbage collection before creating the map
gc(reset = TRUE)
# Calculate river statistics for potential use
river_stats <- processed_data$rivers %>%
  st_set_geometry(NULL) %>%
  group_by(river_system) %>%
  summarize(
    count = n(),
    avg_width_factor = mean(width_factor),
    avg_importance = mean(importance),
    avg_estimated_flow = mean(estimated_flow)
  )

# VISUALIZATION

# Define color palettes with more distinct river colors
river_palette <- c(
  "Pasig" = "#0868ac",      # Darker blue
  "Marikina" = "#0868ac",   # Medium-dark blue
  "San Juan" = "#0868ac",   # Medium blue
  "Tullahan" = "#0868ac",   # Teal-blue
  "Parañaque" = "#0868ac",  # Light blue-green
  "Las Piñas" = "#0868ac",  # Very light blue-green
  "Other" = "#7bccc4"       # Almost white blue-green
)

background_palette <- c(
  "#f5f5f5", "#e0e0e0", "#d0d0d0",
  "#c0c0c0", "#a0a0a0", "#808080", "#606060"
)

highlight_color <- "#e31a1c"

# Simple theme function using default system fonts
theme_cartographic_masterpiece <- function(base_size = 11) {
  # Use system fonts that are guaranteed to be available
  base_family <- "sans"
  title_family <- "serif" 
  body_family <- "sans"
  
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      text = element_text(family = base_family, color = "#333333"),
      axis.line = element_blank(),
      axis.ticks = element_blank(),
      panel.border = element_blank(),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      
      plot.title = element_text(family = title_family, size = rel(1.6), face = "bold", hjust = 0, 
                                margin = margin(b = 15), lineheight = 1.1),
      plot.subtitle = element_text(family = body_family, size = rel(1.1), color = "#444444", hjust = 0, 
                                   margin = margin(b = 25), lineheight = 1.2),
      plot.caption = element_text(family = body_family, size = rel(0.8), color = "#555555", hjust = 0, 
                                  margin = margin(t = 30), lineheight = 1.3),
      
      legend.title = element_text(family = base_family, size = rel(1), face = "bold"),
      legend.text = element_text(family = base_family, size = rel(0.9)),
      legend.key.size = unit(6, "mm"),
      legend.background = element_rect(fill = alpha("white", 0.85), color = NA),
      legend.margin = margin(10, 10, 10, 10),
      
  panel.grid.major = element_line(color = alpha("#222222", 0.07), linewidth = 0.2, linetype = "dotted"),
      panel.grid.minor = element_blank(),
      panel.background = element_rect(fill = alpha(background_palette[1], 0.4), color = NA),
      plot.background = element_rect(fill = alpha(background_palette[2], 0.2), color = NA),
      
      plot.margin = margin(20, 20, 20, 20),
      axis.text = element_text(size = rel(0.85), family = body_family, color = "#555555"),
      axis.title = element_text(size = rel(1), family = base_family)
    )
}

# Run garbage collection before creating the map
gc(reset = TRUE)

# Enhanced masterpiece map - focusing on sampling points extent
p_main <- ggplot() +
  # Create sophisticated background with subtle topography
  geom_sf(data = processed_data$ncr_shp, fill = alpha(background_palette[3], 0.6), color = NA) +
  
  # Simplified texture overlay
  geom_sf(data = processed_data$ncr_shp, fill = NA, 
          color = alpha(background_palette[5], 0.3), size = 0.5) +
  
  # Base waterways layer - variable thickness based on importance
  geom_sf(data = processed_data$rivers,
          aes(color = river_system, size = width_factor*0.8), 
          alpha = 0.7) +
  
  # Middle waterways layer
  geom_sf(data = processed_data$rivers,
          aes(color = river_system, size = width_factor*0.6),
          alpha = 0.85) +
  
  # Top waterways layer - for major rivers only
  geom_sf(data = processed_data$rivers %>% filter(river_system != "Other" & importance >= 2),
          aes(color = river_system, size = width_factor*0.4),
          alpha = 0.95) +
  
  # River system labels with manual positioning - only if they fall within the view
  geom_sf_text(data = processed_data$river_labels,
               aes(label = toupper(river_system), color = river_system),
               fontface = "bold", size = 3.5, family = "sans",
               alpha = 0.95) +
  
  # Enhanced shadow for labels
  geom_sf_text(data = processed_data$river_labels,
               aes(label = toupper(river_system)),
               color = "white", fontface = "bold", size = 3.5, 
               family = "sans", alpha = 0.2,
               nudge_x = 0.002, nudge_y = 0.002) +
  
  
  # Sophisticated color scales
  scale_color_manual(name = "River System", values = river_palette) +
  scale_size_identity() +
  
  # Artistic north arrow and scale bar
  annotation_north_arrow(
    location = "tr", 
    style = north_arrow_fancy_orienteering(
      text_col = "#333333", 
      fill = c(alpha("white", 0.8), alpha(background_palette[7], 0.5)),
      line_col = alpha("#333333", 0.6)
    ),
    height = unit(2, "cm"), width = unit(2, "cm"),
    pad_x = unit(0.5, "cm"), pad_y = unit(0.5, "cm")
  ) +
  
  # Add scale bar
  annotation_scale(
    location = "bl",
    width_hint = 0.25,
    bar_cols = c(alpha("white", 0.6), alpha("#333333", 0.8)),
    text_col = "#333333",
    height = unit(0.3, "cm")
  ) +
  
  # Focus EXACTLY on the sampling points extent
  coord_sf(
    xlim = c(processed_data$bbox["xmin"], processed_data$bbox["xmax"]),
    ylim = c(processed_data$bbox["ymin"], processed_data$bbox["ymax"]),
    expand = FALSE
  ) +
  
  # Add title, subtitle and caption
  labs(
    title = "MANILA SAMPLING SITES",
    subtitle = "Environmental monitoring locations in Manila Bay and National Capital Region river systems",
    caption = paste0(
      "DATA SOURCES: OpenStreetMap Contributors & National Mapping and Resource Information Authority (NAMRIA)"
    ),
    x = "Longitude",
    y = "Latitude"
  ) +
  
  # Apply the masterpiece theme
  theme_cartographic_masterpiece() +
  theme(
  # Move legend to bottom right (use inside positioning to avoid deprecation)
  legend.position.inside = c(0.95, 0.05),
    legend.justification = c(1, 0),   # Anchor point at bottom right of the legend box
    legend.box.background = element_rect(fill = alpha("white", 0.85), color = NA),
    legend.box.margin = margin(8, 8, 8, 8),
    legend.title = element_text(face = "bold", family = "sans", size = 11),
    legend.box.just = "right"
  )

# Inset map - TARGET_REGION only
p_inset <- ggplot() +
  # Stylized background for inset - entire TARGET_REGION
  geom_sf(data = processed_data$ncr_shp, 
          fill = alpha(background_palette[4], 0.7), color = NA) +
  
  # Boundary outline for TARGET_REGION
  geom_sf(data = processed_data$ncr_shp, 
          fill = NA, color = alpha("white", 0.4), size = 0.3) +
  
  # Simplified rivers for inset
  geom_sf(data = processed_data$rivers,
          aes(color = river_system, size = width_factor*0.4), 
          alpha = 0.6) +
  
  # ALL Sampling points in inset
  geom_sf(data = processed_data$points,
          shape = 21, color = "white", fill = alpha(highlight_color, 0.7), 
          size = 2, stroke = 0.4) +
  
  # Highlight the main map area
  geom_rect(
    aes(
      xmin = processed_data$bbox["xmin"], 
      xmax = processed_data$bbox["xmax"],
      ymin = processed_data$bbox["ymin"], 
      ymax = processed_data$bbox["ymax"]
    ),
    fill = NA, color = highlight_color, size = 0.7, linetype = "dashed"
  ) +
  
  # Color scale
  scale_color_manual(values = river_palette) +
  scale_size_identity() +
  
  # Coordinate system for inset - show just TARGET_REGION
  coord_sf(
    xlim = c(processed_data$context_bbox["xmin"], processed_data$context_bbox["xmax"]),
    ylim = c(processed_data$context_bbox["ymin"], processed_data$context_bbox["ymax"]),
    expand = FALSE
  ) +
  
  # Inset theme
  theme_void() +
  theme(
    legend.position = "none",
    plot.background = element_rect(fill = alpha(background_palette[2], 0.4), color = NA),
    panel.background = element_rect(fill = alpha(background_palette[1], 0.1), color = NA)
  )
# Free memory before final composition
gc(reset = TRUE)

# Create masterpiece final composition
final_map <- ggdraw(xlim = c(0, 1), ylim = c(0, 1)) +
  # Sophisticated background gradient
  draw_grob(
    rectGrob(
      gp = gpar(fill = linearGradient(
        c(background_palette[1], background_palette[3]), 
        c(0, 1)
      ))
    )
  ) +
  # Add main map
  draw_plot(p_main, x = 0, y = 0, width = 1, height = 1) +
  # Add inset map
  draw_plot(p_inset, x = 0.7, y = 0.50, width = 0.38, height = 0.38) +
  
  # Artistic connection between maps
  draw_line(
    c(0.61, 0.54), c(0.61 + 0.38, 0.54 + 0.38),
    color = alpha("#444444", 0.6), size = 0.7, linetype = "dotted"
  ) +
  
  # Add decorative corner elements
  draw_label("N", x = 0.98, y = 0.98, 
             fontfamily = "serif", fontface = "bold", 
             color = alpha("#333333", 0.7), size = 14) +
  
  # Add a small credit in the bottom right
  draw_label(
    paste0("Created: ", format(Sys.Date(), "%Y-%m-%d")), 
    x = 0.98, y = 0.02, 
    hjust = 1, vjust = 0,
    fontfamily = "sans", 
    color = alpha("#333333", 0.5), 
    size = 8
  )

# Free memory before saving
gc(reset = TRUE)

# Function to save maps with proper error handling
save_with_ragg <- function(plot, filename, width, height, units = "in", res = 300) {
  tryCatch({
    ragg::agg_png(
      filename,
      width = width, height = height, units = units, res = res,
      background = "white"
    )
    print(plot)
    invisible(dev.off())
    message(paste("Successfully saved:", filename))
    return(TRUE)
  }, error = function(e) {
    message(paste("Error saving", filename, ":", e$message))
    return(FALSE)
  })
}

# Save the full resolution version
save_with_ragg(
  final_map,
  file.path(output_path, "manila_rivers_masterpiece.png"),
  width = publication_config$width, 
  height = publication_config$height,
  units = publication_config$units,
  res = publication_config$dpi
)

# Removed dated copy to keep a single output file

# Save river statistics for future reference
write_csv(river_stats, file.path(output_path, "river_statistics.csv"))


########################################################################
########################################################################

# =========================================================================
# MANILA ARG VISUALIZATION - WITH SAMPLE METADATA INTEGRATION
# =========================================================================
# Current Date and Time (UTC): 2025-06-15 16:26:46
# User: <github_user>
# =========================================================================

# Load additional libraries for ARG visualization
library(tidyr)
library(stringr)
library(ggalluvial)
library(patchwork)
library(viridis)  # For colorblind-friendly palettes
library(RColorBrewer)
has_ggnewscale <- requireNamespace("ggnewscale", quietly = TRUE)

# -------------------------------------------------------------
# 1. Load and process both ARG data and sample metadata
# -------------------------------------------------------------

########################################################################
# Use ARGs-OAP outputs instead of DeepARG
# We'll aggregate per-sample ARG type counts from arg_oap_work/samples,
# merging across any .part_ shards to get sample-level totals.
########################################################################

# Helper to load ARGs-OAP per-sample ARG type counts (merged across shards)
load_args_oap_long <- function(samples_root = file.path(config$WORK_DIR, "arg_oap_work", "samples")) {
  if (!dir.exists(samples_root)) {
    stop("ARGs-OAP samples directory not found: ", samples_root)
  }

  sample_dirs <- list.dirs(samples_root, full.names = TRUE, recursive = FALSE)
  if (length(sample_dirs) == 0) {
    stop("No sample directories found under ", samples_root)
  }

  # Accept both merged sample dirs and shard dirs ending with .part_XXX
  # We'll read unnormalized_count.type.txt and sum across all numeric columns.
  all_entries <- list()
  for (sd in sample_dirs) {
    # If this is a shard, keep for merging by stripping suffix
    sample_code <- basename(sd)
    # Strip shard suffix and sequencing replicate suffix to match metadata SAMPLE CODE
    sample_code <- sub("\\.part_.*$", "", sample_code)
    sample_code <- sub("_S\\d+$", "", sample_code)
    f <- file.path(sd, "unnormalized_count.type.txt")
    if (!file.exists(f)) next
    suppressWarnings({
      dt <- try(readr::read_tsv(f, show_col_types = FALSE), silent = TRUE)
    })
    if (inherits(dt, "try-error") || is.null(dt) || nrow(dt) == 0) next
    # First column is ARG type label; sum numeric columns across the row
    first_col <- names(dt)[1]
    num_cols <- names(dt)[sapply(dt, is.numeric)]
    num_cols <- setdiff(num_cols, first_col)
    if (length(num_cols) == 0) {
      # try to coerce remaining columns (except first) to numeric defensively
      num_cols <- setdiff(names(dt), first_col)
    }
    suppressWarnings({
      row_sum <- rowSums(sapply(dt[num_cols], as.numeric), na.rm = TRUE)
    })
    tib <- tibble(
      sample_code = sample_code,
      antibiotic_class = dt[[first_col]],
      abundance = as.numeric(row_sum)
    )
    all_entries[[length(all_entries) + 1]] <- tib
  }

  if (length(all_entries) == 0) {
    stop("Found no ARGs-OAP type count files (unnormalized_count.type.txt)")
  }

  long_df <- bind_rows(all_entries) %>%
    group_by(sample_code, antibiotic_class) %>%
    summarize(abundance = sum(abundance, na.rm = TRUE), .groups = "drop")

  # Clean class labels a bit
  long_df$antibiotic_class <- stringr::str_trim(long_df$antibiotic_class)
  long_df
}

# Load ARGs-OAP long-format data
processed_args <- load_args_oap_long()

# Read sample metadata
sample_metadata_file <- "PROJECT DATA MASTERLIST - PROJECT Y1 DATA.tsv"
sample_metadata <- read_tsv(sample_metadata_file, show_col_types = FALSE)

# Clean and prepare sample metadata
metadata_clean <- sample_metadata %>%
  # Select relevant columns
  select(`SAMPLE CODE`, `SAMPLE DESCRIPTION`, `SAMPLE TYPE`, LONGITUDE, LATITUDE) %>%
  mutate(`SAMPLE CODE` = sub("_S\\d+$", "", `SAMPLE CODE`)) %>%
  # Create simplified sample type categories for visualization
  mutate(
    sample_type_simple = case_when(
      grepl("untreated", `SAMPLE TYPE`, ignore.case = TRUE) ~ "Untreated",
      grepl("treated", `SAMPLE TYPE`, ignore.case = TRUE) ~ "Treated",
      grepl("river|stream", `SAMPLE TYPE`, ignore.case = TRUE) ~ "River/Stream",
      grepl("bay|sea|ocean", `SAMPLE TYPE`, ignore.case = TRUE) ~ "Marine",
      TRUE ~ "Other"
    )
  )

# processed_args already contains: sample_code, antibiotic_class, abundance

# Merge ARG data with sample metadata
merged_data <- processed_args %>%
  left_join(metadata_clean, by = c("sample_code" = "SAMPLE CODE"))

# Summarize by antibiotic class, sample, and sample type
class_summary <- merged_data %>%
  group_by(antibiotic_class, sample_code, `SAMPLE DESCRIPTION`, sample_type_simple) %>%
  summarize(total_abundance = sum(abundance), .groups = "drop") %>%
  # Filter out very low abundance classes for clarity
  group_by(antibiotic_class) %>%
  mutate(class_total = sum(total_abundance)) %>%
  ungroup() %>%
  filter(class_total > 0) # Remove classes with zero abundance

# Get top 8 antibiotic classes by total abundance
top_classes <- class_summary %>%
  group_by(antibiotic_class) %>%
  summarize(total = sum(total_abundance)) %>%
  arrange(desc(total)) %>%
  head(8) %>%
  pull(antibiotic_class)

# Filter data to top classes
top_class_data <- class_summary %>%
  filter(antibiotic_class %in% top_classes)

# -------------------------------------------------------------
# 2. Create visual style and color palettes
# -------------------------------------------------------------

# Using a blue palette to match your river systems for ARG classes
class_palette <- viridis::mako(8)
names(class_palette) <- top_classes

# Color palette for sample types - using complementary colors to your map
sample_type_palette <- c(
  "Untreated" = "#d62728",  # Red for untreated
  "Treated" = "#2ca02c",    # Green for treated
  "River/Stream" = "#1f77b4", # Blue for river/stream (matching your river color)
  "Marine" = "#17becf",     # Light blue for marine
  "Other" = "#7f7f7f"       # Gray for other
)

 # Removed non-map ARG figures (reverse sankey, heatmap, composition) per request

# =========================================================================
# SPATIAL ARG FLOW VISUALIZATION - BARS ON RIGHT SIDE WITH TOP LABELS
# =========================================================================
# Current Date and Time (UTC): 2025-06-15 18:18:03
# User: <github_user>
# =========================================================================
create_arg_flow_map_spaghetti <- function(sampling_points, processed_args, main_map, original_bbox) {
  # Build processed ARG data from ARGs-OAP loader
  processed_args <- processed_args %>%
    group_by(sample_code, antibiotic_class) %>%
    summarize(total_abundance = sum(abundance, na.rm = TRUE), .groups = "drop")
  
  # 3. Get top 8 antibiotic classes
  top_classes <- processed_args %>%
    group_by(antibiotic_class) %>%
    summarize(total = sum(total_abundance)) %>%
    arrange(desc(total)) %>%
    head(8) %>%
    pull(antibiotic_class)
  
  # 4. Create a simple data frame with sample IDs and coordinates
  sample_coords <- data.frame(
    sample_id = sampling_points$`SAMPLE CODE`,
    stringsAsFactors = FALSE
  )
  
  # Add coordinates
  if (inherits(sampling_points, "sf")) {
    coords <- st_coordinates(sampling_points)
    sample_coords$longitude <- coords[,1]
    sample_coords$latitude <- coords[,2]
  }
  
  # 5. Filter to top classes and merge with coordinates
  spatial_args <- processed_args %>%
    filter(antibiotic_class %in% top_classes) %>%
    # Match with spatial information
    left_join(sample_coords, by = c("sample_code" = "sample_id"))
  
  # 6. Use the ORIGINAL bounding box from the map to prevent truncation
  x_min <- original_bbox["xmin"]
  x_max <- original_bbox["xmax"]
  y_min <- original_bbox["ymin"]
  y_max <- original_bbox["ymax"]
  
  # Calculate width and height for positioning
  width <- x_max - x_min
  height <- y_max - y_min
  
  # 7. Define the class positions on the left side - MUCH FURTHER LEFT
  class_positions <- data.frame(
    antibiotic_class = top_classes,
    # Position much further to the left - 30% of map width instead of 12%
    x_pos = rep(x_min - width*0.30, length(top_classes)),
    y_pos = seq(
      from = y_min + height*0.15,
      to = y_max - height*0.15,
      length.out = length(top_classes)
    )
  )
  
  # 8. Add target positions to the spatial_args data
  flow_data <- spatial_args %>%
    left_join(class_positions, by = "antibiotic_class") %>%
    mutate(scaled_abundance = log10(total_abundance + 1) * 0.0015)
  
  # 9. Define a dark color palette
  arg_color_palette <- c(
    "#1f77b4",  # Dark blue
    "#d62728",  # Dark red
    "#2ca02c",  # Dark green
    "#9467bd",  # Purple
    "#8c564b",  # Brown
    "#e377c2",  # Pink
    "#7f7f7f",  # Gray
    "#17becf"   # Teal
  )
  names(arg_color_palette) <- top_classes
  
  # 10. Start with the original map to preserve all styling
  final_map <- main_map +
    # Just remove legend from the base map
    theme(
      legend.position = "none",
      plot.title = element_blank(),
      plot.subtitle = element_blank()
    ) +
    # Add our ARG flows
    geom_curve(
      data = flow_data,
      aes(
        # Add offsets to the original coordinates:
        x = longitude + width*0.01,  # Shift right by 1% of map width
        y = latitude + height*0.01,   # Shift up by 1% of map height
        xend = x_pos, 
        yend = y_pos,
        size = scaled_abundance,
        color = antibiotic_class,
        alpha = scaled_abundance
      ),
      curvature = 0.3,
      angle = 90
    ) +
    # Add ARG class labels - positioned further left
    geom_text(
      data = class_positions,
      aes(
        x = x_pos - 0.01,  
        y = y_pos + 0.005,
        label = antibiotic_class, 
        color = antibiotic_class
      ),
      hjust = 0,                  # Left-aligned
      vjust = 0.5,                # Center-aligned vertically
      size = 3.0,
      fontface = "bold"
    ) +
    # Add class bars - wider and further left
    geom_segment(
      data = class_positions,
      aes(
        x = x_pos - width*0.05, 
        xend = x_pos + width*0.02,
        y = y_pos, 
        yend = y_pos,
        color = antibiotic_class
      ),
      size = 2.5
    ) +
    # MUCH wider view to the left - 35% instead of 15%
    coord_sf(
      xlim = c(x_min - width*0.5, x_max),
      ylim = c(y_min, y_max),
      expand = FALSE
    ) +
    # Apply color and other settings
    scale_color_manual(values = arg_color_palette) +
    scale_size_continuous(range = c(0.2, 1.2)) +
    scale_alpha_continuous(range = c(0.4, 0.8))
  
  return(final_map)
}

if (isTRUE(config$GENERATE_ARG_FLOW_SPAGHETTI)) {
  arg_flow_map <- create_arg_flow_map_spaghetti(
    sampling_points = sampling_points,
    processed_args = processed_args,
    main_map = p_main,
    original_bbox = processed_data$bbox
  )
  ggsave(file.path(output_path, "manila_arg_spaghetti.png"), arg_flow_map,
         width = publication_config$width * 1.3, height = publication_config$height,
         units = publication_config$units, dpi = publication_config$dpi)
}

############################################
# Required libraries
library(tidyverse)      # For data manipulation
library(sf)             # For spatial operations
library(ggplot2)        # For visualization
library(ggraph)         # For network visualization
library(igraph)         # For graph data structures
library(readr)          # For reading data
library(tidygraph)      # For tidy graph manipulation

create_arg_flow_map_dendro <- function(sampling_points, processed_args, main_map, original_bbox) {
  # Build processed ARG data from ARGs-OAP loader
  processed_args <- processed_args %>%
    group_by(sample_code, antibiotic_class) %>%
    summarize(total_abundance = sum(abundance, na.rm = TRUE), .groups = "drop")
  
  # Top 8 classes
  top_classes_data <- processed_args %>%
    group_by(antibiotic_class) %>%
    summarize(total_abundance = sum(total_abundance)) %>%
    arrange(desc(total_abundance)) %>%
    head(8)
  top_classes <- top_classes_data$antibiotic_class
  
  # Sample coordinates
  sample_coords <- data.frame(sample_id = sub("_S\\d+$", "", sampling_points$`SAMPLE CODE`), stringsAsFactors = FALSE)
  if (inherits(sampling_points, "sf")) {
    coords <- st_coordinates(sampling_points)
    sample_coords$longitude <- coords[,1]
    sample_coords$latitude <- coords[,2]
  }
  
  # Merge ARGs with coordinates
  spatial_args <- processed_args %>%
    filter(antibiotic_class %in% top_classes) %>%
    left_join(sample_coords, by = c("sample_code" = "sample_id"))
  
  # Bounding box and dimensions
  x_min <- original_bbox["xmin"]
  x_max <- original_bbox["xmax"]
  y_min <- original_bbox["ymin"]
  y_max <- original_bbox["ymax"]
  width <- x_max - x_min
  height <- y_max - y_min
  
  # Color palette
  class_colors <- c(
    "#1f77b4", "#d62728", "#2ca02c", "#9467bd",
    "#8c564b", "#e377c2", "#7f7f7f", "#17becf"
  )
  names(class_colors) <- top_classes
  
  # Class node positions
  class_nodes <- data.frame(
    id = top_classes,
    label = top_classes,
    x = rep(x_min - width * 0.3, length(top_classes)),
    y = seq(from = y_min + height * 0.15, to = y_max - height * 0.15, length.out = length(top_classes)),
    total_abundance = top_classes_data$total_abundance,
    stringsAsFactors = FALSE
  )
  
  # Prepare edge connections
  connections <- spatial_args %>%
    select(antibiotic_class, sample_code, longitude, latitude, total_abundance) %>%
    distinct()
  
  all_layers <- list()
  
  for (i in 1:nrow(class_nodes)) {
    class_id <- class_nodes$id[i]
    class_x <- class_nodes$x[i]
    class_y <- class_nodes$y[i]
    
    class_samples <- connections %>%
      filter(antibiotic_class == class_id) %>%
      drop_na(longitude, latitude, sample_code)
    
    if (nrow(class_samples) == 0) next
    
    sample_node_names <- paste0(class_id, "_", class_samples$sample_code)
    
    nodes <- tibble(
      name = c(class_id, sample_node_names),
      x = c(class_x, class_samples$longitude),
      y = c(class_y, class_samples$latitude)
    )
    
    # Map names to numeric indices
    name_to_index <- setNames(seq_len(nrow(nodes)), nodes$name)
    
    edges <- tibble(
      from = name_to_index[class_id],
      to = name_to_index[sample_node_names],
      weight = class_samples$total_abundance
    )
    
    # Create graph with x/y as node attributes
    graph <- tbl_graph(nodes = nodes, edges = edges, directed = TRUE) %>%
      activate(nodes) %>%
      mutate(x = x, y = y)
    
    # Use the graph directly with manual layout
    dendro_plot <- ggraph(graph, layout = "manual", x = x, y = y) +
      geom_edge_link(
        aes(width = weight),
        color = class_colors[[class_id]],
        alpha = 0.4,
        show.legend = FALSE
      )
    
    all_layers <- c(all_layers, dendro_plot$layers)
  }
  
  # Base map cleanup
  final_map <- main_map +
    theme(
      legend.position = "none",
      plot.title = element_blank(),
      plot.subtitle = element_blank()
    )
  
  # Sample points
  sample_points <- geom_point(
    data = sample_coords,
    aes(x = longitude, y = latitude),
    color = "black",
    size = 2,
    alpha = 0.7
  )
  
  # Class segment bars
  class_segments <- geom_segment(
    data = class_nodes,
    aes(
      x = x,
      xend = x + total_abundance / max(class_nodes$total_abundance) * width * 0.03,
      y = y,
      yend = y,
      color = label
    ),
    size = 5,
    lineend = "round"
  )
  
  # Class labels
  class_labels <- geom_text(
    data = class_nodes,
    aes(
      x = x - width * 0.01,
      y = y,
      label = label,
      color = label
    ),
    hjust = 1,
    size = 3.5,
    fontface = "bold"
  )
  
  # Combine layers
  combined_map <- final_map +
    all_layers +
    sample_points +
    class_segments +
    class_labels +
  scale_color_manual(values = class_colors, guide = "none") +
    scale_edge_color_manual(values = class_colors) +
    scale_edge_width(range = c(0.1, 1.0)) +
    coord_sf(
      xlim = c(x_min - width * 0.5, x_max),
      ylim = c(y_min, y_max),
      expand = FALSE
    )
  
  return(combined_map)
}


if (isTRUE(config$GENERATE_ARG_FLOW_DENDRO)) {
  arg_flow_map <- create_arg_flow_map_dendro(
    sampling_points = sampling_points,
    processed_args = processed_args,
    main_map = p_main,
    original_bbox = processed_data$bbox
  )
  ggsave(file.path(output_path, "manila_arg_dendro.png"), arg_flow_map,
         width = publication_config$width * 1.6, height = publication_config$height,
         units = publication_config$units, dpi = publication_config$dpi)
}

# =========================================================================
# CLEAN ARG FLOW MAP (Right-side panel, simplified palette, less clutter)
# =========================================================================
# Purpose: A clearer spatial flow visualization with class panel on the right,
#          fewer, bolder colors, and smooth, readable flow lines.
# Output: output/manila_arg_flow_clean.png

# Helper: generate sigmoid-like curve points between two coordinates
sigmoid_curve_points <- function(x1, y1, x2, y2, n = 100, smooth = 0.25) {
  point <- seq_len(n)
  sig <- 1 / (1 + exp(-smooth * (point - (n + 1) / 2)))
  tibble(
    # Move right (or left) mostly linearly at the start
    x = x1 + (point - 1) * (x2 - x1) / (n - 1),
    # Curve up/down later using sigmoid progression on y
    y = y1 + (y2 - y1) * sig
  )
}

create_arg_flow_map_clean <- function(sampling_points, processed_args, main_map, original_bbox, max_classes = 12, curve_n = 100, curve_smooth = 0.25, rel_threshold = 0.001) {
  # Build processed ARG data from ARGs-OAP loader
  processed_args <- processed_args %>%
    group_by(sample_code, antibiotic_class) %>%
    summarize(total_abundance = sum(abundance, na.rm = TRUE), .groups = "drop")

  # Per-sample absolute abundance (across all classes)
  sample_totals <- processed_args %>%
    group_by(sample_code) %>%
    summarize(total_ab = sum(total_abundance, na.rm = TRUE), .groups = "drop")

  # Determine top classes (limit to max_classes)
  top_classes <- processed_args %>%
    group_by(antibiotic_class) %>%
    summarize(total = sum(total_abundance)) %>%
    arrange(desc(total)) %>%
    slice_head(n = max_classes) %>%
    pull(antibiotic_class)

  # Sample coordinates from sf
  sample_coords <- tibble(sample_id = sub("_S\\d+$", "", sampling_points$`SAMPLE CODE`))
  if (inherits(sampling_points, "sf")) {
    coords <- st_coordinates(sampling_points)
    sample_coords$longitude <- coords[, 1]
    sample_coords$latitude <- coords[, 2]
  }

  # Merge ARGs with coordinates and keep only top classes; then filter by per-sample relative abundance
  spatial_args <- processed_args %>%
    filter(antibiotic_class %in% top_classes) %>%
    left_join(sample_coords, by = c("sample_code" = "sample_id")) %>%
    drop_na(longitude, latitude) %>%
    left_join(sample_totals, by = "sample_code") %>%
    mutate(rel_ab = ifelse(is.finite(total_ab) & total_ab > 0, total_abundance / total_ab, 0)) %>%
    filter(rel_ab > rel_threshold)

  # BBox and dimensions
  x_min <- original_bbox["xmin"]; x_max <- original_bbox["xmax"]
  y_min <- original_bbox["ymin"]; y_max <- original_bbox["ymax"]
  width <- x_max - x_min; height <- y_max - y_min

  # Left-side positions for classes (labels from the left of the map)
  class_positions <- tibble(
    antibiotic_class = top_classes,
    x_pos = rep(x_min - width * 0.14, length(top_classes)),
    y_pos = seq(from = y_min + height * 0.15, to = y_max - height * 0.15, length.out = length(top_classes))
  ) %>%
    mutate(
      label_text = stringr::str_replace_all(antibiotic_class, "_", " "),
      label_text = ifelse(nchar(label_text) > 16, stringr::str_replace_all(label_text, "-", "-\n"), label_text),
      label_text = stringr::str_wrap(label_text, width = 16)
    )

  # Scale widths (sqrt to tame large values), set alpha range
  # Add small jitter to sample points to reduce overplotting in flow origins
  set.seed(42)
  # Use a slightly more inward x for the flow endpoints (so bars/labels don't overlap)
  flow_targets <- class_positions %>% mutate(x_pos = x_pos + width * 0.03)
  flow_data <- spatial_args %>% left_join(flow_targets, by = "antibiotic_class") %>%
    mutate(w_raw = sqrt(pmax(total_abundance, 0)))
  den <- suppressWarnings(max(flow_data$w_raw, na.rm = TRUE))
  if (!is.finite(den) || den <= 0) den <- 1
  flow_data <- flow_data %>% mutate(w = w_raw / den)
  # Guard against all-NA or constant w during rescale
  w_min <- suppressWarnings(min(flow_data$w, na.rm = TRUE))
  w_max <- suppressWarnings(max(flow_data$w, na.rm = TRUE))
  constant_or_empty <- !is.finite(w_min) || !is.finite(w_max) || (w_max - w_min) <= 0
  if (constant_or_empty) {
    flow_data <- flow_data %>%
      mutate(
        size = 0.6,
        alpha = 0.4,
        lon_jit = jitter(longitude, amount = width * 0.002),
        lat_jit = jitter(latitude, amount = height * 0.002)
      )
  } else {
    flow_data <- flow_data %>%
      mutate(
        size = scales::rescale(w, to = c(0.25, 1.4), from = c(w_min, w_max)),
        alpha = scales::rescale(w, to = c(0.25, 0.8), from = c(w_min, w_max)),
        lon_jit = jitter(longitude, amount = width * 0.002),
        lat_jit = jitter(latitude, amount = height * 0.002)
      )
  }

  # Color palette: user-provided citystat_core12 and neutral for "Other"
  citystat_core12 <- c(
    Navy      = "#233B5D",
    Blue      = "#2F6DA8",
    DeepTeal  = "#1C7C7D",
    Cyan      = "#17BEBB",
    Forest    = "#2E7D32",
    Olive     = "#7A8F30",
    Mustard   = "#C7A41A",
    Orange    = "#E07A2D",
    Vermilion = "#D0432B",
    Crimson   = "#B01E2F",
    Plum      = "#7A3E9D",
    Indigo    = "#3B4BA3"
  )
  # Limit to available colors if fewer classes
  pal <- unname(citystat_core12[seq_len(min(length(citystat_core12), length(top_classes)))])
  class_colors <- setNames(pal, top_classes[seq_along(pal)])
  # Add fallback neutral for categories outside top_classes
  class_colors_ext <- class_colors
  class_colors_ext["Other"] <- "#8C9392"

  # Build final map on top of the provided main_map
  base_map <- main_map +
    theme(
      legend.position = "none",
      plot.title = element_blank(),
      plot.subtitle = element_blank()
    ) +
    NULL

  if (isTRUE(has_ggnewscale)) {
    base_map <- base_map + ggnewscale::new_scale_color()
  }

  final_map <- base_map
  if (nrow(flow_data) > 0) {
    # Build per-flow sigmoid paths
    flow_data <- flow_data %>% mutate(flow_id = dplyr::row_number())
    path_inputs <- flow_data %>% select(flow_id, lon_jit, lat_jit, x_pos, y_pos, size, alpha, antibiotic_class)
    flows_sigmoid <- purrr::pmap_dfr(
      as.list(path_inputs),
      function(flow_id, lon_jit, lat_jit, x_pos, y_pos, size, alpha, antibiotic_class) {
        # Start at class panel on the left, end at sample point inside the map
        pts <- sigmoid_curve_points(x_pos, y_pos, lon_jit, lat_jit, n = curve_n, smooth = curve_smooth)
        pts$flow_id <- flow_id
        pts$lw <- size
        pts$lw_halo <- size + 0.6
        pts$alpha <- alpha
        pts$antibiotic_class <- antibiotic_class
        pts
      }
    )

  final_map <- final_map +
      # Soft halo path under flows
      geom_path(
        data = flows_sigmoid,
    aes(x = x, y = y, group = flow_id, linewidth = lw_halo),
    color = alpha("white", 0.25), lineend = "round"
      ) +
      # Colored flow paths
      geom_path(
        data = flows_sigmoid,
        aes(x = x, y = y, group = flow_id, linewidth = lw, alpha = alpha, color = antibiotic_class),
        lineend = "round"
      )
  }
  final_map <- final_map +
    # Class bars (horizontal ticks extending into the map) - neutral color
    geom_segment(
      data = class_positions,
      aes(x = x_pos, xend = x_pos + width * 0.03, y = y_pos, yend = y_pos),
      linewidth = 2.2, lineend = "round", color = alpha("#3f3f3f", 0.75)
    ) +
    # Class labels to the left of bars - neutral color
    geom_text(
      data = class_positions,
      aes(x = x_pos - width * 0.15, y = y_pos, label = label_text),
      hjust = 0, vjust = 0.5, fontface = "bold", size = 3.2, angle = 0, color = "#2b2b2b"
    ) +
    # Bubbles: up to 6 per site for dominant classes, sized by class abundance
    {
      # Per-site per-class abundance with coordinates
      site_class <- processed_args %>%
        group_by(sample_code, antibiotic_class) %>%
        summarize(ab = sum(total_abundance, na.rm = TRUE), .groups = "drop") %>%
        left_join(sample_coords, by = c("sample_code" = "sample_id")) %>%
        filter(!is.na(longitude) & !is.na(latitude) & ab > 0)

      # Take top 6 classes per site
      site_class_top6 <- site_class %>%
        arrange(sample_code, desc(ab)) %>%
        group_by(sample_code) %>% slice_head(n = 6) %>% ungroup() %>%
        transmute(sample_code, antibiotic_class, lon = longitude, lat = latitude, ab)

      # Map classes to palette with fallback "Other"
      bubble_df <- site_class_top6 %>%
        mutate(
          bubble_class = ifelse(antibiotic_class %in% top_classes, antibiotic_class, "Other"),
          # Jitter radius scaled to bbox width in meters (fallback to ~560 m if width unknown)
          r_max_m = if (!is.null(config$FLOW_JITTER_REL)) config$FLOW_JITTER_REL * (111320 * (width)) else 560,
          theta = runif(n(), 0, 2*pi),
          r = sqrt(runif(n())) * r_max_m,
          dx_m = r * cos(theta),
          dy_m = r * sin(theta),
          lat_rad = lat * pi / 180,
          bx = lon + dx_m / (111320 * cos(lat_rad)),
          by = lat + dy_m / 111320
        ) %>%
        select(-r_max_m, -theta, -r, -dx_m, -dy_m, -lat_rad)

      # Size scaling
      floor_val <- tryCatch(stats::quantile(bubble_df$ab[bubble_df$ab > 0], 0.15, na.rm = TRUE), error = function(e) NA_real_)
      if (!is.finite(floor_val) || floor_val <= 0) floor_val <- 1
      bubble_df <- bubble_df %>% mutate(
        size_val = if (identical(config$BUBBLE_SIZE_MODE, "relative")) {
          tot <- sum(ab, na.rm = TRUE); if (is.finite(tot) && tot > 0) ab / tot else ab
        } else {
          pmax(ab, floor_val)
        }
      )

      geom_point(
        data = bubble_df,
        aes(x = bx, y = by, size = size_val, fill = bubble_class, color = bubble_class),
        shape = 21, alpha = 0.45, stroke = 0.35
      )
    } +
    scale_color_manual(values = class_colors_ext) +
    scale_fill_manual(values = class_colors_ext) +
    scale_alpha(range = c(0.40, 0.80), guide = "none") +
    scale_linewidth(range = c(0.2, 0.50), guide = "none") +
    scale_size_area(max_size = 15, guide = "none") +
    coord_sf(xlim = c(x_min - width * config$FLOW_LEFT_EXPAND, x_max), ylim = c(y_min, y_max), expand = FALSE, clip = "off") +
    labs(x = "Longitude", y = "Latitude") +
    theme(
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      panel.grid = element_blank(),
      panel.border = element_blank()
    )

  return(final_map)
}

# Render and save the cleaner map (non-destructive: saves as a new file)
if (isTRUE(config$GENERATE_ARG_FLOW_CLEAN)) {
  arg_flow_map_clean <- create_arg_flow_map_clean(
    sampling_points = sampling_points,
  processed_args = processed_args,
  main_map = p_main,
  original_bbox = processed_data$bbox,
  max_classes = 12
  )
  ggsave(file.path(output_path, "manila_arg_flow_clean.png"), arg_flow_map_clean,
         width = publication_config$width * 1.45, height = publication_config$height,
         units = publication_config$units, dpi = publication_config$dpi, bg = "white")
}

# =========================================================================
# NO-ARROWS ARG FLOW MAP (Keep class panel + bubbles, drop flow lines)
# =========================================================================
create_arg_flow_map_noarrows <- function(sampling_points, processed_args, main_map, original_bbox, max_classes = 12, rel_threshold = 0.001) {
  # Build processed ARG data from ARGs-OAP loader
  processed_args <- processed_args %>%
    group_by(sample_code, antibiotic_class) %>%
    summarize(total_abundance = sum(abundance, na.rm = TRUE), .groups = "drop")

  # Per-sample absolute abundance (across all classes)
  sample_totals <- processed_args %>%
    group_by(sample_code) %>%
    summarize(total_ab = sum(total_abundance, na.rm = TRUE), .groups = "drop")

  # Determine top classes (limit to max_classes)
  top_classes <- processed_args %>%
    group_by(antibiotic_class) %>%
    summarize(total = sum(total_abundance)) %>%
    arrange(desc(total)) %>%
    slice_head(n = max_classes) %>%
    pull(antibiotic_class)

  # Sample coordinates from sf
  sample_coords <- tibble(sample_id = sub("_S\\d+$", "", sampling_points$`SAMPLE CODE`))
  if (inherits(sampling_points, "sf")) {
    coords <- st_coordinates(sampling_points)
    sample_coords$longitude <- coords[, 1]
    sample_coords$latitude <- coords[, 2]
  }

  # Merge ARGs with coordinates and keep only top classes; then filter by per-sample relative abundance
  spatial_args <- processed_args %>%
    filter(antibiotic_class %in% top_classes) %>%
    left_join(sample_coords, by = c("sample_code" = "sample_id")) %>%
    drop_na(longitude, latitude) %>%
    left_join(sample_totals, by = "sample_code") %>%
    mutate(rel_ab = ifelse(is.finite(total_ab) & total_ab > 0, total_abundance / total_ab, 0)) %>%
    filter(rel_ab > rel_threshold)

  # BBox and dimensions
  x_min <- original_bbox["xmin"]; x_max <- original_bbox["xmax"]
  y_min <- original_bbox["ymin"]; y_max <- original_bbox["ymax"]
  width <- x_max - x_min; height <- y_max - y_min

  # Left-side positions for classes (labels from the left of the map)
  class_positions <- tibble(
    antibiotic_class = top_classes,
    x_pos = rep(x_min - width * 0.14, length(top_classes)),
    y_pos = seq(from = y_min + height * 0.15, to = y_max - height * 0.15, length.out = length(top_classes))
  ) %>%
    mutate(
      label_text = stringr::str_replace_all(antibiotic_class, "_", " "),
      label_text = ifelse(nchar(label_text) > 16, stringr::str_replace_all(label_text, "-", "-\n"), label_text),
      label_text = stringr::str_wrap(label_text, width = 16)
    )

  # Color palette and extensions
  citystat_core12 <- c(
    Navy      = "#233B5D",
    Blue      = "#2F6DA8",
    DeepTeal  = "#1C7C7D",
    Cyan      = "#17BEBB",
    Forest    = "#2E7D32",
    Olive     = "#7A8F30",
    Mustard   = "#C7A41A",
    Orange    = "#E07A2D",
    Vermilion = "#D0432B",
    Crimson   = "#B01E2F",
    Plum      = "#7A3E9D",
    Indigo    = "#3B4BA3"
  )
  pal <- unname(citystat_core12[seq_len(min(length(citystat_core12), length(top_classes)))])
  class_colors <- setNames(pal, top_classes[seq_along(pal)])
  class_colors_ext <- class_colors
  class_colors_ext["Other"] <- "#8C9392"

  # Base map cleanup
  base_map <- main_map +
    theme(
      legend.position = "none",
      plot.title = element_blank(),
      plot.subtitle = element_blank()
    )
  if (isTRUE(has_ggnewscale)) {
    base_map <- base_map + ggnewscale::new_scale_color()
  }

  final_map <- base_map +
    # Class bars (horizontal ticks extending into the map) - neutral color
    geom_segment(
      data = class_positions,
      aes(x = x_pos, xend = x_pos + width * 0.03, y = y_pos, yend = y_pos),
      linewidth = 2.2, lineend = "round", color = alpha("#3f3f3f", 0.75)
    ) +
    # Class labels to the left of bars - neutral color
    geom_text(
      data = class_positions,
      aes(x = x_pos - width * 0.15, y = y_pos, label = label_text),
      hjust = 0, vjust = 0.5, fontface = "bold", size = 3.2, angle = 0, color = "#2b2b2b"
    ) +
    # Bubbles: up to 6 per site for dominant classes, sized by class abundance
    {
      site_class <- processed_args %>%
        group_by(sample_code, antibiotic_class) %>%
        summarize(ab = sum(total_abundance, na.rm = TRUE), .groups = "drop") %>%
        left_join(sample_coords, by = c("sample_code" = "sample_id")) %>%
        filter(!is.na(longitude) & !is.na(latitude) & ab > 0)

      site_class_top6 <- site_class %>%
        arrange(sample_code, desc(ab)) %>%
        group_by(sample_code) %>% slice_head(n = 6) %>% ungroup() %>%
        transmute(sample_code, antibiotic_class, lon = longitude, lat = latitude, ab)

      bubble_df <- site_class_top6 %>%
        mutate(
          bubble_class = ifelse(antibiotic_class %in% top_classes, antibiotic_class, "Other"),
          r_max_m = if (!is.null(config$FLOW_JITTER_REL)) config$FLOW_JITTER_REL * (111320 * (width)) else 560,
          theta = runif(n(), 0, 2*pi),
          r = sqrt(runif(n())) * r_max_m,
          dx_m = r * cos(theta),
          dy_m = r * sin(theta),
          lat_rad = lat * pi / 180,
          bx = lon + dx_m / (111320 * cos(lat_rad)),
          by = lat + dy_m / 111320
        ) %>%
        select(-r_max_m, -theta, -r, -dx_m, -dy_m, -lat_rad)

      floor_val <- tryCatch(stats::quantile(bubble_df$ab[bubble_df$ab > 0], 0.15, na.rm = TRUE), error = function(e) NA_real_)
      if (!is.finite(floor_val) || floor_val <= 0) floor_val <- 1
      bubble_df <- bubble_df %>% mutate(
        size_val = if (identical(config$BUBBLE_SIZE_MODE, "relative")) {
          tot <- sum(ab, na.rm = TRUE); if (is.finite(tot) && tot > 0) ab / tot else ab
        } else {
          pmax(ab, floor_val)
        }
      )

      geom_point(
        data = bubble_df,
        aes(x = bx, y = by, size = size_val, fill = bubble_class, color = bubble_class),
        shape = 21, alpha = 0.45, stroke = 0.35
      )
    } +
    scale_color_manual(values = class_colors_ext) +
    scale_fill_manual(values = class_colors_ext) +
    scale_size_area(max_size = 15, guide = "none") +
    coord_sf(xlim = c(x_min - width * config$FLOW_LEFT_EXPAND, x_max), ylim = c(y_min, y_max), expand = FALSE, clip = "off") +
    labs(x = "Longitude", y = "Latitude") +
    theme(
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      panel.grid = element_blank(),
      panel.border = element_blank()
    )

  return(final_map)
}

if (isTRUE(config$GENERATE_ARG_FLOW_NOARROWS)) {
  arg_flow_map_noarrows <- create_arg_flow_map_noarrows(
    sampling_points = sampling_points,
    processed_args = processed_args,
    main_map = p_main,
    original_bbox = processed_data$bbox,
    max_classes = 12
  )
  ggsave(file.path(output_path, "manila_arg_flow_noarrows.png"), arg_flow_map_noarrows,
         width = publication_config$width * 1.45, height = publication_config$height,
         units = publication_config$units, dpi = publication_config$dpi, bg = "white")
}

# Process data function - sampling points for main map, TARGET_REGION only for inset
process_data <- function(adm4_shp, waterways_data, sampling_points, config) {
  # Filter for TARGET_REGION
  ncr_adm4_shp <- adm4_shp %>% 
    filter(ADM1_EN == config$BOUNDARY_ADM1 | ADM1_PCODE == "PH13")
  
  if (nrow(ncr_adm4_shp) == 0) {
    stop(sprintf("No data found for region: %s", config$BOUNDARY_ADM1))
  }
  
  # Create a buffer around TARGET_REGION to include nearby rivers
  ncr_buffer <- st_buffer(st_union(ncr_adm4_shp), dist = 0.05)
  
  # Filter rivers to those in or near TARGET_REGION
  rivers_sf <- st_intersection(waterways_data, ncr_buffer)
  
  # Apply enhanced river styling
  rivers_styled <- style_rivers(rivers_sf)
  
  # Create smart river labels with manual positioning
  river_labels <- create_smart_river_labels(rivers_styled, config)
  
  # Use ALL sampling points - don't filter them
  all_points <- sampling_points
  
  # Get TARGET_REGION bounding box
  ncr_bbox <- st_bbox(ncr_adm4_shp)
  
  # Create a bounding box based ONLY on sampling points (for main map)
  if (nrow(all_points) > 0) {
    # Get bbox of all points
    points_bbox <- st_bbox(all_points)
    
    # Use points bbox directly with small padding
    map_bbox <- points_bbox
    map_bbox["xmin"] <- points_bbox["xmin"] - 0.02
    map_bbox["xmax"] <- points_bbox["xmax"] + 0.02
    map_bbox["ymin"] <- points_bbox["ymin"] - 0.02
    map_bbox["ymax"] <- points_bbox["ymax"] + 0.02
  } else {
    map_bbox <- ncr_bbox
  }
  
  # Create context box for inset map - TARGET_REGION only with small buffer
  context_bbox <- ncr_bbox
  context_bbox["xmin"] <- ncr_bbox["xmin"] - 0.03
  context_bbox["xmax"] <- ncr_bbox["xmax"] + 0.03
  context_bbox["ymin"] <- ncr_bbox["ymin"] - 0.03
  context_bbox["ymax"] <- ncr_bbox["ymax"] + 0.03
  
  list(
    ncr_shp = ncr_adm4_shp,
    points = all_points,  # Use ALL points
    rivers = rivers_styled,
    river_labels = river_labels,
    bbox = map_bbox,
    context_bbox = context_bbox
  )
}

# Process the data
processed_data <- process_data(adm4_shp, waterways_data, sampling_points, config)

# Run garbage collection before creating the map
gc(reset = TRUE)
# Calculate river statistics for potential use
river_stats <- processed_data$rivers %>%
  st_set_geometry(NULL) %>%
  group_by(river_system) %>%
  summarize(
    count = n(),
    avg_width_factor = mean(width_factor),
    avg_importance = mean(importance),
    avg_estimated_flow = mean(estimated_flow)
  )

# VISUALIZATION

# Define color palettes with more distinct river colors
river_palette <- c(
  "Pasig" = "#0868ac",      # Darker blue
  "Marikina" = "#0868ac",   # Medium-dark blue
  "San Juan" = "#0868ac",   # Medium blue
  "Tullahan" = "#0868ac",   # Teal-blue
  "Parañaque" = "#0868ac",  # Light blue-green
  "Las Piñas" = "#0868ac",  # Very light blue-green
  "Other" = "#7bccc4"       # Almost white blue-green
)

background_palette <- c(
  "#f5f5f5", "#e0e0e0", "#d0d0d0",
  "#c0c0c0", "#a0a0a0", "#808080", "#606060"
)

highlight_color <- "#e31a1c"

# Simple theme function using default system fonts
theme_cartographic_masterpiece <- function(base_size = 11) {
  # Use system fonts that are guaranteed to be available
  base_family <- "sans"
  title_family <- "serif" 
  body_family <- "sans"
  
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      text = element_text(family = base_family, color = "#333333"),
      axis.line = element_blank(),
      axis.ticks = element_blank(),
      panel.border = element_blank(),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      
      plot.title = element_text(family = title_family, size = rel(1.6), face = "bold", hjust = 0, 
                                margin = margin(b = 15), lineheight = 1.1),
      plot.subtitle = element_text(family = body_family, size = rel(1.1), color = "#444444", hjust = 0, 
                                   margin = margin(b = 25), lineheight = 1.2),
      plot.caption = element_text(family = body_family, size = rel(0.8), color = "#555555", hjust = 0, 
                                  margin = margin(t = 30), lineheight = 1.3),
      
      legend.title = element_text(family = base_family, size = rel(1), face = "bold"),
      legend.text = element_text(family = base_family, size = rel(0.9)),
      legend.key.size = unit(6, "mm"),
      legend.background = element_rect(fill = alpha("white", 0.85), color = NA),
      legend.margin = margin(10, 10, 10, 10),
      
  panel.grid.major = element_line(color = alpha("#222222", 0.07), linewidth = 0.2, linetype = "dotted"),
      panel.grid.minor = element_blank(),
      panel.background = element_rect(fill = alpha(background_palette[1], 0.4), color = NA),
      plot.background = element_rect(fill = alpha(background_palette[2], 0.2), color = NA),
      
      plot.margin = margin(20, 20, 20, 20),
      axis.text = element_text(size = rel(0.85), family = body_family, color = "#555555"),
      axis.title = element_text(size = rel(1), family = base_family)
    )
}

# Run garbage collection before creating the map
gc(reset = TRUE)

# Enhanced masterpiece map - focusing on sampling points extent
p_main <- ggplot() +
  # Create sophisticated background with subtle topography
  geom_sf(data = processed_data$ncr_shp, fill = alpha(background_palette[3], 0.6), color = NA) +
  
  # Simplified texture overlay
  geom_sf(data = processed_data$ncr_shp, fill = NA, 
          color = alpha(background_palette[5], 0.3), size = 0.5) +
  
  # Base waterways layer - variable thickness based on importance
  geom_sf(data = processed_data$rivers,
          aes(color = river_system, size = width_factor*0.8), 
          alpha = 0.7) +
  
  # Middle waterways layer
  geom_sf(data = processed_data$rivers,
          aes(color = river_system, size = width_factor*0.6),
          alpha = 0.85) +
  
  # Top waterways layer - for major rivers only
  geom_sf(data = processed_data$rivers %>% filter(river_system != "Other" & importance >= 2),
          aes(color = river_system, size = width_factor*0.4),
          alpha = 0.95) +
  
  # River system labels with manual positioning - only if they fall within the view
  geom_sf_text(data = processed_data$river_labels,
               aes(label = toupper(river_system), color = river_system),
               fontface = "bold", size = 3.5, family = "sans",
               alpha = 0.95) +
  
  # Enhanced shadow for labels
  geom_sf_text(data = processed_data$river_labels,
               aes(label = toupper(river_system)),
               color = "white", fontface = "bold", size = 3.5, 
               family = "sans", alpha = 0.2,
               nudge_x = 0.002, nudge_y = 0.002) +
  
  
  # Sophisticated color scales
  scale_color_manual(name = "River System", values = river_palette) +
  scale_size_identity() +
  
  # Artistic north arrow and scale bar
  annotation_north_arrow(
    location = "tr", 
    style = north_arrow_fancy_orienteering(
      text_col = "#333333", 
      fill = c(alpha("white", 0.8), alpha(background_palette[7], 0.5)),
      line_col = alpha("#333333", 0.6)
    ),
    height = unit(2, "cm"), width = unit(2, "cm"),
    pad_x = unit(0.5, "cm"), pad_y = unit(0.5, "cm")
  ) +
  
  # Add scale bar
  annotation_scale(
    location = "bl",
    width_hint = 0.25,
    bar_cols = c(alpha("white", 0.6), alpha("#333333", 0.8)),
    text_col = "#333333",
    height = unit(0.3, "cm")
  ) +
  
  # Focus EXACTLY on the sampling points extent
  coord_sf(
    xlim = c(processed_data$bbox["xmin"], processed_data$bbox["xmax"]),
    ylim = c(processed_data$bbox["ymin"], processed_data$bbox["ymax"]),
    expand = FALSE
  ) +
  
  # Add title, subtitle and caption
  labs(
    title = "MANILA SAMPLING SITES",
    subtitle = "Environmental monitoring locations in Manila Bay and National Capital Region river systems",
    caption = paste0(
      "DATA SOURCES: OpenStreetMap Contributors & National Mapping and Resource Information Authority (NAMRIA)"
    ),
    x = "Longitude",
    y = "Latitude"
  ) +
  
  # Apply the masterpiece theme
  theme_cartographic_masterpiece() +
  theme(
  # Move legend to bottom right (use inside positioning to avoid deprecation)
  legend.position.inside = c(0.95, 0.05),
    legend.justification = c(1, 0),   # Anchor point at bottom right of the legend box
    legend.box.background = element_rect(fill = alpha("white", 0.85), color = NA),
    legend.box.margin = margin(8, 8, 8, 8),
    legend.title = element_text(face = "bold", family = "sans", size = 11),
    legend.box.just = "right"
  )

# Inset map - TARGET_REGION only
p_inset <- ggplot() +
  # Stylized background for inset - entire TARGET_REGION
  geom_sf(data = processed_data$ncr_shp, 
          fill = alpha(background_palette[4], 0.7), color = NA) +
  
  # Boundary outline for TARGET_REGION
  geom_sf(data = processed_data$ncr_shp, 
          fill = NA, color = alpha("white", 0.4), size = 0.3) +
  
  # Simplified rivers for inset
  geom_sf(data = processed_data$rivers,
          aes(color = river_system, size = width_factor*0.4), 
          alpha = 0.6) +
  
  # ALL Sampling points in inset
  geom_sf(data = processed_data$points,
          shape = 21, color = "white", fill = alpha(highlight_color, 0.7), 
          size = 2, stroke = 0.4) +
  
  # Highlight the main map area
  geom_rect(
    aes(
      xmin = processed_data$bbox["xmin"], 
      xmax = processed_data$bbox["xmax"],
      ymin = processed_data$bbox["ymin"], 
      ymax = processed_data$bbox["ymax"]
    ),
    fill = NA, color = highlight_color, size = 0.7, linetype = "dashed"
  ) +
  
  # Color scale
  scale_color_manual(values = river_palette) +
  scale_size_identity() +
  
  # Coordinate system for inset - show just TARGET_REGION
  coord_sf(
    xlim = c(processed_data$context_bbox["xmin"], processed_data$context_bbox["xmax"]),
    ylim = c(processed_data$context_bbox["ymin"], processed_data$context_bbox["ymax"]),
    expand = FALSE
  ) +
  
  # Inset theme
  theme_void() +
  theme(
    legend.position = "none",
    plot.background = element_rect(fill = alpha(background_palette[2], 0.4), color = NA),
    panel.background = element_rect(fill = alpha(background_palette[1], 0.1), color = NA)
  )
# Free memory before final composition
gc(reset = TRUE)

# Create masterpiece final composition
final_map <- ggdraw(xlim = c(0, 1), ylim = c(0, 1)) +
  # Sophisticated background gradient
  draw_grob(
    rectGrob(
      gp = gpar(fill = linearGradient(
        c(background_palette[1], background_palette[3]), 
        c(0, 1)
      ))
    )
  ) +
  # Add main map
  draw_plot(p_main, x = 0, y = 0, width = 1, height = 1) +
  # Add inset map
  draw_plot(p_inset, x = 0.7, y = 0.50, width = 0.38, height = 0.38) +
  
  # Artistic connection between maps
  draw_line(
    c(0.61, 0.54), c(0.61 + 0.38, 0.54 + 0.38),
    color = alpha("#444444", 0.6), size = 0.7, linetype = "dotted"
  ) +
  
  # Add decorative corner elements
  draw_label("N", x = 0.98, y = 0.98, 
             fontfamily = "serif", fontface = "bold", 
             color = alpha("#333333", 0.7), size = 14) +
  
  # Add a small credit in the bottom right
  draw_label(
    paste0("Created: ", format(Sys.Date(), "%Y-%m-%d")), 
    x = 0.98, y = 0.02, 
    hjust = 1, vjust = 0,
    fontfamily = "sans", 
    color = alpha("#333333", 0.5), 
    size = 8
  )

# Free memory before saving
gc(reset = TRUE)

# Function to save maps with proper error handling
save_with_ragg <- function(plot, filename, width, height, units = "in", res = 300) {
  tryCatch({
    ragg::agg_png(
      filename,
      width = width, height = height, units = units, res = res,
      background = "white"
    )
    print(plot)
    invisible(dev.off())
    message(paste("Successfully saved:", filename))
    return(TRUE)
  }, error = function(e) {
    message(paste("Error saving", filename, ":", e$message))
    return(FALSE)
  })
}

# Save the full resolution version
save_with_ragg(
  final_map,
  file.path(output_path, "manila_rivers_masterpiece.png"),
  width = publication_config$width, 
  height = publication_config$height,
  units = publication_config$units,
  res = publication_config$dpi
)

# Removed dated copy to keep a single output file

# Save river statistics for future reference
write_csv(river_stats, file.path(output_path, "river_statistics.csv"))


########################################################################
########################################################################

# =========================================================================
# MANILA ARG VISUALIZATION - WITH SAMPLE METADATA INTEGRATION
# =========================================================================
# Current Date and Time (UTC): 2025-06-15 16:26:46
# User: <github_user>
# =========================================================================

# Load additional libraries for ARG visualization
library(tidyr)
library(stringr)
library(ggalluvial)
library(patchwork)
library(viridis)  # For colorblind-friendly palettes
library(RColorBrewer)
has_ggnewscale <- requireNamespace("ggnewscale", quietly = TRUE)

# -------------------------------------------------------------
# 1. Load and process both ARG data and sample metadata
# -------------------------------------------------------------

########################################################################
# Use ARGs-OAP outputs instead of DeepARG
# We'll aggregate per-sample ARG type counts from arg_oap_work/samples,
# merging across any .part_ shards to get sample-level totals.
########################################################################

# Helper to load ARGs-OAP per-sample ARG type counts (merged across shards)
load_args_oap_long <- function(samples_root = file.path(config$WORK_DIR, "arg_oap_work", "samples")) {
  if (!dir.exists(samples_root)) {
    stop("ARGs-OAP samples directory not found: ", samples_root)
  }

  sample_dirs <- list.dirs(samples_root, full.names = TRUE, recursive = FALSE)
  if (length(sample_dirs) == 0) {
    stop("No sample directories found under ", samples_root)
  }

  # Accept both merged sample dirs and shard dirs ending with .part_XXX
  # We'll read unnormalized_count.type.txt and sum across all numeric columns.
  all_entries <- list()
  for (sd in sample_dirs) {
    # If this is a shard, keep for merging by stripping suffix
    sample_code <- basename(sd)
    # Strip shard suffix and sequencing replicate suffix to match metadata SAMPLE CODE
    sample_code <- sub("\\.part_.*$", "", sample_code)
    sample_code <- sub("_S\\d+$", "", sample_code)
    f <- file.path(sd, "unnormalized_count.type.txt")
    if (!file.exists(f)) next
    suppressWarnings({
      dt <- try(readr::read_tsv(f, show_col_types = FALSE), silent = TRUE)
    })
    if (inherits(dt, "try-error") || is.null(dt) || nrow(dt) == 0) next
    # First column is ARG type label; sum numeric columns across the row
    first_col <- names(dt)[1]
    num_cols <- names(dt)[sapply(dt, is.numeric)]
    num_cols <- setdiff(num_cols, first_col)
    if (length(num_cols) == 0) {
      # try to coerce remaining columns (except first) to numeric defensively
      num_cols <- setdiff(names(dt), first_col)
    }
    suppressWarnings({
      row_sum <- rowSums(sapply(dt[num_cols], as.numeric), na.rm = TRUE)
    })
    tib <- tibble(
      sample_code = sample_code,
      antibiotic_class = dt[[first_col]],
      abundance = as.numeric(row_sum)
    )
    all_entries[[length(all_entries) + 1]] <- tib
  }

  if (length(all_entries) == 0) {
    stop("Found no ARGs-OAP type count files (unnormalized_count.type.txt)")
  }

  long_df <- bind_rows(all_entries) %>%
    group_by(sample_code, antibiotic_class) %>%
    summarize(abundance = sum(abundance, na.rm = TRUE), .groups = "drop")

  # Clean class labels a bit
  long_df$antibiotic_class <- stringr::str_trim(long_df$antibiotic_class)
  long_df
}

# Load ARGs-OAP long-format data
processed_args <- load_args_oap_long()

# Read sample metadata
sample_metadata_file <- "PROJECT DATA MASTERLIST - PROJECT Y1 DATA.tsv"
sample_metadata <- read_tsv(sample_metadata_file, show_col_types = FALSE)

# Clean and prepare sample metadata
metadata_clean <- sample_metadata %>%
  # Select relevant columns
  select(`SAMPLE CODE`, `SAMPLE DESCRIPTION`, `SAMPLE TYPE`, LONGITUDE, LATITUDE) %>%
  mutate(`SAMPLE CODE` = sub("_S\\d+$", "", `SAMPLE CODE`)) %>%
  # Create simplified sample type categories for visualization
  mutate(
    sample_type_simple = case_when(
      grepl("untreated", `SAMPLE TYPE`, ignore.case = TRUE) ~ "Untreated",
      grepl("treated", `SAMPLE TYPE`, ignore.case = TRUE) ~ "Treated",
      grepl("river|stream", `SAMPLE TYPE`, ignore.case = TRUE) ~ "River/Stream",
      grepl("bay|sea|ocean", `SAMPLE TYPE`, ignore.case = TRUE) ~ "Marine",
      TRUE ~ "Other"
    )
  )

# processed_args already contains: sample_code, antibiotic_class, abundance

# Merge ARG data with sample metadata
merged_data <- processed_args %>%
  left_join(metadata_clean, by = c("sample_code" = "SAMPLE CODE"))

# Summarize by antibiotic class, sample, and sample type
class_summary <- merged_data %>%
  group_by(antibiotic_class, sample_code, `SAMPLE DESCRIPTION`, sample_type_simple) %>%
  summarize(total_abundance = sum(abundance), .groups = "drop") %>%
  # Filter out very low abundance classes for clarity
  group_by(antibiotic_class) %>%
  mutate(class_total = sum(total_abundance)) %>%
  ungroup() %>%
  filter(class_total > 0) # Remove classes with zero abundance

# Get top 8 antibiotic classes by total abundance
top_classes <- class_summary %>%
  group_by(antibiotic_class) %>%
  summarize(total = sum(total_abundance)) %>%
  arrange(desc(total)) %>%
  head(8) %>%
  pull(antibiotic_class)

# Filter data to top classes
top_class_data <- class_summary %>%
  filter(antibiotic_class %in% top_classes)

# -------------------------------------------------------------
# 2. Create visual style and color palettes
# -------------------------------------------------------------

# Using a blue palette to match your river systems for ARG classes
class_palette <- viridis::mako(8)
names(class_palette) <- top_classes

# Color palette for sample types - using complementary colors to your map
sample_type_palette <- c(
  "Untreated" = "#d62728",  # Red for untreated
  "Treated" = "#2ca02c",    # Green for treated
  "River/Stream" = "#1f77b4", # Blue for river/stream (matching your river color)
  "Marine" = "#17becf",     # Light blue for marine
  "Other" = "#7f7f7f"       # Gray for other
)

 # Removed duplicated non-map ARG figures per request

# (Removed legacy create_arg_flow_map variant to avoid collisions)

if (isTRUE(config$GENERATE_ARG_FLOW_SPAGHETTI)) {
  arg_flow_map <- create_arg_flow_map_spaghetti(
    sampling_points = sampling_points,
    processed_args = processed_args,
    main_map = p_main,
    original_bbox = processed_data$bbox
  )
  ggsave(file.path(output_path, "manila_arg_spaghetti.png"), arg_flow_map,
         width = publication_config$width * 1.3, height = publication_config$height,
         units = publication_config$units, dpi = publication_config$dpi)
}

# (Removed duplicate library() imports)

create_arg_flow_map_dendro <- function(sampling_points, processed_args, main_map, original_bbox) {
  # Build processed ARG data from ARGs-OAP loader
  processed_args <- processed_args %>%
    group_by(sample_code, antibiotic_class) %>%
    summarize(total_abundance = sum(abundance, na.rm = TRUE), .groups = "drop")
  
  # Top 8 classes
  top_classes_data <- processed_args %>%
    group_by(antibiotic_class) %>%
    summarize(total_abundance = sum(total_abundance)) %>%
    arrange(desc(total_abundance)) %>%
    head(8)
  top_classes <- top_classes_data$antibiotic_class
  
  # Sample coordinates
  sample_coords <- data.frame(sample_id = sub("_S\\d+$", "", sampling_points$`SAMPLE CODE`), stringsAsFactors = FALSE)
  if (inherits(sampling_points, "sf")) {
    coords <- st_coordinates(sampling_points)
    sample_coords$longitude <- coords[,1]
    sample_coords$latitude <- coords[,2]
  }
  
  # Merge ARGs with coordinates
  spatial_args <- processed_args %>%
    filter(antibiotic_class %in% top_classes) %>%
    left_join(sample_coords, by = c("sample_code" = "sample_id"))
  
  # Bounding box and dimensions
  x_min <- original_bbox["xmin"]
  x_max <- original_bbox["xmax"]
  y_min <- original_bbox["ymin"]
  y_max <- original_bbox["ymax"]
  width <- x_max - x_min
  height <- y_max - y_min
  
  # Color palette
  class_colors <- c(
    "#1f77b4", "#d62728", "#2ca02c", "#9467bd",
    "#8c564b", "#e377c2", "#7f7f7f", "#17becf"
  )
  names(class_colors) <- top_classes
  
  # Class node positions
  class_nodes <- data.frame(
    id = top_classes,
    label = top_classes,
    x = rep(x_min - width * 0.3, length(top_classes)),
    y = seq(from = y_min + height * 0.15, to = y_max - height * 0.15, length.out = length(top_classes)),
    total_abundance = top_classes_data$total_abundance,
    stringsAsFactors = FALSE
  )
  
  # Prepare edge connections
  connections <- spatial_args %>%
    select(antibiotic_class, sample_code, longitude, latitude, total_abundance) %>%
    distinct()
  
  all_layers <- list()
  
  for (i in 1:nrow(class_nodes)) {
    class_id <- class_nodes$id[i]
    class_x <- class_nodes$x[i]
    class_y <- class_nodes$y[i]
    
    class_samples <- connections %>%
      filter(antibiotic_class == class_id) %>%
      drop_na(longitude, latitude, sample_code)
    
    if (nrow(class_samples) == 0) next
    
    sample_node_names <- paste0(class_id, "_", class_samples$sample_code)
    
    nodes <- tibble(
      name = c(class_id, sample_node_names),
      x = c(class_x, class_samples$longitude),
      y = c(class_y, class_samples$latitude)
    )
    
    # Map names to numeric indices
    name_to_index <- setNames(seq_len(nrow(nodes)), nodes$name)
    
    edges <- tibble(
      from = name_to_index[class_id],
      to = name_to_index[sample_node_names],
      weight = class_samples$total_abundance
    )
    
    # Create graph with x/y as node attributes
    graph <- tbl_graph(nodes = nodes, edges = edges, directed = TRUE) %>%
      activate(nodes) %>%
      mutate(x = x, y = y)
    
    # Use the graph directly with manual layout
    dendro_plot <- ggraph(graph, layout = "manual", x = x, y = y) +
      geom_edge_link(
        aes(width = weight),
        color = class_colors[[class_id]],
        alpha = 0.4,
        show.legend = FALSE
      )
    
    all_layers <- c(all_layers, dendro_plot$layers)
  }
  
  # Base map cleanup
  final_map <- main_map +
    theme(
      legend.position = "none",
      plot.title = element_blank(),
      plot.subtitle = element_blank()
    )
  
  # Sample points
  sample_points <- geom_point(
    data = sample_coords,
    aes(x = longitude, y = latitude),
    color = "black",
    size = 2,
    alpha = 0.7
  )
  
  # Class segment bars
  class_segments <- geom_segment(
    data = class_nodes,
    aes(
      x = x,
      xend = x + total_abundance / max(class_nodes$total_abundance) * width * 0.03,
      y = y,
      yend = y,
      color = label
    ),
    size = 5,
    lineend = "round"
  )
  
  # Class labels
  class_labels <- geom_text(
    data = class_nodes,
    aes(
      x = x - width * 0.01,
      y = y,
      label = label,
      color = label
    ),
    hjust = 1,
    size = 3.5,
    fontface = "bold"
  )
  
  # Combine layers
  combined_map <- final_map +
    all_layers +
    sample_points +
    class_segments +
    class_labels +
  scale_color_manual(values = class_colors, guide = "none") +
    scale_edge_color_manual(values = class_colors) +
    scale_edge_width(range = c(0.1, 1.0)) +
    coord_sf(
      xlim = c(x_min - width * 0.5, x_max),
      ylim = c(y_min, y_max),
      expand = FALSE
    )
  
  return(combined_map)
}


if (isTRUE(config$GENERATE_ARG_FLOW_DENDRO)) {
  arg_flow_map <- create_arg_flow_map_dendro(
    sampling_points = sampling_points,
    processed_args = processed_args,
    main_map = p_main,
    original_bbox = processed_data$bbox
  )
  ggsave(file.path(output_path, "manila_arg_dendro.png"), arg_flow_map,
         width = publication_config$width * 1.6, height = publication_config$height,
         units = publication_config$units, dpi = publication_config$dpi)
}

# =========================================================================
# CLEAN ARG FLOW MAP (Right-side panel, simplified palette, less clutter)
# =========================================================================
# Purpose: A clearer spatial flow visualization with class panel on the right,
#          fewer, bolder colors, and smooth, readable flow lines.
# Output: output/manila_arg_flow_clean.png

# Helper: generate sigmoid-like curve points between two coordinates
sigmoid_curve_points <- function(x1, y1, x2, y2, n = 100, smooth = 0.25) {
  point <- seq_len(n)
  sig <- 1 / (1 + exp(-smooth * (point - (n + 1) / 2)))
  tibble(
    # Move right (or left) mostly linearly at the start
    x = x1 + (point - 1) * (x2 - x1) / (n - 1),
    # Curve up/down later using sigmoid progression on y
    y = y1 + (y2 - y1) * sig
  )
}




# =========================================================================
# NEW: MASTERPIECE WITHOUT INSET + BUBBLE PLOTS OVERLAID
# =========================================================================
# Creates a single map (no inset) using the base masterpiece map (p_main)
# and overlays the per-site ARG class bubbles (same logic as flow map),
# without drawing any flow lines or left-side panels.
create_masterpiece_with_bubbles <- function(main_map, processed_args, sampling_points, max_classes = 12) {
  # Prepare per-sample totals and top classes
  args_collapsed <- processed_args %>%
    group_by(sample_code, antibiotic_class) %>%
    summarize(total_abundance = sum(abundance, na.rm = TRUE), .groups = "drop")

  sample_totals <- args_collapsed %>%
    group_by(sample_code) %>%
    summarize(total_ab = sum(total_abundance, na.rm = TRUE), .groups = "drop")

  top_classes <- args_collapsed %>%
    group_by(antibiotic_class) %>%
    summarize(total = sum(total_abundance, na.rm = TRUE)) %>%
    arrange(desc(total)) %>%
    slice_head(n = max_classes) %>%
    pull(antibiotic_class)

  # Sample coordinates
  sample_coords <- tibble(sample_id = sub("_S\\d+$", "", sampling_points$`SAMPLE CODE`, perl = TRUE))
  if (inherits(sampling_points, "sf")) {
    coords <- st_coordinates(sampling_points)
    sample_coords$longitude <- coords[, 1]
    sample_coords$latitude <- coords[, 2]
  }

  # Per-site per-class abundance with coordinates (keep only >0)
  site_class <- args_collapsed %>%
    group_by(sample_code, antibiotic_class) %>%
    summarize(ab = sum(total_abundance, na.rm = TRUE), .groups = "drop") %>%
    left_join(sample_coords, by = c("sample_code" = "sample_id")) %>%
    filter(!is.na(longitude) & !is.na(latitude) & ab > 0)

  # Take top 6 classes per site
  site_class_top6 <- site_class %>%
    arrange(sample_code, desc(ab)) %>%
    group_by(sample_code) %>% slice_head(n = 6) %>% ungroup() %>%
    transmute(sample_code, antibiotic_class, lon = longitude, lat = latitude, ab)

  # Set palette (same citystat_core12 from flow maps)
  citystat_core12 <- c(
    Navy      = "#233B5D",
    Blue      = "#2F6DA8",
    DeepTeal  = "#1C7C7D",
    Cyan      = "#17BEBB",
    Forest    = "#2E7D32",
    Olive     = "#7A8F30",
    Mustard   = "#C7A41A",
    Orange    = "#E07A2D",
    Vermilion = "#D0432B",
    Crimson   = "#B01E2F",
    Plum      = "#7A3E9D",
    Indigo    = "#3B4BA3"
  )
  pal <- unname(citystat_core12[seq_len(min(length(citystat_core12), length(top_classes)))])
  class_colors <- setNames(pal, top_classes[seq_along(pal)])
  class_colors_ext <- class_colors
  class_colors_ext["Other"] <- "#8C9392"

  # Determine bbox width/height from existing coord of main_map if possible; fallback to data bbox
  # We'll infer from processed_data$bbox in outer scope if available
  bbox <- tryCatch(processed_data$bbox, error = function(e) NULL)
  if (is.null(bbox)) {
    # Fallback: compute from points
    bb <- st_bbox(sampling_points)
    bbox <- c(xmin = bb[[1]], ymin = bb[[2]], xmax = bb[[3]], ymax = bb[[4]])
  }
  x_min <- bbox["xmin"]; x_max <- bbox["xmax"]
  y_min <- bbox["ymin"]; y_max <- bbox["ymax"]
  width <- x_max - x_min; height <- y_max - y_min

  # Build jittered bubbles around sites, with size scaling
  set.seed(42)
  bubble_df <- site_class_top6 %>%
    mutate(
      bubble_class = ifelse(antibiotic_class %in% top_classes, antibiotic_class, "Other"),
      r_max_m = if (!is.null(config$FLOW_JITTER_REL)) config$FLOW_JITTER_REL * (111320 * (width)) else 560,
      theta = runif(n(), 0, 2*pi),
      r = sqrt(runif(n())) * r_max_m,
      dx_m = r * cos(theta),
      dy_m = r * sin(theta),
      lat_rad = lat * pi / 180,
      bx = lon + dx_m / (111320 * cos(lat_rad)),
      by = lat + dy_m / 111320
    ) %>%
    select(-r_max_m, -theta, -r, -dx_m, -dy_m, -lat_rad)

  # Conservative floor so small values are visible
  floor_val <- tryCatch(stats::quantile(bubble_df$ab[bubble_df$ab > 0], 0.15, na.rm = TRUE), error = function(e) NA_real_)
  if (!is.finite(floor_val) || floor_val <= 0) floor_val <- 1
  bubble_df <- bubble_df %>% mutate(size_val = pmax(ab, floor_val))

  # Compose final: hide river color legend, keep bubble fill legend
  final <- main_map +
    guides(color = "none", size = "none") +
    geom_point(
      data = bubble_df,
      aes(x = bx, y = by, fill = bubble_class, size = size_val),
      shape = 21, alpha = 0.45, stroke = 0.35, color = alpha("black", 0.25)
    ) +
    scale_fill_manual(values = class_colors_ext, name = "ARG Class") +
    scale_size_area(max_size = 15, name = "Abundance") +
    theme(legend.position = "right")

  return(final)
}

# Build and save the new single-map variant with bubbles
masterpiece_bubbles <- create_masterpiece_with_bubbles(
  main_map = p_main,
  processed_args = processed_args,
  sampling_points = sampling_points,
  max_classes = 12
)

save_with_ragg(
  masterpiece_bubbles,
  file.path(output_path, "manila_rivers_masterpiece_bubbles.png"),
  width = publication_config$width,
  height = publication_config$height,
  units = publication_config$units,
  res = publication_config$dpi
)







# bivariate_map_ph.R
# Fully adaptable bivariate + univariate mapping with ggplot2/sf (PH-ready)
# Gerald edition: robust quantiles, legend, optional relief, optional simplification

suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(terra)        # hillshade / raster ops (optional)
  library(cowplot)      # combine map + legend
  library(scales)
})

# =========================
# ========== INPUTS =======
# =========================
# Polygons (any admin level): .gpkg, .shp, .geojson, etc.
# Must contain a stable ID that also exists in your CSV
POLY_PATH <- "input/philippine_polys.gpkg"   # e.g., PSA/PhilGIS admin boundaries
POLY_LAYER <- NULL                           # for gpkg specify layer name; NULL = auto
ID_COL    <- "mun_code"                      # change to your join key (e.g., "psgc", "prov_code", etc.)

# Thematic data (two variables to map)
DATA_CSV  <- "input/data.csv"                # columns: <id_col>, var_x, var_y (names below)
VAR_X     <- "mean_income"                   # shown on bivariate legend x-axis (→ increasing)
VAR_Y     <- "gini"                          # shown on bivariate legend y-axis (↑ increasing)

# (Optional) Relief raster covering the same extent (elevation in meters works best)
RELIEF_RASTER <- "input/philippines_dem.tif" # set to NULL if none
USE_RELIEF <- file.exists(RELIEF_RASTER)

# (Optional) Mask polygons to a water/land mask (coastlines). Usually not needed if polys are clean.
# COAST_PATH <- "input/coastline_buffer.gpkg" # not required; set NULL if not used
COAST_PATH <- NULL

# (Optional) Simplify polygons for speed (TRUE recommended for national maps)
SIMPLIFY <- TRUE
SIMPLIFY_KEEP <- 0.05      # keep 5% of points (tweak if too angular)
SIMPLIFY_DROPS <- TRUE

# Output directory
OUTDIR <- "output/maps"
dir.create(OUTDIR, recursive = TRUE, showWarnings = FALSE)

# =========================
# ====== HELPERS ==========
# =========================

read_polys <- function(path, layer = NULL) {
  # Reads vector and standardizes CRS to WGS84 (EPSG:4326).
  if (!file.exists(path)) stop("Polygon file not found: ", path)
  g <- if (is.null(layer)) st_read(path, quiet = TRUE) else st_read(path, layer = layer, quiet = TRUE)
  if (is.na(st_crs(g))) stop("Polygons have no CRS; set CRS before mapping.")
  g <- st_make_valid(g)
  g <- st_transform(g, 4326)
  g
}

maybe_simplify <- function(g, keep = 0.05, drops = TRUE) {
  if (!SIMPLIFY) return(g)
  message("Simplifying geometries (keep=", keep, ")…")
  st_simplify(g, dTolerance = 0.0) |>
    lwgeom::lwgeom_make_valid() |> # optional if lwgeom installed; skip if not
    st_cast("MULTIPOLYGON", warn = FALSE) |>
    st_simplify(preserveTopology = TRUE, dTolerance = 0) -> gx
  # st_simplify doesn't have keep %, so use rmapshaper if available for high-speed:
  if (requireNamespace("rmapshaper", quietly = TRUE)) {
    gx <- rmapshaper::ms_simplify(gx, keep = keep, keep_shapes = TRUE)
  }
  if (drops) gx <- gx[!st_is_empty(gx), ]
  gx
}

# Build 3x3 bivariate palette (Joshua Stevens style). You can tweak base hues.
bivariate_palette <- function() {
  tibble(
    group = c("1 - 1","2 - 1","3 - 1","1 - 2","2 - 2","3 - 2","1 - 3","2 - 3","3 - 3"),
    fill  = c("#CABED0","#BC7C8F","#AE3A4E","#89A1C8","#806A8A","#77324C","#4885C1","#435786","#3F2949")
  )
}

# Quantile classifier (3 bins each by default)
bivariate_classify <- function(df, x, y, n = 3) {
  xv <- df[[x]]
  yv <- df[[y]]
  qx <- quantile(xv, probs = seq(0,1,length.out = n + 1), na.rm = TRUE)
  qy <- quantile(yv, probs = seq(0,1,length.out = n + 1), na.rm = TRUE)

  dplyr::mutate(df,
    x_q = cut(.data[[x]], breaks = qx, include.lowest = TRUE, right = TRUE),
    y_q = cut(.data[[y]], breaks = qy, include.lowest = TRUE, right = TRUE),
    group = paste(as.integer(y_q), "-", as.integer(x_q)) # y on rows, x on cols
  )
}

# Univariate class labels for legend (k format)
make_labels_from_breaks <- function(breaks) {
  map_chr(seq_len(length(breaks) - 1), \(i) {
    paste0(number(breaks[i], accuracy = 1, big.mark = ","), " – ",
           number(breaks[i+1], accuracy = 1, big.mark = ","))
  })
}

# Optional hillshade from elevation raster
make_hillshade_df <- function(r_path, mask_geom = NULL) {
  r <- rast(r_path)
  if (!is.null(mask_geom)) {
    r <- terra::mask(r, vect(mask_geom))
  }
  # Compute hillshade: need slope & aspect
  slope  <- terrain(r, v = "slope", unit = "radians")
  aspect <- terrain(r, v = "aspect", unit = "radians")
  hs <- shade(slope, aspect, angle = 40, direction = 315, normalize = TRUE) # 0..1
  as.data.frame(hs, xy = TRUE, na.rm = FALSE) |>
    rename(value = 3) # third column is raster values
}

theme_map <- function(base_family = NULL, bg = "#f5f5f2", grid = "#dbdbd9", text_col = "#4e4d47") {
  theme_minimal(base_family = base_family) +
    theme(
      text = element_text(color = text_col),
      axis.title = element_blank(),
      axis.text = element_blank(),
      panel.grid.major = element_line(color = grid, linewidth = 0.2),
      panel.grid.minor = element_blank(),
      panel.background = element_rect(fill = bg, color = NA),
      plot.background  = element_rect(fill = bg, color = NA),
      legend.background= element_rect(fill = bg, color = NA),
      plot.margin = margin(10, 10, 10, 10)
    )
}

# =========================
# ========== LOAD =========
# =========================
polys <- read_polys(POLY_PATH, POLY_LAYER)
if (!(ID_COL %in% names(polys))) stop("ID_COL not found in polygons: ", ID_COL)

dat <- read_csv(DATA_CSV, show_col_types = FALSE)
if (!(ID_COL %in% names(dat))) stop("ID_COL not found in data: ", ID_COL)
if (!(VAR_X %in% names(dat))) stop("VAR_X not found in data: ", VAR_X)
if (!(VAR_Y %in% names(dat))) stop("VAR_Y not found in data: ", VAR_Y)

# Join
g <- polys |> left_join(dat, by = setNames(ID_COL, ID_COL))
if (any(!is.finite(g[[VAR_X]]) & !is.na(g[[VAR_X]]))) warning(VAR_X, ": non-finite values present.")
if (any(!is.finite(g[[VAR_Y]]) & !is.na(g[[VAR_Y]]))) warning(VAR_Y, ": non-finite values present.")

# Optional mask to coast (rarely needed if polygons are already land-only)
if (!is.null(COAST_PATH) && file.exists(COAST_PATH)) {
  coast <- st_read(COAST_PATH, quiet = TRUE) |> st_transform(4326)
  g <- st_intersection(g, coast)
}

# Optional simplify
if (SIMPLIFY) {
  if (!requireNamespace("lwgeom", quietly = TRUE)) message("Tip: install.packages('lwgeom') for more robust simplification.")
  g <- maybe_simplify(g, keep = SIMPLIFY_KEEP, drops = SIMPLIFY_DROPS)
}

# Build hillshade if available
hs_df <- NULL
if (USE_RELIEF) {
  message("Making hillshade…")
  hs_df <- make_hillshade_df(RELIEF_RASTER, mask_geom = st_union(st_geometry(g)))
}

# =========================
# ===== UNIVARIATE MAP ====
# =========================
make_univariate <- function(g, var, n = 6, title = "Univariate map", subtitle = NULL, caption = NULL) {
  vals <- g[[var]]
  brks <- quantile(vals, probs = seq(0,1,length.out = n + 1), na.rm = TRUE)
  labs <- make_labels_from_breaks(brks)

  g2 <- g |>
    mutate(class = cut(.data[[var]], breaks = brks, include.lowest = TRUE, labels = labs, right = TRUE))

  p <- ggplot() +
    {
      if (!is.null(hs_df)) {
        geom_raster(data = hs_df, aes(x = x, y = y, alpha = value), inherit.aes = FALSE) +
          scale_alpha(name = NULL, range = c(0.35, 0), guide = "none")
      }
    } +
    geom_sf(data = g2, aes(fill = class), color = "white", linewidth = 0.1) +
    scale_fill_viridis_d(name = var, option = "magma", direction = 1, na.value = "grey85", guide = guide_legend(reverse = TRUE)) +
    labs(title = title, subtitle = subtitle, caption = caption) +
    theme_map()
  p
}

p_uni <- make_univariate(
  g, VAR_X, n = 6,
  title = "TARGET_COUNTRY — Univariate map",
  subtitle = paste0(VAR_X, " (quantile classes)"),
  caption = "Data source: user-provided. Map: ggplot2/sf."
)
ggsave(file.path(OUTDIR, "univariate.png"), p_uni, width = 10, height = 8, dpi = 300)

# =========================
# ===== BIVARIATE MAP =====
# =========================
pal_tbl <- bivariate_palette()

g_bi <- g |>
  bivariate_classify(VAR_X, VAR_Y, n = 3) |>
  left_join(pal_tbl, by = "group")  # adds hex in 'fill'

# Legend (3x3 tiles)
legend_df <- pal_tbl |>
  separate(group, into = c("qy","qx"), sep = " - ", convert = TRUE)

p_leg <- ggplot(legend_df, aes(x = qx, y = qy, fill = fill)) +
  geom_tile() +
  scale_fill_identity() +
  scale_x_continuous(breaks = 1:3, labels = c("low", "mid", "high")) +
  scale_y_continuous(breaks = 1:3, labels = c("low", "mid", "high")) +
  labs(x = paste0("Higher ", VAR_X, " ⟶"), y = paste0("Higher ", VAR_Y, " ⟶")) +
  coord_fixed() +
  theme_map() +
  theme(axis.title = element_text(size = 8), axis.text = element_text(size = 7))

# Map
p_bi <- ggplot() +
  {
    if (!is.null(hs_df)) {
      geom_raster(data = hs_df, aes(x = x, y = y, alpha = value), inherit.aes = FALSE) +
        scale_alpha(name = NULL, range = c(0.35, 0), guide = "none")
    }
  } +
  geom_sf(data = g_bi, aes(fill = fill), color = "white", linewidth = 0.08) +
  scale_fill_identity() +
  labs(
    title = "TARGET_COUNTRY — Bivariate map",
    subtitle = paste0(VAR_X, " (x) vs ", VAR_Y, " (y) — 3×3 quantiles"),
    caption = "Data source: user-provided. Palette: Joshua Stevens style."
  ) +
  theme_map()

# Compose map + legend
p_final <- ggdraw() +
  draw_plot(p_bi, 0, 0, 1, 1) +
  draw_plot(p_leg, 0.05, 0.06, 0.22, 0.22)

ggsave(file.path(OUTDIR, "bivariate.png"), p_final, width = 10, height = 8, dpi = 300)

message("Saved: ", file.path(OUTDIR, "univariate.png"), " and ", file.path(OUTDIR, "bivariate.png"))
