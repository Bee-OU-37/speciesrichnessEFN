#!/usr/bin/env Rscript

# Reproducible raster workflow for applying crop-specific reference rasters to
# land-use polygons. Run from the project root:
#
#   Rscript update_landuse_scenario.R
#
# Expected layout:
#   data/raw-data/  Original base maps, crop samples, and shapefile components
#   data/output/    One edited raster per configured base map
#
# Required R packages: terra and sf
# Install once with: install.packages(c("terra", "sf"))
#
# Edit `scenario` below to add/remove base maps or change crop sample mappings.
# Each map is processed independently in the same scenario. A crop type without
# a sample for a particular map is left unchanged on that map.

suppressPackageStartupMessages({
  if (!requireNamespace("terra", quietly = TRUE)) {
    stop("Package 'terra' is required. Install it with install.packages('terra').")
  }
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("Package 'sf' is required. Install it with install.packages('sf').")
  }
})

raw_dir <- file.path("data", "raw-data")
output_dir <- file.path("data", "output")

# One scenario can update several map types. Paths are relative to data/raw-data.
# Samples must have the same number of bands as the corresponding base map and
# the same CRS and band count. The output keeps each base map's original grid;
# samples are tiled at their own pixel size and sampled onto that grid.
scenario <- list(
  name = "deBoeije",
  polygons = "deBoeije_landuse.shp",
  crop_field = "crop_type",
  overlap_priority = c("row of woody plants"),
  maps = list(
    NDVI = list(
      base = "NDVI_clipped.tif",
      output = "NDVI_deBoeije_crop_types.tif",
      samples = c(
        "overige groenten" = "NDVI_community_garden.tif",
        "maize" = "NDVI_maize.tif",
        "pear" = "NDVI_pear.tif",
        "spelt" = "NDVI_spelt.tif",
        "row of woody plants" = "NDVI_woodrow.tif",
        "sweet cherry" = "NDVI_cherry.tif"
      )
    ),
    Infrared = list(
      base = "Infrared_deBoeije.tif",
      output = "Infrared_deBoeije_community_garden.tif",
      samples = c(
        "overige groenten" = "Infrared_community_garden.tif"
      )
    ),
    Google = list(
      base = "Google_satellite_deBoeije_outline.tif",
      output = "Google_satellite_deBoeije_community_garden.tif",
      samples = c(
        "overige groenten" = "Google_satellite_Community_garden.tif"
      )
    )
  )
)

fail_if_missing <- function(paths, description) {
  missing <- paths[!file.exists(paths)]
  if (length(missing)) {
    stop(
      description, " file(s) not found:\n  ",
      paste(missing, collapse = "\n  "),
      call. = FALSE
    )
  }
}

normalize_axis_delta <- function(target_axis, sample_axis) {
  # Crop axes are undirected, so the smallest turn is in [-90, 90) degrees.
  ((target_axis - sample_axis + pi / 2) %% pi) - pi / 2
}

polygon_long_axis <- function(feature) {
  coordinates <- sf::st_coordinates(sf::st_geometry(feature))
  points <- unique(coordinates[, c("X", "Y"), drop = FALSE])
  if (nrow(points) < 3L) {
    stop("A crop polygon has fewer than three unique vertices.", call. = FALSE)
  }

  hull <- points[chull(points[, 1], points[, 2]), , drop = FALSE]
  if (nrow(hull) < 3L) {
    stop("Could not calculate a polygon's long axis.", call. = FALSE)
  }

  best_area <- Inf
  best_axis <- NA_real_
  for (i in seq_len(nrow(hull))) {
    next_i <- if (i == nrow(hull)) 1L else i + 1L
    edge <- hull[next_i, ] - hull[i, ]
    edge_axis <- atan2(edge[2], edge[1])
    cos_a <- cos(edge_axis)
    sin_a <- sin(edge_axis)
    along <- points[, 1] * cos_a + points[, 2] * sin_a
    across <- -points[, 1] * sin_a + points[, 2] * cos_a
    along_range <- diff(range(along))
    across_range <- diff(range(across))
    area <- along_range * across_range

    if (area < best_area) {
      best_area <- area
      best_axis <- if (along_range >= across_range) {
        edge_axis
      } else {
        edge_axis + pi / 2
      }
    }
  }
  best_axis
}

periodic_bilinear <- function(texture, column, row) {
  nrow_texture <- nrow(texture)
  ncol_texture <- ncol(texture)
  column_floor <- floor(column)
  row_floor <- floor(row)
  column_fraction <- column - column_floor
  row_fraction <- row - row_floor

  column_0 <- (column_floor %% ncol_texture) + 1L
  column_1 <- ((column_floor + 1) %% ncol_texture) + 1L
  row_0 <- (row_floor %% nrow_texture) + 1L
  row_1 <- ((row_floor + 1) %% nrow_texture) + 1L

  samples <- cbind(
    texture[cbind(row_0, column_0)],
    texture[cbind(row_0, column_1)],
    texture[cbind(row_1, column_0)],
    texture[cbind(row_1, column_1)]
  )
  weights <- cbind(
    (1 - column_fraction) * (1 - row_fraction),
    column_fraction * (1 - row_fraction),
    (1 - column_fraction) * row_fraction,
    column_fraction * row_fraction
  )

  valid <- is.finite(samples)
  weights[!valid] <- 0
  samples[!valid] <- 0
  weight_sum <- rowSums(weights)
  if (any(weight_sum == 0)) {
    stop(
      "The tiled crop sample has nodata gaps too large to interpolate.",
      call. = FALSE
    )
  }
  rowSums(samples * weights) / weight_sum
}

read_texture_band <- function(sample_raster, band) {
  values <- terra::values(sample_raster[[band]], mat = FALSE)
  matrix(
    as.numeric(values),
    nrow = terra::nrow(sample_raster),
    ncol = terra::ncol(sample_raster),
    byrow = TRUE
  )
}

tile_sample_into_polygon <- function(
  base_values,
  base_raster,
  feature,
  sample_path,
  sample_band_count,
  cells
) {
  sample_raster <- terra::rast(sample_path)
  if (terra::nlyr(sample_raster) != sample_band_count) {
    stop(
      "Band-count mismatch: base has ", sample_band_count,
      " band(s), but '", sample_path, "' has ",
      terra::nlyr(sample_raster), ".",
      call. = FALSE
    )
  }

  sample_crs <- sf::st_crs(terra::crs(sample_raster))
  base_crs <- sf::st_crs(terra::crs(base_raster))
  if (is.na(sample_crs) || is.na(base_crs)) {
    stop("Missing CRS in base map or sample: ", sample_path, call. = FALSE)
  }
  if (sample_crs != base_crs) {
    stop("CRS mismatch between base map and sample: ", sample_path, call. = FALSE)
  }

  sample_resolution <- terra::res(sample_raster)
  if (abs(sample_resolution[1] - sample_resolution[2]) > 1e-8) {
    stop("Crop samples must have square pixels: ", sample_path, call. = FALSE)
  }

  target_axis <- polygon_long_axis(feature)
  sample_axis <- if (terra::nrow(sample_raster) >= terra::ncol(sample_raster)) {
    pi / 2
  } else {
    0
  }
  rotation <- normalize_axis_delta(target_axis, sample_axis)

  center <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(feature)))[1, 1:2]
  xy <- terra::xyFromCell(base_raster[[1]], cells)
  dx <- xy[, 1] - center[1]
  dy <- xy[, 2] - center[2]
  # Use sample resolution for texture spacing; the output is still written on
  # the base map's grid, so its original pixel size is retained.
  pixel_size <- sample_resolution[1]

  sample_column <- (
    dx * cos(rotation) + dy * sin(rotation)
  ) / pixel_size + (terra::ncol(sample_raster) - 1) / 2
  sample_row <- (
    dx * sin(rotation) - dy * cos(rotation)
  ) / pixel_size + (terra::nrow(sample_raster) - 1) / 2

  output <- base_values
  for (band in seq_len(sample_band_count)) {
    texture <- read_texture_band(sample_raster, band)
    output[cells, band] <- periodic_bilinear(
      texture,
      sample_column,
      sample_row
    )
  }

  list(values = output, rotation_degrees = rotation * 180 / pi)
}

run_map <- function(map_name, map_config, polygons, crop_field, priority) {
  base_path <- file.path(raw_dir, map_config$base)
  output_path <- file.path(output_dir, map_config$output)
  sample_paths <- file.path(raw_dir, unname(map_config$samples))
  fail_if_missing(c(base_path, sample_paths), paste0(map_name, " input"))

  base_raster <- terra::rast(base_path)
  if (terra::nlyr(base_raster) < 1L) {
    stop("Base map has no bands: ", base_path, call. = FALSE)
  }
  polygon_crs <- sf::st_crs(polygons)
  base_crs <- sf::st_crs(terra::crs(base_raster))
  if (is.na(polygon_crs) || is.na(base_crs)) {
    stop("Missing CRS in polygons or base map: ", map_name, call. = FALSE)
  }
  if (polygon_crs != base_crs) {
    polygons <- sf::st_transform(polygons, base_crs)
  }

  base_values <- terra::values(base_raster, mat = TRUE)
  if (is.null(dim(base_values))) {
    base_values <- matrix(base_values, ncol = terra::nlyr(base_raster))
  }
  output_values <- base_values
  assigned <- logical(nrow(base_values))
  crop_types <- as.character(polygons[[crop_field]])
  sample_types <- names(map_config$samples)
  applicable <- unique(crop_types[crop_types %in% sample_types])

  # Apply ordinary crop types first; configured priority types are applied last.
  ordered_types <- c(setdiff(applicable, priority), intersect(priority, applicable))
  rotation_log <- list()

  for (crop_type in ordered_types) {
    feature_rows <- which(crop_types == crop_type)
    sample_path <- file.path(raw_dir, unname(map_config$samples[[crop_type]]))

    for (feature_index in feature_rows) {
      feature <- polygons[feature_index, , drop = FALSE]
      feature$.workflow_id <- 1
      mask <- terra::rasterize(
        terra::vect(feature),
        base_raster[[1]],
        field = ".workflow_id",
        background = NA
      )
      cells <- which(!is.na(terra::values(mask, mat = FALSE)))
      if (!length(cells)) {
        stop(
          "Polygon ", feature_index, " (", crop_type,
          ") does not intersect the base map: ", map_name,
          call. = FALSE
        )
      }

      tiled <- tile_sample_into_polygon(
        output_values,
        base_raster,
        feature,
        sample_path,
        terra::nlyr(base_raster),
        cells
      )
      output_values <- tiled$values
      assigned[cells] <- TRUE
      rotation_log[[length(rotation_log) + 1L]] <- data.frame(
        map = map_name,
        crop_type = crop_type,
        polygon = feature_index,
        rotation_degrees = round(tiled$rotation_degrees, 2),
        pixels = length(cells)
      )
    }
  }

  output_raster <- base_raster
  terra::values(output_raster) <- output_values
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  terra::writeRaster(output_raster, output_path, overwrite = TRUE)

  # Read-after-write checks catch truncated or mis-shaped outputs.
  check <- terra::rast(output_path)
  if (!identical(terra::dim(check), terra::dim(base_raster))) {
    stop("Output dimensions differ from the base map: ", output_path, call. = FALSE)
  }
  if (!isTRUE(all.equal(
    as.vector(terra::ext(check)),
    as.vector(terra::ext(base_raster)),
    tolerance = 0
  )) || !isTRUE(all.equal(
    terra::res(check),
    terra::res(base_raster),
    tolerance = 0
  ))) {
    stop("Output extent or resolution differs from the base map: ", output_path, call. = FALSE)
  }
  check_values <- terra::values(check, mat = TRUE)
  if (!isTRUE(all.equal(
    check_values[!assigned, , drop = FALSE],
    base_values[!assigned, , drop = FALSE],
    tolerance = 0,
    check.attributes = FALSE
  ))) {
    stop("Pixels outside mapped crop polygons changed: ", output_path, call. = FALSE)
  }

  message(
    map_name, ": wrote ", output_path, "; changed ",
    sum(assigned), " pixels across mapped crop polygons."
  )
  do.call(rbind, rotation_log)
}

main <- function() {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  polygon_path <- file.path(raw_dir, scenario$polygons)
  fail_if_missing(polygon_path, "Polygon")

  polygons <- sf::st_read(polygon_path, quiet = TRUE)
  if (!scenario$crop_field %in% names(polygons)) {
    stop(
      "Field '", scenario$crop_field,
      "' is missing from ", polygon_path, ".",
      call. = FALSE
    )
  }

  rotation_logs <- lapply(names(scenario$maps), function(map_name) {
    run_map(
      map_name,
      scenario$maps[[map_name]],
      polygons,
      scenario$crop_field,
      scenario$overlap_priority
    )
  })
  rotation_logs <- Filter(Negate(is.null), rotation_logs)
  if (length(rotation_logs)) {
    message("Rotation and coverage summary:")
    print(do.call(rbind, rotation_logs), row.names = FALSE)
  }
  message("Scenario '", scenario$name, "' completed.")
}

main()
