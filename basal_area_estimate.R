#!/usr/bin/env Rscript

parse_args <- function(args = commandArgs(trailingOnly = TRUE)) {
  named <- list()
  positional <- character()
  i <- 1

  while (i <= length(args)) {
    current <- args[[i]]

    if (current %in% c("--help", "-h")) {
      named[["help"]] <- "true"
      i <- i + 1
      next
    }

    if (startsWith(current, "--")) {
      trimmed <- substring(current, 3)
      if (!nzchar(trimmed)) {
        stop("Invalid empty option name")
      }

      split <- strsplit(trimmed, "=", fixed = TRUE)[[1]]
      key <- split[[1]]

      if (length(split) > 1) {
        value <- paste(split[-1], collapse = "=")
      } else if (i < length(args) && !startsWith(args[[i + 1]], "--")) {
        i <- i + 1
        value <- args[[i]]
      } else {
        value <- "true"
      }

      named[[key]] <- value
    } else {
      positional <- c(positional, current)
    }

    i <- i + 1
  }

  if (length(positional)) {
    named[[".positional"]] <- positional
  }

  named
}

usage <- function() {
  paste(
    "Usage:",
    "  Rscript basal_area_estimate.R [--input=FILE] [output options] [processing options]",
    "",
    "Input:",
    sprintf("  --input=FILE                         Input LAS/LAZ point cloud. Default: %s", DEFAULT_INPUT_LAS),
    "",
    "Outputs:",
    "  --dtm-out=FILE                       DTM output. .las/.laz writes a terrain point cloud; raster extensions write raster. Default: <input>_dtm.<las|laz>",
    "  --classified-out=FILE                Classified LAS/LAZ when classification runs. Default: <input>_classified.<las|laz>",
    "  --normalized-out=FILE                Height-normalized LAS/LAZ. Default: <input>_normalized.<las|laz>",
    "  --slice-narrow-out=FILE              1.25-1.35 m DBH slice. Default: <input>_dbh_1.25_1.35.<las|laz>",
    "  --slice-wide-out=FILE                1.20-1.40 m DBH slice. Default: <input>_dbh_1.20_1.40.<las|laz>",
    "  --stems-out=FILE                     Stem fit diagnostics CSV. Default: <input>_stems.csv",
    "  --polygons-out=FILE                  Detected basal-area polygons. Default: <input>_detected_basal_areas.gpkg",
    "  --summary-out=FILE                   Per-slice basal-area summary CSV. Default: <input>_basal_area_summary.csv",
    "  --output-dir=DIR                     Directory for default outputs. Default: input directory.",
    "",
    "Core options:",
    "  --dtm-resolution=NUM                 DTM cell size in XY units. Default: 0.5",
    "  --dtm-method=lower-envelope|classified-tin",
    "                                      DTM source. Default: lower-envelope",
    "  --dtm-lower-quantile=NUM             Raw-cell lower quantile for lower-envelope DTM. Default: 0.02",
    "  --dtm-min-cell-points=INT            Minimum raw points per lower-envelope DTM cell. Default: 3",
    "  --cluster-eps=NUM                    DBSCAN neighborhood radius in XY units. Default: 0.12",
    "  --cluster-min-points=INT             DBSCAN minimum points. Default: 8",
    "  --min-dbh=NUM                        Minimum plausible DBH in metres. Default: 0.03",
    "  --max-dbh=NUM                        Maximum plausible DBH in metres. Default: 2.0",
    "  --max-fit-rmse=NUM                   Maximum circle-fit RMSE in metres. Default: 0.05",
    "  --min-angular-coverage=NUM           Minimum fitted arc coverage in degrees. Default: 0",
    "",
    "Classification options:",
    "  --ground-class=INT                   Ground class. Default: 2",
    "  --vegetation-classes=LIST            Vegetation classes. Default: 3,4,5",
    "  --slice-class-filter=auto|vegetation|non-ground|all",
    "                                      Point classes used for DBH slices. Default: auto",
    "  --classify-if-needed=true|false      Run local classifier if no ground class exists. Default: false",
    "  --classification-method=dtm-height|trusted|csf|mcc",
    "                                      Classifier used by --classify-if-needed. Default: dtm-height with lower-envelope DTM, else trusted",
    "  --classification-noise-filter=true|false",
    "                                      Apply SOR noise filter during local classification. Default: true",
    "  --ground-recovery=true|false         Recover near-zero normalized points as ground. Default: false",
    "  --vegetation-ground-support-radius=NUM",
    "                                      Require low/medium vegetation to be near ground in XY; 0 disables. Default: 2.0",
    "  --expected-classified=auto|true|false Diagnostic intent only. Default: auto",
    "",
    "Other options:",
    "  --install-packages=true|false         Install missing R packages from configured R repos. Default: true",
    "  --overwrite=true|false                Overwrite outputs. Default: true",
    "  --export-rejected=true|false          Include rejected clusters in stems CSV. Default: true",
    "  --polygons-accepted-only=true|false   Write polygons only for accepted stems. Default: true",
    "  --polygon-segments=INT                Vertices per circular polygon. Default: 64",
    "  --read-select=STRING                  lidR readLAS select string. Default: xyzc, or xyzrnc when classifying",
    "  --max-fit-points=INT                  Deterministic cap per circle fit; 0 = all. Default: 5000",
    "  --fill-dtm-na=true|false              Fill NA DTM cells with local focal means. Default: false for lower-envelope, true for classified-tin",
    "  --dtm-fill-window=INT                 Odd focal window size for NA fill. Default: 5",
    "  --dtm-fill-max-iterations=INT         Max NA-fill passes. Default: 8",
    "",
    "Example:",
    "  Rscript basal_area_estimate.R --input=plot.las --dtm-out=plot_dtm.las --normalized-out=plot_norm.las --stems-out=stems.csv --summary-out=summary.csv",
    "",
    "Notes:",
    "  Basal area is estimated heuristically from DBSCAN clusters in breast-height slices.",
    "  Each accepted cluster is fit with an algebraic least-squares circle; DBH = 2 * radius.",
    "  If no ground-classified points exist, provide pre-classified input or use --classify-if-needed=true.",
    sep = "\n"
  )
}

LOCAL_CSF_SLOOP_SMOOTH <- TRUE
LOCAL_CSF_CLASS_THRESHOLD_M <- 1.0
LOCAL_CSF_CLOTH_RESOLUTION_M <- 2.0
LOCAL_CSF_RIGIDNESS <- 1L
LOCAL_CSF_ITERATIONS <- 500L
LOCAL_CSF_TIME_STEP <- 0.65
LOCAL_MCC_SCALE_M <- 1.5
LOCAL_MCC_CURVATURE_THRESHOLD <- 0.5
LOCAL_NORMALIZE_HEIGHT_ALGORITHM <- "tin"
LOCAL_NORMALIZE_HEIGHT_K <- 6L
LOCAL_NORMALIZE_HEIGHT_P <- 2
LOCAL_GROUND_RECOVERY_ENABLED <- FALSE
LOCAL_GROUND_RECOVERY_MIN_NORMALIZED_HEIGHT_M <- -0.1
LOCAL_GROUND_RECOVERY_MAX_NORMALIZED_HEIGHT_M <- 0.05
FINAL_GROUND_MIN_NORMALIZED_HEIGHT_M <- -0.10
FINAL_GROUND_MAX_NORMALIZED_HEIGHT_M <- 0.15
LOCAL_VEGETATION_GROUND_SUPPORT_RADIUS_M <- 2.0
LOCAL_VEGETATION_GROUND_SUPPORT_CELL_SIZE_M <- 0.5
LOCAL_EXTREME_Z_LOWER_QUANTILE <- 0.005
LOCAL_EXTREME_Z_LOWER_MARGIN_M <- 2.0
LOCAL_LOW_VEGETATION_MIN_HEIGHT_M <- 0.0
LOCAL_LOW_VEGETATION_MAX_HEIGHT_M <- 3.0
LOCAL_MEDIUM_VEGETATION_MIN_HEIGHT_M <- 3.0
LOCAL_MEDIUM_VEGETATION_MAX_HEIGHT_M <- 6.0
LOCAL_HIGH_VEGETATION_MIN_HEIGHT_M <- 6.0
LOCAL_SOR_NEIGHBORS <- 10L
LOCAL_SOR_MULTIPLIER <- 3.0
LOWER_ENVELOPE_DTM_METHOD <- "lower-envelope"
LOWER_ENVELOPE_DTM_QUANTILE <- 0.02
LOWER_ENVELOPE_DTM_MIN_CELL_POINTS <- 3L
DEFAULT_INPUT_LAS <- "2021-09-15-052857result_cropped.las"

ensure_pkg <- function(pkg, install_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    if (!install_packages) {
      stop(sprintf("Required R package '%s' is not installed. Re-run with --install-packages=true or install it manually.", pkg))
    }

    user_lib <- Sys.getenv("R_LIBS_USER")
    if (!nzchar(user_lib)) {
      r_minor <- strsplit(R.version$minor, ".", fixed = TRUE)[[1]][[1]]
      user_lib <- file.path(path.expand("~"), "R", sprintf("%s-library", R.version$platform), sprintf("%s.%s", R.version$major, r_minor))
    }
    dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
    .libPaths(unique(c(user_lib, .libPaths())))

    repos <- c(
      "r-lidar" = "https://r-lidar.r-universe.dev",
      CRAN = "https://cloud.r-project.org"
    )

    message(sprintf("Installing missing R package: %s", pkg))
    install.packages(pkg, lib = user_lib, repos = repos)
  }

  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
}

ensure_core_packages <- function(install_packages) {
  for (pkg in c("lidR", "terra", "sf", "data.table", "dbscan")) {
    ensure_pkg(pkg, install_packages)
  }
}

run_with_warning_context <- function(label, fn) {
  withCallingHandlers(
    fn(),
    warning = function(w) {
      message(sprintf("%s warning: %s", label, conditionMessage(w)))
      invokeRestart("muffleWarning")
    }
  )
}

parse_bool <- function(value, default = FALSE) {
  if (is.null(value)) {
    return(default)
  }

  normalized <- tolower(trimws(value))
  if (normalized %in% c("true", "t", "1", "yes", "y")) {
    return(TRUE)
  }
  if (normalized %in% c("false", "f", "0", "no", "n")) {
    return(FALSE)
  }

  stop(sprintf("Invalid boolean value: %s", value))
}

parse_number <- function(value, default, name, min_value = NULL, max_value = NULL) {
  if (is.null(value)) {
    value <- default
  }

  number <- suppressWarnings(as.numeric(value))
  if (!is.finite(number)) {
    stop(sprintf("--%s must be a finite number", name))
  }
  if (!is.null(min_value) && number < min_value) {
    stop(sprintf("--%s must be >= %s", name, min_value))
  }
  if (!is.null(max_value) && number > max_value) {
    stop(sprintf("--%s must be <= %s", name, max_value))
  }

  number
}

parse_integer <- function(value, default, name, min_value = NULL, max_value = NULL) {
  number <- parse_number(value, default, name, min_value, max_value)
  if (number != as.integer(number)) {
    stop(sprintf("--%s must be an integer", name))
  }

  as.integer(number)
}

parse_integer_list <- function(value, default, name) {
  if (is.null(value)) {
    value <- default
  }

  parts <- trimws(strsplit(value, ",", fixed = TRUE)[[1]])
  if (!length(parts) || any(!nzchar(parts))) {
    stop(sprintf("--%s must be a comma-separated integer list", name))
  }

  parsed <- suppressWarnings(as.integer(parts))
  if (any(is.na(parsed))) {
    stop(sprintf("--%s must be a comma-separated integer list", name))
  }

  parsed
}

parse_choice <- function(value, default, name, choices) {
  if (is.null(value)) {
    value <- default
  }

  normalized <- tolower(trimws(value))
  if (!(normalized %in% choices)) {
    stop(sprintf("--%s must be one of: %s", name, paste(choices, collapse = ", ")))
  }

  normalized
}

normalize_output_path <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

ensure_dir <- function(path) {
  if (!is.null(path) && nzchar(path) && path != ".") {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
  }
}

file_extension <- function(path) {
  tolower(tools::file_ext(path))
}

default_output_path <- function(input, output_dir, suffix, ext) {
  base <- tools::file_path_sans_ext(basename(input))
  file.path(output_dir, sprintf("%s%s.%s", base, suffix, ext))
}

resolve_output_path <- function(value, input, output_dir, suffix, ext) {
  if (is.null(value)) {
    return(normalize_output_path(default_output_path(input, output_dir, suffix, ext)))
  }

  normalize_output_path(value)
}

remove_las_sidecars <- function(path) {
  if (is.null(path) || !nzchar(path)) {
    return(invisible(NULL))
  }

  base <- tools::file_path_sans_ext(path)
  candidates <- c(
    paste0(base, ".lax"),
    paste0(base, ".lasx"),
    paste0(base, ".lay"),
    paste0(base, ".wdp"),
    paste0(path, ".aux.xml"),
    paste0(path, ".xml"),
    paste0(path, ".idx")
  )

  unlink(unique(candidates[file.exists(candidates)]), force = TRUE)
  invisible(NULL)
}

remove_vector_sidecars <- function(path) {
  if (is.null(path) || !nzchar(path)) {
    return(invisible(NULL))
  }

  ext <- file_extension(path)
  if (ext == "shp") {
    base <- tools::file_path_sans_ext(path)
    candidates <- paste0(base, c(".shp", ".shx", ".dbf", ".prj", ".cpg", ".qix", ".fix", ".sbn", ".sbx"))
    unlink(unique(candidates[file.exists(candidates)]), force = TRUE)
  } else if (file.exists(path)) {
    unlink(path, force = TRUE)
  }

  invisible(NULL)
}

prepare_output_file <- function(path, overwrite, sidecars = c("none", "las", "vector")) {
  sidecars <- match.arg(sidecars)

  if (file.exists(path) && !overwrite) {
    stop(sprintf("Output already exists and --overwrite=false: %s", path))
  }

  ensure_dir(dirname(path))

  if (overwrite) {
    if (sidecars == "las") {
      remove_las_sidecars(path)
    } else if (sidecars == "vector") {
      remove_vector_sidecars(path)
    } else if (file.exists(path)) {
      unlink(path, force = TRUE)
    }
  }
}

count_na_cells <- function(r) {
  value <- terra::global(is.na(r), "sum", na.rm = TRUE)[1, 1]
  as.numeric(value)
}

fill_dtm_na <- function(dtm, fill, window, max_iterations) {
  before <- count_na_cells(dtm)
  if (!fill || before == 0 || max_iterations == 0) {
    return(list(raster = dtm, before = before, after = before, iterations = 0))
  }

  if (window %% 2 == 0) {
    stop("--dtm-fill-window must be odd")
  }

  current <- dtm
  previous_na <- before
  iterations <- 0

  for (i in seq_len(max_iterations)) {
    focal_mean <- terra::focal(current, w = window, fun = "mean", na.policy = "only", na.rm = TRUE, expand = TRUE)
    current <- terra::cover(current, focal_mean)
    iterations <- i

    current_na <- count_na_cells(current)
    if (current_na == 0 || current_na >= previous_na) {
      previous_na <- current_na
      break
    }

    previous_na <- current_na
  }

  list(raster = current, before = before, after = previous_na, iterations = iterations)
}

to_spatraster <- function(dtm, source_las) {
  if (inherits(dtm, "SpatRaster")) {
    out <- dtm
  } else {
    out <- terra::rast(dtm)
  }

  source_projection <- tryCatch(lidR::projection(source_las), error = function(e) NA_character_)
  if (!is.na(source_projection) && nzchar(source_projection)) {
    try(terra::crs(out) <- source_projection, silent = TRUE)
  }

  out
}

build_lower_envelope_dtm <- function(las, resolution, lower_quantile, min_cell_points) {
  if (!is.finite(lower_quantile) || lower_quantile < 0 || lower_quantile > 1) {
    stop("--dtm-lower-quantile must be between 0 and 1")
  }
  if (min_cell_points < 1L) {
    stop("--dtm-min-cell-points must be >= 1")
  }

  points <- data.table::as.data.table(las@data)[
    is.finite(X) & is.finite(Y) & is.finite(Z),
    .(X, Y, Z)
  ]
  if (!nrow(points)) {
    stop("No finite XYZ points available to build lower-envelope DTM.")
  }

  xmin <- floor(min(points$X) / resolution) * resolution
  xmax <- ceiling(max(points$X) / resolution) * resolution
  ymin <- floor(min(points$Y) / resolution) * resolution
  ymax <- ceiling(max(points$Y) / resolution) * resolution
  ncols <- as.integer(ceiling((xmax - xmin) / resolution))
  nrows <- as.integer(ceiling((ymax - ymin) / resolution))
  xmax <- xmin + ncols * resolution
  ymax <- ymin + nrows * resolution

  points[, `:=`(
    col = as.integer(floor((X - xmin) / resolution) + 1L),
    row = as.integer(floor((ymax - Y) / resolution) + 1L)
  )]
  points <- points[col >= 1L & col <= ncols & row >= 1L & row <= nrows]
  if (!nrow(points)) {
    stop("No points fell inside lower-envelope DTM grid.")
  }

  cells <- points[, .(
    n = .N,
    z = as.numeric(stats::quantile(Z, probs = lower_quantile, names = FALSE, type = 7, na.rm = TRUE))
  ), by = .(row, col)]
  cells <- cells[n >= min_cell_points]
  if (!nrow(cells)) {
    stop("No lower-envelope DTM cells met --dtm-min-cell-points.")
  }

  values <- rep(NA_real_, nrows * ncols)
  cell_ids <- (cells$row - 1L) * ncols + cells$col
  values[cell_ids] <- cells$z

  dtm <- terra::rast(nrows = nrows, ncols = ncols, xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax)
  terra::values(dtm) <- values

  source_projection <- tryCatch(lidR::projection(las), error = function(e) NA_character_)
  if (!is.na(source_projection) && nzchar(source_projection)) {
    try(terra::crs(dtm) <- source_projection, silent = TRUE)
  }

  message(sprintf(
    "Lower-envelope DTM used %d finite cells from raw points (quantile %.3f, min cell points %d).",
    nrow(cells),
    lower_quantile,
    min_cell_points
  ))
  dtm
}

write_dtm_raster <- function(dtm, out_path, overwrite) {
  if (!nzchar(file_extension(out_path))) {
    stop("--dtm-out must have a raster file extension, for example .tif")
  }

  prepare_output_file(out_path, overwrite)
  terra::writeRaster(dtm, filename = out_path, overwrite = overwrite)
  message(sprintf("Wrote DTM raster: %s", out_path))
}

dtm_raster_to_las <- function(dtm, source_las, ground_class) {
  points <- terra::as.data.frame(dtm, xy = TRUE, cells = FALSE, na.rm = TRUE)
  if (!nrow(points)) {
    stop("DTM has no finite cells to export as a point cloud.")
  }

  values <- points[[ncol(points)]]
  cloud <- data.table::data.table(
    X = as.numeric(points$x),
    Y = as.numeric(points$y),
    Z = as.numeric(values),
    ReturnNumber = as.integer(1L),
    NumberOfReturns = as.integer(1L),
    Classification = as.integer(ground_class)
  )
  cloud <- cloud[is.finite(X) & is.finite(Y) & is.finite(Z)]
  if (!nrow(cloud)) {
    stop("DTM has no finite XYZ cells to export as a point cloud.")
  }

  las <- lidR::LAS(cloud)
  source_projection <- tryCatch(lidR::projection(source_las), error = function(e) NA_character_)
  if (!is.na(source_projection) && nzchar(source_projection)) {
    try(lidR::projection(las) <- source_projection, silent = TRUE)
  }
  las
}

write_dtm_output <- function(dtm, out_path, overwrite, source_las, ground_class) {
  ext <- file_extension(out_path)
  if (ext %in% c("las", "laz")) {
    dtm_las <- dtm_raster_to_las(dtm, source_las, ground_class)
    return(write_las_output(dtm_las, out_path, overwrite, "DTM point cloud"))
  }

  write_dtm_raster(dtm, out_path, overwrite)
}

write_las_output <- function(las, out_path, overwrite, label) {
  if (is.null(out_path) || !nzchar(out_path)) {
    return(FALSE)
  }

  if (is.null(las) || lidR::is.empty(las)) {
    message(sprintf("%s is empty; no LAS/LAZ file was written: %s", label, out_path))
    return(FALSE)
  }

  ext <- file_extension(out_path)
  if (!(ext %in% c("las", "laz"))) {
    stop(sprintf("%s output must use .las or .laz: %s", label, out_path))
  }

  prepare_output_file(out_path, overwrite, sidecars = "las")
  lidR::writeLAS(las, out_path, index = FALSE)
  message(sprintf("Wrote %s: %s", label, out_path))
  TRUE
}

read_las <- function(input, read_select) {
  if (is.null(read_select) || !nzchar(read_select) || tolower(read_select) == "all" || read_select == "*") {
    return(lidR::readLAS(input))
  }

  lidR::readLAS(input, select = read_select)
}

class_counts <- function(las) {
  if (!"Classification" %in% names(las@data)) {
    return(data.table::data.table(Classification = NA_integer_, N = lidR::npoints(las)))
  }

  data.table::as.data.table(las@data)[, .(N = .N), by = Classification][order(Classification)]
}

format_class_counts <- function(counts) {
  if (!nrow(counts)) {
    return("<none>")
  }

  paste(sprintf("%s=%s", counts$Classification, counts$N), collapse = ", ")
}

count_class_points <- function(las, classes) {
  if (!"Classification" %in% names(las@data)) {
    return(0)
  }

  sum(las@data$Classification %in% classes)
}

count_non_ground_points <- function(las, ground_class) {
  if (!"Classification" %in% names(las@data)) {
    return(lidR::npoints(las))
  }

  sum(!(las@data$Classification %in% ground_class))
}

local_ground_support_mask <- function(las, ground_mask, target_mask, radius_m,
                                      cell_size_m = LOCAL_VEGETATION_GROUND_SUPPORT_CELL_SIZE_M) {
  n <- lidR::npoints(las)
  if (n == 0) {
    return(logical())
  }
  if (length(ground_mask) != n || length(target_mask) != n) {
    stop("Local ground-support masks must match the point count.")
  }
  ground_mask[is.na(ground_mask)] <- FALSE
  target_mask[is.na(target_mask)] <- FALSE
  if (!is.finite(radius_m) || radius_m <= 0) {
    return(rep.int(TRUE, n))
  }
  if (!is.finite(cell_size_m) || cell_size_m <= 0) {
    stop("Local ground-support cell size must be positive.")
  }
  if (!any(ground_mask, na.rm = TRUE)) {
    return(rep.int(FALSE, n))
  }

  x <- las@data$X
  y <- las@data$Y
  finite_xy <- is.finite(x) & is.finite(y)
  if (!any(finite_xy)) {
    return(rep.int(FALSE, n))
  }

  origin_x <- min(x[finite_xy], na.rm = TRUE)
  origin_y <- min(y[finite_xy], na.rm = TRUE)
  col <- floor((x - origin_x) / cell_size_m)
  row <- floor((y - origin_y) / cell_size_m)
  valid_cell <- finite_xy & is.finite(col) & is.finite(row)
  if (!any(valid_cell & ground_mask, na.rm = TRUE)) {
    return(rep.int(FALSE, n))
  }

  stride <- max(row[valid_cell], na.rm = TRUE) + 3
  cell_id <- col * stride + row
  ground_cell_ids <- unique(cell_id[valid_cell & ground_mask])
  if (!length(ground_cell_ids)) {
    return(rep.int(FALSE, n))
  }

  supported <- rep.int(FALSE, n)
  search_cells <- as.integer(ceiling(radius_m / cell_size_m))
  search_range <- seq.int(-search_cells, search_cells)
  offsets <- expand.grid(dx = search_range, dy = search_range)
  offsets <- offsets[((offsets$dx * cell_size_m)^2 + (offsets$dy * cell_size_m)^2) <= radius_m^2, , drop = FALSE]

  for (i in seq_len(nrow(offsets))) {
    active <- valid_cell & target_mask & !supported
    if (!any(active)) {
      break
    }
    neighbor_id <- cell_id[active] + offsets$dx[[i]] * stride + offsets$dy[[i]]
    supported[active] <- match(neighbor_id, ground_cell_ids, nomatch = 0L) > 0L
  }

  supported
}

build_local_height_normalizer <- function() {
  if (identical(LOCAL_NORMALIZE_HEIGHT_ALGORITHM, "tin")) {
    return(lidR::tin())
  }
  if (identical(LOCAL_NORMALIZE_HEIGHT_ALGORITHM, "knnidw")) {
    return(lidR::knnidw(
      k = as.integer(LOCAL_NORMALIZE_HEIGHT_K),
      p = LOCAL_NORMALIZE_HEIGHT_P
    ))
  }
  stop(sprintf("Unsupported local height normalization algorithm: %s", LOCAL_NORMALIZE_HEIGHT_ALGORITHM))
}

build_local_csf_ground_filter <- function() {
  lidR::csf(
    sloop_smooth = LOCAL_CSF_SLOOP_SMOOTH,
    class_threshold = LOCAL_CSF_CLASS_THRESHOLD_M,
    cloth_resolution = LOCAL_CSF_CLOTH_RESOLUTION_M,
    rigidness = LOCAL_CSF_RIGIDNESS,
    iterations = LOCAL_CSF_ITERATIONS,
    time_step = LOCAL_CSF_TIME_STEP
  )
}

build_local_mcc_ground_filter <- function() {
  lidR::mcc(s = LOCAL_MCC_SCALE_M, t = LOCAL_MCC_CURVATURE_THRESHOLD)
}

supports_last_returns <- function(las) {
  all(c("ReturnNumber", "NumberOfReturns") %in% names(las@data))
}

filter_true_extremes_for_classification <- function(las) {
  z_values <- las@data$Z
  finite_mask <- is.finite(z_values)
  if (!any(finite_mask)) {
    stop("Input has no finite Z values for local classification.")
  }

  finite_z <- z_values[finite_mask]
  lower_quantile <- stats::quantile(
    finite_z,
    probs = LOCAL_EXTREME_Z_LOWER_QUANTILE,
    names = FALSE,
    type = 7,
    na.rm = TRUE
  )
  lower_bound <- lower_quantile[[1L]] - LOCAL_EXTREME_Z_LOWER_MARGIN_M
  keep_mask <- finite_mask & z_values >= lower_bound

  filtered <- lidR::filter_poi(las, keep_mask)
  if (is.null(filtered) || lidR::is.empty(filtered)) {
    stop("Extreme-Z filtering removed all points during local classification.")
  }

  message(sprintf(
    "Local classification extreme-Z filter kept %d/%d point(s), lower bound %.3f",
    lidR::npoints(filtered),
    lidR::npoints(las),
    lower_bound
  ))
  filtered
}

run_local_ground_classification <- function(las, classification_method, install_packages) {
  if (classification_method %in% c("trusted", "csf")) {
    ensure_pkg("RCSF", install_packages)
    return(lidR::classify_ground(
      las,
      build_local_csf_ground_filter(),
      last_returns = supports_last_returns(las)
    ))
  }

  if (classification_method == "mcc") {
    return(lidR::classify_ground(
      las,
      build_local_mcc_ground_filter(),
      last_returns = FALSE
    ))
  }

  stop(sprintf("Unsupported classification method: %s", classification_method))
}

classify_las_locally <- function(las, classification_method, install_packages, apply_noise_filter,
                                 ground_recovery_enabled, vegetation_ground_support_radius) {
  message(sprintf("Running local classification method: %s", classification_method))
  filtered <- filter_true_extremes_for_classification(las)
  filtered@data$Classification <- rep.int(as.integer(1L), lidR::npoints(filtered))

  classified <- run_with_warning_context(
    sprintf("classify_ground(%s)", classification_method),
    function() run_local_ground_classification(filtered, classification_method, install_packages)
  )
  if (is.null(classified) || lidR::is.empty(classified)) {
    stop("Local ground classification produced an empty point cloud.")
  }

  ground_points <- lidR::filter_poi(classified, Classification == 2L)
  if (is.null(ground_points) || lidR::is.empty(ground_points)) {
    stop("Local ground classification produced no ground points.")
  }

  normalized <- run_with_warning_context(
    sprintf("local classification normalize_height(%s)", LOCAL_NORMALIZE_HEIGHT_ALGORITHM),
    function() lidR::normalize_height(classified, build_local_height_normalizer())
  )
  if (is.null(normalized) || lidR::is.empty(normalized)) {
    stop("Local classification height normalization produced an empty point cloud.")
  }
  if (lidR::npoints(normalized) != lidR::npoints(classified)) {
    stop("Local classification height normalization changed point counts unexpectedly.")
  }

  normalized_heights <- normalized@data$Z
  if (!is.numeric(normalized_heights) || length(normalized_heights) != lidR::npoints(classified)) {
    stop("Local classification did not produce usable normalized heights.")
  }

  base_classification <- classified@data$Classification
  base_classification[is.na(base_classification)] <- 1L
  output_classification <- rep.int(as.integer(1L), length(base_classification))
  ground_mask <- base_classification == 2L

  if (ground_recovery_enabled) {
    recovered_ground_mask <- !ground_mask &
      is.finite(normalized_heights) &
      normalized_heights >= LOCAL_GROUND_RECOVERY_MIN_NORMALIZED_HEIGHT_M &
      normalized_heights <= LOCAL_GROUND_RECOVERY_MAX_NORMALIZED_HEIGHT_M
  } else {
    recovered_ground_mask <- rep.int(FALSE, length(ground_mask))
  }

  ground_mask <- ground_mask | recovered_ground_mask
  output_classification[ground_mask] <- 2L
  message(sprintf(
    "Local classification recovered %d additional near-ground point(s).",
    sum(recovered_ground_mask, na.rm = TRUE)
  ))

  candidate_mask <- !ground_mask & is.finite(normalized_heights)
  low_medium_height_mask <- candidate_mask &
    normalized_heights >= LOCAL_LOW_VEGETATION_MIN_HEIGHT_M &
    normalized_heights < LOCAL_MEDIUM_VEGETATION_MAX_HEIGHT_M
  if (is.finite(vegetation_ground_support_radius) && vegetation_ground_support_radius > 0) {
    ground_supported_mask <- local_ground_support_mask(
      classified,
      ground_mask,
      low_medium_height_mask,
      vegetation_ground_support_radius
    )
    unsupported_low_medium <- sum(low_medium_height_mask & !ground_supported_mask, na.rm = TRUE)
    message(sprintf(
      "Local classification withheld %d low/medium vegetation candidate(s) without ground support within %.3f m.",
      unsupported_low_medium,
      vegetation_ground_support_radius
    ))
  } else {
    ground_supported_mask <- rep.int(TRUE, length(candidate_mask))
    message("Local classification low/medium vegetation ground-support filter disabled.")
  }

  low_medium_candidate_mask <- candidate_mask & ground_supported_mask
  low_mask <- low_medium_candidate_mask &
    normalized_heights >= LOCAL_LOW_VEGETATION_MIN_HEIGHT_M &
    normalized_heights < LOCAL_LOW_VEGETATION_MAX_HEIGHT_M
  medium_mask <- low_medium_candidate_mask &
    normalized_heights >= LOCAL_MEDIUM_VEGETATION_MIN_HEIGHT_M &
    normalized_heights < LOCAL_MEDIUM_VEGETATION_MAX_HEIGHT_M
  high_mask <- candidate_mask &
    normalized_heights >= LOCAL_HIGH_VEGETATION_MIN_HEIGHT_M

  output_classification[low_mask] <- 3L
  output_classification[medium_mask] <- 4L
  output_classification[high_mask] <- 5L
  classified@data$Classification <- as.integer(output_classification)

  if (apply_noise_filter) {
    classified <- run_with_warning_context(
      "classify_noise(sor)",
      function() lidR::classify_noise(
        classified,
        lidR::sor(k = as.integer(LOCAL_SOR_NEIGHBORS), m = LOCAL_SOR_MULTIPLIER)
      )
    )
    noise_count <- sum(classified@data$Classification == 18L, na.rm = TRUE)
    message(sprintf("Local classification SOR noise filter marked %d point(s) as class 18.", noise_count))
  }

  kept_classes <- c(2L, 3L, 4L, 5L)
  kept <- lidR::filter_poi(classified, Classification %in% kept_classes)
  if (is.null(kept) || lidR::is.empty(kept)) {
    stop("Local classification removed all points after keeping classes 2,3,4,5.")
  }

  message(sprintf(
    "Local classification kept %d/%d point(s) in classes 2,3,4,5.",
    lidR::npoints(kept),
    lidR::npoints(las)
  ))
  kept
}

classify_ground_if_needed <- function(las, ground_class, classify_if_needed, install_packages,
                                      classification_method, classification_noise_filter,
                                      classified_out, overwrite, ground_recovery_enabled,
                                      vegetation_ground_support_radius, dtm_spat = NULL,
                                      dtm_method = "classified-tin") {
  ground_count <- count_class_points(las, ground_class)
  if (ground_count > 0) {
    return(las)
  }

  counts <- class_counts(las)
  if (!classify_if_needed) {
    stop(paste(
      sprintf("No ground-classified points found for Classification == %s.", ground_class),
      sprintf("Input class counts: %s.", format_class_counts(counts)),
      "Provide pre-classified input or retry with --classify-if-needed=true to run the local classifier adapted from classify_lidar_from_manifest.R."
    ))
  }

  if (identical(classification_method, "dtm-height")) {
    if (!identical(dtm_method, "lower-envelope") || is.null(dtm_spat)) {
      stop("--classification-method=dtm-height requires --dtm-method=lower-envelope with a built lower-envelope DTM.")
    }
    message("No ground-classified points found; classifying from authoritative lower-envelope DTM because --classify-if-needed=true.")
    out <- classify_from_dtm_heights(
      las,
      dtm_spat,
      ground_class,
      classification_noise_filter
    )
  } else {
    message("No ground-classified points found; running local classifier because --classify-if-needed=true.")
    out <- classify_las_locally(
      las,
      classification_method,
      install_packages,
      classification_noise_filter,
      ground_recovery_enabled,
      vegetation_ground_support_radius
    )
  }

  new_ground_count <- count_class_points(out, ground_class)
  if (new_ground_count == 0) {
    stop("Local classifier completed but still produced no ground-classified points.")
  }

  if (!is.null(classified_out) && nzchar(classified_out)) {
    write_las_output(out, classified_out, overwrite, "locally classified point cloud")
  }

  message(sprintf("Local classifier produced %d ground-classified points.", new_ground_count))
  out
}

resolve_slice_filter_mode <- function(las, requested_mode, vegetation_classes, ground_class) {
  if (requested_mode != "auto") {
    return(requested_mode)
  }

  vegetation_count <- count_class_points(las, vegetation_classes)
  if (vegetation_count > 0) {
    return("vegetation")
  }

  non_ground_count <- count_non_ground_points(las, ground_class)
  if (non_ground_count > 0) {
    return("non-ground")
  }

  "all"
}

extract_dbh_slice <- function(las_norm, z_min, z_max, mode, vegetation_classes, ground_class) {
  if (!"Classification" %in% names(las_norm@data)) {
    message("DBH slice input has no Classification dimension; cannot explicitly exclude ground.")
    return(lidR::filter_poi(las_norm, Z >= z_min & Z <= z_max))
  }

  if (mode == "vegetation") {
    return(lidR::filter_poi(
      las_norm,
      Z >= z_min & Z <= z_max & Classification %in% vegetation_classes & !(Classification %in% ground_class)
    ))
  }

  if (mode == "non-ground") {
    return(lidR::filter_poi(las_norm, Z >= z_min & Z <= z_max & !(Classification %in% ground_class)))
  }

  lidR::filter_poi(las_norm, Z >= z_min & Z <= z_max & !(Classification %in% ground_class))
}

empty_stems_table <- function() {
  data.table::data.table(
    slice_name = character(),
    stem_id = character(),
    cluster_id = integer(),
    z_min_m = numeric(),
    z_max_m = numeric(),
    center_x = numeric(),
    center_y = numeric(),
    radius_m = numeric(),
    dbh_m = numeric(),
    basal_area_m2 = numeric(),
    n_points = integer(),
    n_fit_points = integer(),
    fit_rmse_m = numeric(),
    angular_coverage_deg = numeric(),
    accepted = logical(),
    reject_reason = character()
  )
}

fit_circle <- function(x, y, max_fit_points) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]
  y <- y[ok]
  n_all <- length(x)

  if (n_all < 3) {
    return(NULL)
  }

  if (max_fit_points > 0 && n_all > max_fit_points) {
    keep <- unique(round(seq(1, n_all, length.out = max_fit_points)))
    x <- x[keep]
    y <- y[keep]
  }

  n_fit <- length(x)
  if (n_fit < 3) {
    return(NULL)
  }

  x_mean <- mean(x)
  y_mean <- mean(y)
  u <- x - x_mean
  v <- y - y_mean

  m <- cbind(u, v, 1)
  b <- -(u^2 + v^2)

  coef <- tryCatch(qr.solve(m, b), error = function(e) NULL)
  if (is.null(coef)) {
    return(NULL)
  }

  a <- coef[[1]]
  b_coef <- coef[[2]]
  c_coef <- coef[[3]]

  center_u <- -a / 2
  center_v <- -b_coef / 2
  radius_sq <- (a^2 + b_coef^2) / 4 - c_coef

  if (!is.finite(radius_sq) || radius_sq <= 0) {
    return(NULL)
  }

  center_x <- x_mean + center_u
  center_y <- y_mean + center_v
  radius <- sqrt(radius_sq)
  distances <- sqrt((x - center_x)^2 + (y - center_y)^2)
  rmse <- sqrt(mean((distances - radius)^2))

  angles <- sort(atan2(y - center_y, x - center_x))
  gaps <- diff(c(angles, angles[[1]] + 2 * pi))
  coverage_deg <- (2 * pi - max(gaps)) * 180 / pi

  list(
    center_x = center_x,
    center_y = center_y,
    radius = radius,
    rmse = rmse,
    angular_coverage_deg = coverage_deg,
    n_fit = n_fit
  )
}

detect_stems_in_slice <- function(slice_las, slice_name, z_min, z_max, cluster_eps, cluster_min_points,
                                  min_dbh, max_dbh, max_fit_rmse, min_angular_coverage, max_fit_points) {
  if (is.null(slice_las) || lidR::is.empty(slice_las)) {
    return(list(stems = empty_stems_table(), cluster_count = 0L, noise_points = 0L))
  }

  points <- data.table::as.data.table(slice_las@data)
  if (!nrow(points)) {
    return(list(stems = empty_stems_table(), cluster_count = 0L, noise_points = 0L))
  }

  coords <- as.matrix(points[, .(X, Y)])
  cluster <- dbscan::dbscan(coords, eps = cluster_eps, minPts = cluster_min_points)$cluster
  points[, cluster_id := cluster]

  cluster_ids <- sort(unique(cluster[cluster > 0]))
  noise_points <- sum(cluster == 0)

  if (!length(cluster_ids)) {
    return(list(stems = empty_stems_table(), cluster_count = 0L, noise_points = noise_points))
  }

  rows <- vector("list", length(cluster_ids))
  for (idx in seq_along(cluster_ids)) {
    current_cluster_id <- cluster_ids[[idx]]
    cluster_points <- points[cluster_id == current_cluster_id]
    n_points <- nrow(cluster_points)
    fit <- fit_circle(cluster_points$X, cluster_points$Y, max_fit_points)

    reject_reasons <- character()
    center_x <- NA_real_
    center_y <- NA_real_
    radius_m <- NA_real_
    dbh_m <- NA_real_
    basal_area_m2 <- NA_real_
    fit_rmse_m <- NA_real_
    angular_coverage_deg <- NA_real_
    n_fit_points <- 0L

    if (is.null(fit)) {
      reject_reasons <- c(reject_reasons, "circle_fit_failed")
    } else {
      center_x <- fit$center_x
      center_y <- fit$center_y
      radius_m <- fit$radius
      dbh_m <- 2 * radius_m
      basal_area_m2 <- pi * radius_m^2
      fit_rmse_m <- fit$rmse
      angular_coverage_deg <- fit$angular_coverage_deg
      n_fit_points <- as.integer(fit$n_fit)

      if (!is.finite(dbh_m)) {
        reject_reasons <- c(reject_reasons, "dbh_not_finite")
      } else {
        if (dbh_m < min_dbh) {
          reject_reasons <- c(reject_reasons, "dbh_below_min")
        }
        if (dbh_m > max_dbh) {
          reject_reasons <- c(reject_reasons, "dbh_above_max")
        }
      }

      if (!is.finite(fit_rmse_m) || fit_rmse_m > max_fit_rmse) {
        reject_reasons <- c(reject_reasons, "fit_rmse_above_max")
      }

      if (min_angular_coverage > 0 &&
          (!is.finite(angular_coverage_deg) || angular_coverage_deg < min_angular_coverage)) {
        reject_reasons <- c(reject_reasons, "angular_coverage_below_min")
      }
    }

    accepted <- length(reject_reasons) == 0
    rows[[idx]] <- data.table::data.table(
      slice_name = slice_name,
      stem_id = sprintf("%s_%04d", slice_name, idx),
      cluster_id = as.integer(current_cluster_id),
      z_min_m = z_min,
      z_max_m = z_max,
      center_x = center_x,
      center_y = center_y,
      radius_m = radius_m,
      dbh_m = dbh_m,
      basal_area_m2 = basal_area_m2,
      n_points = as.integer(n_points),
      n_fit_points = as.integer(n_fit_points),
      fit_rmse_m = fit_rmse_m,
      angular_coverage_deg = angular_coverage_deg,
      accepted = accepted,
      reject_reason = if (accepted) "" else paste(reject_reasons, collapse = ";")
    )
  }

  list(
    stems = data.table::rbindlist(rows, fill = TRUE),
    cluster_count = as.integer(length(cluster_ids)),
    noise_points = as.integer(noise_points)
  )
}

make_circle_polygon <- function(center_x, center_y, radius, segments) {
  angles <- seq(0, 2 * pi, length.out = segments + 1)
  coords <- cbind(center_x + radius * cos(angles), center_y + radius * sin(angles))
  coords[nrow(coords), ] <- coords[1, ]
  sf::st_polygon(list(coords))
}

source_crs <- function(las) {
  projection <- tryCatch(lidR::projection(las), error = function(e) NA_character_)
  if (is.na(projection) || !nzchar(projection)) {
    return(sf::NA_crs_)
  }

  sf::st_crs(projection)
}

write_polygons <- function(stems, out_path, source_las, segments, accepted_only, overwrite) {
  candidates <- stems[is.finite(radius_m) & radius_m > 0 & is.finite(center_x) & is.finite(center_y)]
  if (accepted_only) {
    candidates <- candidates[accepted == TRUE]
  }

  if (!nrow(candidates)) {
    message(sprintf("No stem polygons to write: %s", out_path))
    return(FALSE)
  }

  prepare_output_file(out_path, overwrite, sidecars = "vector")
  geometries <- lapply(seq_len(nrow(candidates)), function(i) {
    make_circle_polygon(candidates$center_x[[i]], candidates$center_y[[i]], candidates$radius_m[[i]], segments)
  })

  sf_obj <- sf::st_sf(
    as.data.frame(candidates),
    geometry = sf::st_sfc(geometries, crs = source_crs(source_las))
  )

  sf::st_write(sf_obj, out_path, delete_dsn = overwrite, quiet = TRUE)
  message(sprintf("Wrote detected basal-area polygons: %s", out_path))
  TRUE
}

safe_quantile <- function(values, prob) {
  values <- values[is.finite(values)]
  if (!length(values)) {
    return(NA_real_)
  }

  as.numeric(stats::quantile(values, probs = prob, na.rm = TRUE, names = FALSE))
}

ground_height_diagnostics <- function(las_norm, ground_class) {
  if (!"Classification" %in% names(las_norm@data)) {
    return(list(q05 = NA_real_, median = NA_real_, q95 = NA_real_))
  }

  z <- las_norm@data$Z[las_norm@data$Classification %in% ground_class]
  list(
    q05 = safe_quantile(z, 0.05),
    median = safe_quantile(z, 0.50),
    q95 = safe_quantile(z, 0.95)
  )
}

reclassify_from_normalized_height <- function(las_norm, ground_class) {
  if (is.null(las_norm) || lidR::is.empty(las_norm)) {
    return(las_norm)
  }

  z <- las_norm@data$Z
  class_out <- rep.int(as.integer(1L), length(z))
  finite_z <- is.finite(z)
  ground_mask <- finite_z &
    z >= FINAL_GROUND_MIN_NORMALIZED_HEIGHT_M &
    z <= FINAL_GROUND_MAX_NORMALIZED_HEIGHT_M
  low_mask <- finite_z &
    !ground_mask &
    z > FINAL_GROUND_MAX_NORMALIZED_HEIGHT_M &
    z < LOCAL_LOW_VEGETATION_MAX_HEIGHT_M
  medium_mask <- finite_z &
    z >= LOCAL_MEDIUM_VEGETATION_MIN_HEIGHT_M &
    z < LOCAL_MEDIUM_VEGETATION_MAX_HEIGHT_M
  high_mask <- finite_z &
    z >= LOCAL_HIGH_VEGETATION_MIN_HEIGHT_M

  class_out[ground_mask] <- as.integer(ground_class)
  class_out[low_mask] <- 3L
  class_out[medium_mask] <- 4L
  class_out[high_mask] <- 5L
  las_norm@data$Classification <- as.integer(class_out)
  las_norm
}

classify_from_dtm_heights <- function(las, dtm_spat, ground_class, apply_noise_filter) {
  message("Classifying all points from authoritative lower-envelope DTM heights.")
  normalized <- run_with_warning_context(
    "normalize_height(dtm-classification)",
    function() lidR::normalize_height(las, dtm_spat)
  )
  if (is.null(normalized) || lidR::is.empty(normalized)) {
    stop("DTM height normalization for classification produced an empty point cloud.")
  }
  if (lidR::npoints(normalized) != lidR::npoints(las)) {
    stop("DTM height normalization for classification changed point counts unexpectedly.")
  }

  normalized <- reclassify_from_normalized_height(normalized, ground_class)
  if (!"Classification" %in% names(las@data)) {
    las@data$Classification <- rep.int(0L, lidR::npoints(las))
  }
  las@data$Classification <- normalized@data$Classification
  message(sprintf(
    "DTM-height classification counts: %s",
    format_class_counts(class_counts(las))
  ))

  if (apply_noise_filter) {
    las <- run_with_warning_context(
      "classify_noise(sor)",
      function() lidR::classify_noise(
        las,
        lidR::sor(k = as.integer(LOCAL_SOR_NEIGHBORS), m = LOCAL_SOR_MULTIPLIER)
      )
    )
    noise_count <- sum(las@data$Classification == 18L, na.rm = TRUE)
    message(sprintf("DTM-height classification SOR noise filter marked %d point(s) as class 18.", noise_count))
  }

  ground_count <- count_class_points(las, ground_class)
  if (ground_count == 0) {
    stop("DTM-height classification produced no ground-classified points.")
  }

  message(sprintf("DTM-height classification produced %d ground-classified points.", ground_count))
  las
}

summarize_slice <- function(slice_label, z_min, z_max, slice_point_count, detection, stems,
                            dtm_stats, input_stats, ground_area_m2, ground_area_ha,
                            dtm_resolution, slice_filter_mode, ground_z_diag) {
  slice_stems <- stems[stems$slice_name == slice_label]
  accepted <- slice_stems[accepted == TRUE]
  rejected <- slice_stems[accepted == FALSE]

  data.table::data.table(
    slice_name = slice_label,
    z_min_m = z_min,
    z_max_m = z_max,
    dtm_resolution_m = dtm_resolution,
    slice_class_filter = slice_filter_mode,
    ground_area_m2 = ground_area_m2,
    ground_area_ha = ground_area_ha,
    slice_point_count = as.integer(slice_point_count),
    cluster_count_total = as.integer(detection$cluster_count),
    cluster_count_accepted = as.integer(nrow(accepted)),
    cluster_count_rejected = as.integer(nrow(rejected)),
    noise_point_count = as.integer(detection$noise_points),
    total_basal_area_m2 = if (nrow(accepted)) sum(accepted$basal_area_m2, na.rm = TRUE) else 0,
    basal_area_m2_per_ha = if (ground_area_ha > 0 && nrow(accepted)) sum(accepted$basal_area_m2, na.rm = TRUE) / ground_area_ha else 0,
    mean_dbh_m = if (nrow(accepted)) mean(accepted$dbh_m, na.rm = TRUE) else NA_real_,
    median_dbh_m = if (nrow(accepted)) stats::median(accepted$dbh_m, na.rm = TRUE) else NA_real_,
    min_dbh_m = if (nrow(accepted)) min(accepted$dbh_m, na.rm = TRUE) else NA_real_,
    max_dbh_m = if (nrow(accepted)) max(accepted$dbh_m, na.rm = TRUE) else NA_real_,
    dtm_rows = as.integer(dtm_stats$rows),
    dtm_cols = as.integer(dtm_stats$cols),
    dtm_total_cells = as.integer(dtm_stats$total_cells),
    dtm_na_cells_before_fill = as.integer(dtm_stats$na_before_fill),
    dtm_na_cells_after_fill = as.integer(dtm_stats$na_after_fill),
    dtm_fill_iterations = as.integer(dtm_stats$fill_iterations),
    input_point_count = as.integer(input_stats$input_points),
    ground_point_count = as.integer(input_stats$ground_points),
    vegetation_point_count = as.integer(input_stats$vegetation_points),
    non_ground_point_count = as.integer(input_stats$non_ground_points),
    normalized_ground_z_q05_m = ground_z_diag$q05,
    normalized_ground_z_median_m = ground_z_diag$median,
    normalized_ground_z_q95_m = ground_z_diag$q95,
    estimator = "DBSCAN XY clusters in DBH-height slice with algebraic least-squares circle fit"
  )
}

main <- function() {
  opts <- parse_args()

  if (parse_bool(opts[["help"]], default = FALSE)) {
    cat(usage(), "\n")
    return(invisible(0))
  }

  input <- opts[["input"]]
  if (is.null(input) || !nzchar(input)) {
    input <- DEFAULT_INPUT_LAS
  }
  if (!file.exists(input)) {
    stop(sprintf("File not found: %s", input))
  }
  input <- normalize_output_path(input)

  install_packages <- parse_bool(opts[["install-packages"]], default = TRUE)
  overwrite <- parse_bool(opts[["overwrite"]], default = TRUE)
  export_rejected <- parse_bool(opts[["export-rejected"]], default = TRUE)
  polygons_accepted_only <- parse_bool(opts[["polygons-accepted-only"]], default = TRUE)
  classify_if_needed <- parse_bool(opts[["classify-if-needed"]], default = FALSE)
  classification_noise_filter <- parse_bool(opts[["classification-noise-filter"]], default = TRUE)
  ground_recovery_enabled <- parse_bool(opts[["ground-recovery"]], default = LOCAL_GROUND_RECOVERY_ENABLED)

  dtm_resolution <- parse_number(opts[["dtm-resolution"]], 0.5, "dtm-resolution", min_value = .Machine$double.eps)
  dtm_method <- parse_choice(
    opts[["dtm-method"]],
    LOWER_ENVELOPE_DTM_METHOD,
    "dtm-method",
    c("lower-envelope", "classified-tin")
  )
  fill_dtm <- parse_bool(opts[["fill-dtm-na"]], default = identical(dtm_method, "classified-tin"))
  dtm_lower_quantile <- parse_number(
    opts[["dtm-lower-quantile"]],
    LOWER_ENVELOPE_DTM_QUANTILE,
    "dtm-lower-quantile",
    min_value = 0,
    max_value = 1
  )
  dtm_min_cell_points <- parse_integer(
    opts[["dtm-min-cell-points"]],
    LOWER_ENVELOPE_DTM_MIN_CELL_POINTS,
    "dtm-min-cell-points",
    min_value = 1
  )
  cluster_eps <- parse_number(opts[["cluster-eps"]], 0.12, "cluster-eps", min_value = .Machine$double.eps)
  cluster_min_points <- parse_integer(opts[["cluster-min-points"]], 8L, "cluster-min-points", min_value = 1)
  min_dbh <- parse_number(opts[["min-dbh"]], 0.03, "min-dbh", min_value = 0)
  max_dbh <- parse_number(opts[["max-dbh"]], 2.0, "max-dbh", min_value = .Machine$double.eps)
  max_fit_rmse <- parse_number(opts[["max-fit-rmse"]], 0.05, "max-fit-rmse", min_value = 0)
  min_angular_coverage <- parse_number(opts[["min-angular-coverage"]], 0, "min-angular-coverage", min_value = 0, max_value = 360)
  vegetation_ground_support_radius <- parse_number(
    opts[["vegetation-ground-support-radius"]],
    LOCAL_VEGETATION_GROUND_SUPPORT_RADIUS_M,
    "vegetation-ground-support-radius",
    min_value = 0
  )
  ground_class <- parse_integer(opts[["ground-class"]], 2L, "ground-class", min_value = 0)
  vegetation_classes <- parse_integer_list(opts[["vegetation-classes"]], "3,4,5", "vegetation-classes")
  polygon_segments <- parse_integer(opts[["polygon-segments"]], 64L, "polygon-segments", min_value = 8)
  max_fit_points <- parse_integer(opts[["max-fit-points"]], 5000L, "max-fit-points", min_value = 0)
  dtm_fill_window <- parse_integer(opts[["dtm-fill-window"]], 5L, "dtm-fill-window", min_value = 3)
  dtm_fill_max_iterations <- parse_integer(opts[["dtm-fill-max-iterations"]], 8L, "dtm-fill-max-iterations", min_value = 0)

  if (min_dbh > max_dbh) {
    stop("--min-dbh must be <= --max-dbh")
  }
  if (dtm_fill_window %% 2 == 0) {
    stop("--dtm-fill-window must be odd")
  }

  slice_class_filter_requested <- parse_choice(
    opts[["slice-class-filter"]],
    "auto",
    "slice-class-filter",
    c("auto", "vegetation", "non-ground", "all")
  )
  expected_classified <- parse_choice(
    opts[["expected-classified"]],
    "auto",
    "expected-classified",
    c("auto", "true", "false")
  )
  classification_method <- if (is.null(opts[["classification-method"]])) {
    if (identical(dtm_method, "lower-envelope")) "dtm-height" else "trusted"
  } else {
    parse_choice(
      opts[["classification-method"]],
      "trusted",
      "classification-method",
      c("dtm-height", "trusted", "csf", "mcc")
    )
  }
  default_read_select <- if (classify_if_needed && !identical(classification_method, "dtm-height")) "xyzrnc" else "xyzc"
  read_select <- ifelse(is.null(opts[["read-select"]]), default_read_select, opts[["read-select"]])

  input_ext <- file_extension(input)
  las_ext <- if (input_ext %in% c("las", "laz")) input_ext else "las"
  output_dir <- if (is.null(opts[["output-dir"]])) dirname(input) else normalize_output_path(opts[["output-dir"]])

  dtm_out <- resolve_output_path(opts[["dtm-out"]], input, output_dir, "_dtm", las_ext)
  classified_out <- resolve_output_path(opts[["classified-out"]], input, output_dir, "_classified", las_ext)
  normalized_out <- resolve_output_path(opts[["normalized-out"]], input, output_dir, "_normalized", las_ext)
  slice_narrow_out <- resolve_output_path(opts[["slice-narrow-out"]], input, output_dir, "_dbh_1.25_1.35", las_ext)
  slice_wide_out <- resolve_output_path(opts[["slice-wide-out"]], input, output_dir, "_dbh_1.20_1.40", las_ext)
  stems_out <- resolve_output_path(opts[["stems-out"]], input, output_dir, "_stems", "csv")
  polygons_out <- resolve_output_path(opts[["polygons-out"]], input, output_dir, "_detected_basal_areas", "gpkg")
  summary_out <- resolve_output_path(opts[["summary-out"]], input, output_dir, "_basal_area_summary", "csv")

  ensure_core_packages(install_packages)

  message(sprintf("Reading input point cloud: %s", input))
  las <- read_las(input, read_select)
  if (is.null(las) || lidR::is.empty(las)) {
    stop("Input LAS/LAZ is empty or unreadable")
  }

  input_point_count <- lidR::npoints(las)
  initial_class_counts <- class_counts(las)
  message(sprintf("Loaded %d points. Initial class counts: %s", input_point_count, format_class_counts(initial_class_counts)))
  if (expected_classified == "true" && count_class_points(las, ground_class) == 0) {
    message("Input was expected to be classified, but no ground class was found.")
  }

  preclassification_dtm <- NULL
  if (identical(dtm_method, "lower-envelope")) {
    message(sprintf("Generating lower-envelope DTM from raw input points at resolution %.6f", dtm_resolution))
    preclassification_dtm <- build_lower_envelope_dtm(
      las,
      dtm_resolution,
      dtm_lower_quantile,
      dtm_min_cell_points
    )
  }

  las <- classify_ground_if_needed(
    las,
    ground_class,
    classify_if_needed,
    install_packages,
    classification_method,
    classification_noise_filter,
    classified_out,
    overwrite,
    ground_recovery_enabled,
    vegetation_ground_support_radius,
    dtm_spat = preclassification_dtm,
    dtm_method = dtm_method
  )

  ground_count <- count_class_points(las, ground_class)

  if (identical(dtm_method, "classified-tin")) {
    ground <- lidR::filter_poi(las, Classification == ground_class)
    if (is.null(ground) || lidR::is.empty(ground)) {
      stop(sprintf("No ground-classified points found after classification checks for Classification == %s.", ground_class))
    }
  }

  if (identical(dtm_method, "classified-tin")) {
    message(sprintf("Generating classified-ground TIN DTM from %d ground points at resolution %.6f", lidR::npoints(ground), dtm_resolution))
    dtm_raw <- run_with_warning_context(
      "rasterize_terrain",
      function() lidR::rasterize_terrain(ground, res = dtm_resolution, algorithm = lidR::tin())
    )
    if (is.null(dtm_raw)) {
      stop("DTM generation failed")
    }
    dtm_spat <- to_spatraster(dtm_raw, las)
  } else {
    dtm_spat <- preclassification_dtm
    if (is.null(dtm_spat)) {
      stop("Lower-envelope DTM was not available.")
    }
  }

  dtm_fill_result <- fill_dtm_na(dtm_spat, fill_dtm, dtm_fill_window, dtm_fill_max_iterations)
  dtm_spat <- dtm_fill_result$raster
  if (dtm_fill_result$before > 0 || dtm_fill_result$after > 0) {
    message(sprintf(
      "DTM NA cells before fill: %d; after fill: %d; fill iterations: %d",
      dtm_fill_result$before,
      dtm_fill_result$after,
      dtm_fill_result$iterations
    ))
  }

  write_dtm_output(dtm_spat, dtm_out, overwrite, las, ground_class)

  cell_area <- abs(prod(terra::res(dtm_spat)))
  finite_dtm_cells <- terra::global(!is.na(dtm_spat), "sum", na.rm = TRUE)[1, 1]
  finite_dtm_cells <- as.numeric(finite_dtm_cells)
  if (identical(dtm_method, "lower-envelope") && !fill_dtm) {
    ground_area_m2 <- finite_dtm_cells * cell_area
    message(sprintf(
      "Ground area denominator uses finite lower-envelope DTM cells: %.0f cells.",
      finite_dtm_cells
    ))
  } else {
    ground_area_m2 <- terra::ncell(dtm_spat) * cell_area
  }
  ground_area_ha <- ground_area_m2 / 10000

  dtm_stats <- list(
    rows = terra::nrow(dtm_spat),
    cols = terra::ncol(dtm_spat),
    total_cells = terra::ncell(dtm_spat),
    na_before_fill = dtm_fill_result$before,
    na_after_fill = dtm_fill_result$after,
    fill_iterations = dtm_fill_result$iterations
  )

  message("Normalizing point-cloud heights from the DTM.")
  las_norm <- run_with_warning_context(
    "normalize_height",
    function() lidR::normalize_height(las, dtm_spat)
  )
  if (is.null(las_norm) || lidR::is.empty(las_norm)) {
    stop("Height normalization failed or produced an empty point cloud")
  }

  las_norm <- reclassify_from_normalized_height(las_norm, ground_class)
  message(sprintf(
    "Final height reclassification counts: %s",
    format_class_counts(class_counts(las_norm))
  ))
  if (lidR::npoints(las_norm) == lidR::npoints(las)) {
    las@data$Classification <- las_norm@data$Classification
    if (!is.null(classified_out) && nzchar(classified_out)) {
      write_las_output(las, classified_out, overwrite, "final classified point cloud")
    }
  }
  ground_count <- count_class_points(las_norm, ground_class)
  vegetation_count <- count_class_points(las_norm, vegetation_classes)
  non_ground_count <- count_non_ground_points(las_norm, ground_class)

  write_las_output(las_norm, normalized_out, overwrite, "height-normalized point cloud")

  slice_filter_mode <- resolve_slice_filter_mode(las_norm, slice_class_filter_requested, vegetation_classes, ground_class)
  message(sprintf("Extracting DBH slices with class filter mode: %s", slice_filter_mode))

  slice_narrow <- extract_dbh_slice(las_norm, 1.25, 1.35, slice_filter_mode, vegetation_classes, ground_class)
  slice_wide <- extract_dbh_slice(las_norm, 1.20, 1.40, slice_filter_mode, vegetation_classes, ground_class)

  write_las_output(slice_narrow, slice_narrow_out, overwrite, "narrow DBH slice")
  write_las_output(slice_wide, slice_wide_out, overwrite, "wide DBH slice")

  message("Detecting stems in narrow DBH slice.")
  narrow_detection <- detect_stems_in_slice(
    slice_narrow,
    "narrow",
    1.25,
    1.35,
    cluster_eps,
    cluster_min_points,
    min_dbh,
    max_dbh,
    max_fit_rmse,
    min_angular_coverage,
    max_fit_points
  )

  message("Detecting stems in wide DBH slice.")
  wide_detection <- detect_stems_in_slice(
    slice_wide,
    "wide",
    1.20,
    1.40,
    cluster_eps,
    cluster_min_points,
    min_dbh,
    max_dbh,
    max_fit_rmse,
    min_angular_coverage,
    max_fit_points
  )

  stems_all <- data.table::rbindlist(list(narrow_detection$stems, wide_detection$stems), fill = TRUE)
  stems_to_write <- if (export_rejected) stems_all else stems_all[accepted == TRUE]

  prepare_output_file(stems_out, overwrite)
  data.table::fwrite(stems_to_write, stems_out)
  message(sprintf("Wrote stem diagnostics CSV: %s", stems_out))

  write_polygons(stems_all, polygons_out, las, polygon_segments, polygons_accepted_only, overwrite)

  input_stats <- list(
    input_points = input_point_count,
    ground_points = ground_count,
    vegetation_points = vegetation_count,
    non_ground_points = non_ground_count
  )
  ground_z_diag <- ground_height_diagnostics(las_norm, ground_class)

  summary <- data.table::rbindlist(list(
    summarize_slice(
      "narrow",
      1.25,
      1.35,
      if (is.null(slice_narrow) || lidR::is.empty(slice_narrow)) 0L else lidR::npoints(slice_narrow),
      narrow_detection,
      stems_all,
      dtm_stats,
      input_stats,
      ground_area_m2,
      ground_area_ha,
      dtm_resolution,
      slice_filter_mode,
      ground_z_diag
    ),
    summarize_slice(
      "wide",
      1.20,
      1.40,
      if (is.null(slice_wide) || lidR::is.empty(slice_wide)) 0L else lidR::npoints(slice_wide),
      wide_detection,
      stems_all,
      dtm_stats,
      input_stats,
      ground_area_m2,
      ground_area_ha,
      dtm_resolution,
      slice_filter_mode,
      ground_z_diag
    )
  ), fill = TRUE)

  prepare_output_file(summary_out, overwrite)
  data.table::fwrite(summary, summary_out)
  message(sprintf("Wrote basal-area summary CSV: %s", summary_out))

  message(sprintf("Ground area denominator: %.3f m2 (%.6f ha)", ground_area_m2, ground_area_ha))
  if (nrow(summary)) {
    for (i in seq_len(nrow(summary))) {
      message(sprintf(
        "%s slice: accepted stems=%d, total basal area=%.6f m2, basal area=%.6f m2/ha",
        summary$slice_name[[i]],
        summary$cluster_count_accepted[[i]],
        summary$total_basal_area_m2[[i]],
        summary$basal_area_m2_per_ha[[i]]
      ))
    }
  }

  invisible(0)
}

status <- tryCatch({
  main()
  0
}, error = function(e) {
  message(sprintf("basal_area_estimate error: %s", conditionMessage(e)))
  1
})

quit(save = "no", status = status)
