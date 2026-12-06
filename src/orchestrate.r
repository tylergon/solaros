library(callr)
library(dplyr)
library(fs)
library(furrr)
library(future)
library(jsonlite)
library(lidR)
library(logger)
library(purrr)
library(sf)
library(stringr)
library(terra)
library(tictoc)

source("src/utils.r")
init_logging("orchestrate.r")

# Record session
log_info(sessionInfo())

# Generate topographic datasets
rscript("src/scripts/1-topography.r")

# Building Identification
rscript("src/scripts/2-buildings.r")

# Read in LiDAR
ctg <- readLAScatalog(
  config$input_dir,
  recursive = TRUE,
  pattern = "*.copc.laz"
)

# Update catalog config
st_crs(ctg) <- config$crs
opt_chunk_size(ctg) <- config$chunk_size
opt_chunk_buffer(ctg) <- config$chunk_buffer
opt_laz_compression(ctg) <- TRUE

# Perform retile
retile_dir <- path(config$scratch_dir, "SEBE")
opt_output_files(ctg) <- path(retile_dir, "{XLEFT}_{YBOTTOM}", "tile")
catalog_retile(ctg)

# Spin up parallelization
plan(multisession, workers = config$workers)
log_info("Beginning solar radiation modelling")

# Loop through tiles
tiles <- list.files(retile_dir, full.name = TRUE)
results <- future_map(tiles, \(tile) {
  is_success <- FALSE

  init_logging("orchestrate.r")

  # Check if a previous run has succeeded
  tile_output <- path(tile, "Energyyearroof.tif")
  output_exists <- file.exists(tile_output) &&
    file.info(tile_output)$size > 10000

  # If no previous result exists, perform solar modelling
  if (output_exists) {
    log_info(paste0(basename(tile), " - Skipped"))
    is_success <- TRUE
  } else {
    tryCatch(
      {
        log_info(paste0(basename(tile), " - Initializing"))
        rscript("src/scripts/3-solar_modelling.r",
                cmdargs = c(tile),
                fail_on_status = TRUE)
        log_success(paste0(basename(tile), " - Complete"))
        is_success <- TRUE
      },
      error = \(e) {
        log_error(paste0(basename(tile), " - Failed"))
      }
    )
  }

  tibble(tile = basename(tile), is_success)
}) |> list_rbind()

plan(sequential)

results[results$is_success, ] |>
  pwalk(\(tile, is_success) log_success("[{tile}] Solar modelling complete"))

results[!results$is_success, ] |>
  pwalk(\(tile, is_success) log_error("[{tile}] Solar modelling failed"))

# 5. Stitch together the results
rscript("src/scripts/4-harmonize.r")

# 5. Segment individual rooftops
rscript("src/scripts/5-segment.r")

# 6. Suitability analysis
rscript("src/scripts/6-suitability_analysis.r")
