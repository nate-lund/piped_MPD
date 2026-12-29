#================================ Packages ================================

# List libraries needed
libs <- c("httr", "jsonlite", "ggplot2", "terra", "leaflet", "ncdf4", "tidyr", "dplyr", "readr", "targets", "usethis", "sf", "targets", "visNetwork", "tarchetypes", "tidyterra", "performance", "see", "RColorBrewer", "lme4", "nlme", "readxl", "writexl", "emmeans", "splines", "lspline", "ggeffects", "lubridate", "cowplot", "gridGraphics", "broom", "DT", "flextable", "wesanderson", "ggspatial", "extrafont", "officer", "svglite", "ggspatial", "stringr", "ggh4x", "ggrepel", "magick", "broom.mixed", "lmerTest", "strucchange")

# Install missing libraries
installed_libs <- libs %in% rownames(installed.packages())
if (any(installed_libs == F)) {
  install.packages(libs[!installed_libs])
}

# Load libraries
lapply(libs, library, character.only = T)


#================================ Setup ================================

# Set target options:
tar_option_set(
  packages = c(libs)#, # Packages that your targets need for their tasks.
  #error = "continue" # tar_make() will continue even if it hits one error
)

# Run the R scripts in the R/ folder with functions
tar_source(
  # Contains functions that rely exclusively on erosion pin measurement data.
  "R/MPD-functions.R"
)


#' [WHEN RUNNING FOR THE FIRST TIME]
# Run commented out code below to clear storage:
tar_destroy(destroy = c("objects"), ask = FALSE); file.remove(list.files("_plot-outputs", full.names = TRUE)); file.remove(list.files("_split-measurements", full.names = TRUE))


#================================ Targets ================================

# Replace the target list below with your own:
list(
  
  ### Read bulk data ====
  tar_target(
    raw_data,
    read_excel(path = list.files("_inputs/_measurements", pattern = "\\.xlsx$", full.names = TRUE),
               sheet = "data"),
    cue = tar_cue(mode = "always")
  ),
  
  ### Clean bulk data ====
  tar_target(
    clean_data,
    cleanup_data(raw_data)
  ),
  
  ### Split bulk data for sharding? ====
  tar_target(
    split_list,
    split_data(clean_data)
  ),
  
  ## Compute Ksat values ====
  tar_target(
    Ksat_list, # file_name, df, K_sat, C, R_squared
    compute_Ksat(split_list),
    pattern = map(split_list),
    iteration = "list"
  ),
  
  ## Plot each individual measurement ====
  tar_target(
    infiltration_plots,
    plotting(Ksat_list),
    pattern = map(Ksat_list),
    iteration = "list",
    format = "file"
  ),
  
  ## Bind ksats ====
  tar_target(
    all_Ksats,
    do.call(rbind, lapply(Ksat_list, function(x)
      data.frame(file_name = x$file_name, K_sat = x$K_sat,
                 C = x$C, R_squared = x$R_squared)))
  ),
  
  ## Clean up ksats ====
  tar_target(
    clean_Ksats,
    prepro_ksat(all_Ksats)
  ),
  
  ## Perform stats ====
  tar_target(
    Ksat_stats,
    stats_ksat(clean_Ksats)
  ),
  
  ## Save Ksats as .csv ====
  tar_target(
    save_Ksats,
    write.csv(clean_Ksats, "_data-outputs/ksats.csv", row.names = FALSE),
    format = "file"
  ),
  
  ## Plot all ====
  tar_target(
    all_plot,
    plot_all(clean_data),
    format = "file"
  )
)
