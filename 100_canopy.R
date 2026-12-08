
# canopy

library(targets)
library(tarchetypes)
library(crew)

# tars -------
tars <- yaml::read_yaml("_targets.yaml")

# source ------
tar_source(c("R/make_cube_dir.R"
             , "R/save_canopy_layer.R"
             )
           )

# tar options ------
envTargets::env_tar_option_set("canopy")

targets::tar_option_set(trust_timestamps = TRUE)

targets <- list(
  # targets --------
  ## settings -------
  ### setup -------
  tar_file_read(settings
                , fs::path(tars$setup$store, "objects", "settings")
                , readRDS(!!.x)
                )
  , tar_target(scales_file
               , "settings/scales.yaml"
               , format = "file"
               )
  ### canopy ------
  , tar_file_read(settings_canopy
                  , "settings/canopy.yaml"
                  , yaml::read_yaml(!!.x)
                  )
  ## external objects ------
  , tar_file_read(extent_sf
                  , fs::path(tars$setup$store, "objects", "extent_sf")
                  , readRDS(!!.x)
                  )
  ## cube directory ------
  , tar_target(cube_directory
               , make_cube_dir(set_scale = settings
                               , set_source = settings_canopy
                               , cube_dir = settings$cube_dir
                               , is_static = TRUE
                               )
               )
  ### base grid path-------
  , tar_target(base_grid_path
               , targets::tar_read(base_grid_path, store = tars$setup$store)
               , format = "file"
               )
  ## download -------
  , tar_target(layer
               , save_canopy_layer(aoi_sf = extent_sf
                                   , base_grid_path
                                   , out_file = fs::path(cube_directory
                                                         , "chm__eth__static.tif"
                                                         )
                                   , force_new = FALSE
                                   # dots to terra::project
                                   , overwrite = TRUE
                                   , datatype = "INT1U"
                                   , names = "chm"
                                   )
               , format = "file"
               )
  )
