
library(targets)
library(tarchetypes)
library(crew)

# tars -------
# tars <- yaml::read_yaml("_targets.yaml")

# tar options -------
envTargets::env_tar_option_set("setup")

targets::tar_option_set(trust_timestamps = TRUE)

# source -------
tar_source(c("R/save_geoparquet.R"
             , "R/path_create_tar.R"
             , "R/make_cube_dir.R"
             , "R/make_date_df.R"
             )
           )

list(
  # targets --------
  ## settings-------
  ### setup -------
  tar_file_read(settings_raw
                , fs::path("settings/setup.yaml")
                , yaml::read_yaml(!!.x)
                )
  , tar_target(scales_file
               , fs::path("settings/scales.yaml")
               , format = "file"
               )
  , tar_target(settings
               , c(settings_raw
                   , envFunc::extract_scale(scales = scales_file)
                   )
               )
  , tar_target(settings_coarse
               , envFunc::extract_scale(element = "coarse", scales = scales_file)
               )
  ### satellite ------
  # for base grid
  , tar_file_read(settings_satellite
                  , "settings/satellite.yaml"
                  , yaml::read_yaml(!!.x)
                  )
  ### cube ------
  # make all time steps or just last?
  , tar_file_read(settings_cube
                  , "settings/cube.yaml"
                  , yaml::read_yaml(!!.x)
                  )
  ## extent directory -------
  , tar_target(extent_dir
               , path_create_tar(envFunc::name_env_out(set_list = list(extent = settings$extent)
                                                       , base_dir = envFunc::get_env_dir(linux_default = settings$cube_dir)
                                                       )$path
                                 )
               )
  ## maps -------
  ### extent sf -------
  , tar_target(name = extent_sf_file
               , command = fs::path(settings$data_dir, "vector", paste0(settings$extent$vector, ".parquet"))
               , format = "file"
               )
  , tar_target(name = extent_sf
               , command = sfarrow::st_read_parquet(extent_sf_file) |>
                 envFunc::make_aoi(filt_col = settings$extent$filt_col
                                   , filt_level = settings$extent$filt_level
                                   , buffer = settings$extent$buffer
                                   , out_crs = settings$crs$proj
                                   )
               )
  , tar_target(name = extent_sf_save
               , save_geoparquet(extent_sf
                                 , out_file = fs::path(extent_dir
                                                       , "aoi.parquet"
                                                       )
                                 )
               , format = "file"
               )
  ## cube directory ------
  , tar_target(cube_directory
               , make_cube_dir(set_scale = settings
                               , set_source = NULL
                               , cube_dir = settings$cube_dir
                               , is_static = TRUE
                               )
               )
  , tar_target(cube_directory_coarse
               , make_cube_dir(set_scale = settings_coarse
                               , set_source = NULL
                               , cube_dir = settings$cube_dir
                               , is_static = TRUE
                               )
               )
  ### base grid -------
  , tar_target(base_grid_path
               , envRaster::make_base_grid(aoi = extent_sf
                                           , out_res = settings$grain$res_x
                                           , out_epsg = settings$crs$proj
                                           , use_mask = extent_sf
                                           , out_file = fs::path(cube_directory, "base.tif")
                                           , overwrite = TRUE
                                           , ret = "path"
                                           , force_new = FALSE
                                           , datatype = "INT1U"
                                           )
               , format = "file"
               )
  , tar_target(base_grid_path_coarse
               , envRaster::make_base_grid(aoi = extent_sf
                                           , out_res = settings$grain$res_x
                                           , out_epsg = settings$crs$proj
                                           , use_mask = extent_sf
                                           , out_file = fs::path(cube_directory_coarse, "base.tif")
                                           , overwrite = TRUE
                                           , ret = "path"
                                           , force_new = FALSE
                                           , datatype = "INT1U"
                                           )
               , format = "file"
               )
  ## dates --------
  , tar_target(name = max_date
               , paste0(as.numeric(format(Sys.Date(), "%Y")) - 1, "-12-31")
               )
  , tar_target(name = min_date
               , command = lubridate::as_date(max_date) -
                 lubridate::as.period(envFunc::find_name(settings, "run_time")) -
                 lubridate::as.period(envFunc::find_name(settings, "extent_time")) +
                 lubridate::as.period("P1D")
               )
  , tar_target(date_df
               , make_date_df(min_date = min_date
                              , max_date = max_date
                              , grain_time = envFunc::find_name(settings, "grain_time")
                              , run_time = envFunc::find_name(settings, "run_time")
                              , make_cube = settings_cube$make_cube
                              )
               , format = "parquet"
               )
  ## read me --------
  , tar_target(readme_file
               , "cubes.txt"
               , format = "file"
               )
  , tar_target(readme
               , fs::file_copy(readme_file
                               , fs::path(extent_dir, "ReadMe.txt")
                               , overwrite = TRUE
                               )
               , format = "file"
               )
  , tar_change(ras_layers
               , envRaster::ras_layers
               , change = fs::file_info(system.file("data/Rdata.rds", package = "envRaster"))$modification_time
               , format = "parquet"
               )
  , tar_target(lulayers
               , rio::export(ras_layers
                             , file = fs::path(extent_dir, "lookup_layers.csv")
                             )
               , format = "file"
               )
  )

