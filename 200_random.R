
library(targets)
library(tarchetypes)
library(crew)

# tars -------
tars <- yaml::read_yaml("_targets.yaml")

# source ------
tar_source(c("R/generate_random_points.R"))

# tar options -------
envTargets::env_tar_option_set("random"
                               , controller_local_args = list(workers =
                                                                envFunc::use_cores(absolute_max =
                                                                                     yaml::read_yaml("settings/cores.yaml")$process_cores)
                                                              , name = "controller_main"
                                                              )
                               )

tar_option_set(trust_timestamps = TRUE) # avoid hashing large tif files

list(
  # targets --------
  ## from setup -------
  ### settings -------
  tar_file_read(settings
                , fs::path(tars$setup$store, "objects", "settings")
                , readRDS(!!.x)
                )
  , tar_file_read(settings_random
                  , "settings/random.yaml"
                  , yaml::read_yaml(!!.x)
                  )
  ### extent -------
  , tar_file_read(extent_sf
                  , fs::path(tars$setup$store, "objects", "extent_sf")
                  , readRDS(!!.x)
                  )
  ## env_df (rasters) --------
  , tar_target(env_df
               , envRaster::prepare_env(set_list = list(extent = settings$extent, grain = settings$grain)
                                        , base_dir = settings$cube_dir
                                        , max_date_only = FALSE
                                        , exclude_list = list(layer = c("bcdev", "edev", "sdev"))
                                        )
               , format = "parquet"
               )
  ## random -------
  ### split ------
  , tar_target(base_grid_path
               , targets::tar_read(base_grid_path, store = tars$setup$store)
               , format = "file"
               )
  , tar_target(tiles_df
               , envTargets::make_tile_extents(base_grid_path = base_grid_path
                                               , aoi = extent_sf
                                               , tile_length = NULL
                                               , tile_size = 500000
                                               )
               , format = "parquet"
               )
  # generate random cells per tile
  , tar_target(random_points
               , generate_random_points(extent_df = tiles_df
                                        , base_grid_path = base_grid_path
                                        , samp_prop = settings_random$samp_prop
                                        , out_epsg = settings$crs$decdeg
                                        )
               , pattern = map(tiles_df)
               , format = "parquet"
               )
  ### apply ---------
  , tar_target(random_env
               , env_df |>
                 dplyr::mutate(random = purrr::map(path
                                                   , \(x) envRaster::add_raster_bin(ras = envRaster::make_env_stack(predictors = x)
                                                                                    , df = random_points
                                                                                    , add_val = TRUE
                                                                                    , crs_df = settings$crs$decdeg
                                                                                    ) |>
                                                     dplyr::filter(!is.na(cell_lat), !is.na(cell_long)) |>
                                                     tidyr::pivot_longer(cols = tidyselect::any_of(unique(env_df$name)))
                                                   )
                               )
               , pattern = map(env_df)
               , format = "parquet"
               )
  # always need to use 
  ## env info ------
  , tar_target(env_df_info
               , random_env |>
                 dplyr::mutate(random = purrr::map(random
                                                   , \(x) x |>
                                                     dplyr::select(- name) |>
                                                     envFunc::summarise_long_df()
                                                   )
                               ) |>
                 tidyr::unnest(cols = c(random)) |>
                 envRaster::add_env_info()
               , pattern = map(random_env)
               , format = "parquet"
               )
  )

