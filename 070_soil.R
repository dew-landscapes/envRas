
library(targets)
library(tarchetypes)
library(crew)

# tars -------
tars <- yaml::read_yaml("_targets.yaml")

# source ------
tar_source(c("R/save_soil_layer.R"
             , "R/make_cube_dir.R"
             )
           )

# tar options ------
envTargets::env_tar_option_set("soil")

targets::tar_option_set(trust_timestamps = TRUE)

# targets --------
targets <- list(
  ## settings -------
  ### setup -------
  tar_file_read(settings
                , fs::path(tars$setup$store, "objects", "settings")
                , readRDS(!!.x)
                )
  ### soil -------
  , tar_file_read(settings_soil
                  , "settings/soil.yaml"
                  , yaml::read_yaml(!!.x)
                  )
  ## cube directory ------
  , tar_target(cube_directory
               , make_cube_dir(set_scale = settings
                               , set_source = settings_soil
                               , cube_dir = settings$cube_dir
                               , is_static = TRUE
                               )
               )
  ### base grid path-------
  , tar_target(base_grid_path
               , targets::tar_read(base_grid_path, store = tars$setup$store)
               , format = "file"
               )
  ## download cube -------
  ## prep -------
  ### dates -------
  , tar_target(name = min_date
               , command = "static"
               )
  ### files --------
  , tar_target(layer_df
               , SLGACloud::getProductMetaData() |>
                 tibble::as_tibble() |>
                 dplyr::filter(Code %in% settings_soil$code
                               , isCurrentVersion == 1
                               , grepl("Modelled", Component)
                               ) |>
                 tidyr::nest(data = -c(Source, Code, Attribute)) |>
                 dplyr::mutate(out_file = fs::path(cube_directory
                                                   , paste0(Code, "__swm__", min_date, ".tif")
                                                   )
                               )
               , format = "parquet"
               )
  ## get soil data ------
  , tar_target(layer
               , save_soil_layer(paths_df = layer_df$data[[1]]
                                 , key = Sys.getenv("TERN_API_KEY")
                                 , grid_path = base_grid_path
                                 , out_file = layer_df$out_file
                                 , force_new = FALSE
                                 # dots to terra::project
                                 , overwrite = TRUE
                                 )
               , pattern = map(layer_df)
               , format = "file"
               , deployment = "main"
               )
)

