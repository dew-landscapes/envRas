make_runtime_summary <- function(files_df
                                 , scale = 1
                                 , offset = 0
                                 , out_dir
                                 , force_new = TRUE
                                 , summ_stats = c("mean", "min", "max")
                                 ) {
  
  layer <- unique(files_df$layer)
  func <- unique(files_df$func)
  start_date <- min(files_df$start_date)
  
  result <- purrr::map(summ_stats
                        , \(func) {
                          
                          out_file <- fs::path(out_dir
                                               , paste0(layer
                                                        , "__"
                                                        , func
                                                        , "__"
                                                        , start_date
                                                        , ".tif"
                                                        )
                                               )
               
                          if(any(!file.exists(out_file), force_new)) {
                            
                            r <- terra::rast(files_df$path)
                            
                            terra::app(x = r
                                       , fun = func
                                       , filename = out_file
                                       , overwrite = TRUE
                                       , wopt = list(datatype = "INT2S")
                                       )
                            
                          }
                          
                          return(out_file)
                          
                        }
                        )
  
  return(unlist(result))
  
}
