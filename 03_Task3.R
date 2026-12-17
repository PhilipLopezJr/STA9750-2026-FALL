library(sf)
library(dplyr)
library(httr2)

load_nyc_nta <- function(
    url = "https://s-media.nyc.gov/agencies/dcp/assets/files/zip/data-tools/bytes/neighborhood-tabulation-areas/nynta2020_26d.zip"
) {
  data_dir <- file.path("data", "mp03")
  if (!dir.exists(data_dir)) {
    dir.create(data_dir, recursive = TRUE)
  }
  
  zip_path <- file.path(data_dir, "nynta2020.zip")
  unzip_dir <- file.path(data_dir, "nynta2020")
  
  # Download if zip is missing or empty (0 bytes)
  if (!file.exists(zip_path) || file.info(zip_path)$size == 0) {
    httr2::request(url) |>
      httr2::req_user_agent(
        "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/128.0.0.0 Safari/537.36"
      ) |>
      httr2::req_headers(
        Referer = "https://nyc.gov"
      ) |>
      httr2::req_perform(path = zip_path)
  }
  
  # Look for the .shp file; if not found yet, unzip the archive
  shp_path <- list.files(
    unzip_dir,
    pattern = "\\.shp$",
    recursive = TRUE,
    full.names = TRUE
  )
  
  if (length(shp_path) == 0) {
    unzip(zip_path, exdir = unzip_dir)
    shp_path <- list.files(
      unzip_dir,
      pattern = "\\.shp$",
      recursive = TRUE,
      full.names = TRUE
    )
  }
  
  # Stop with a clear message if no .shp file was inside the zip
  if (length(shp_path) == 0) {
    stop("No .shp file found inside ", zip_path, ". Check that the URL points to a valid shapefile zip.")
  }
  
  nta_sf <- sf::st_read(shp_path[1], quiet = TRUE) |>
    dplyr::select(
      -dplyr::any_of(c("BoroCode", "NTAAbbrev", "Shape_Leng", "Shape_Area"))
    )
  
  return(nta_sf)
}

# Run the function
nyc_nta <- load_nyc_nta() 



