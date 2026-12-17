library(tidyverse)

load_nyc_pluto <- function(
    cache_file = "data/mp03/nyc_pluto.csv",
    limit = 25000,
    select_cols = NULL
) {
  # i. Check if the final combined CSV is already cached locally
  if (file.exists(cache_file)) {
    message("Loading cached PLUTO data from: ", cache_file)
    if (!is.null(select_cols)) {
      return(readr::read_csv(cache_file, col_select = all_of(select_cols), show_col_types = FALSE))
    }
    return(readr::read_csv(cache_file, show_col_types = FALSE))
  }
  
  dir.create(dirname(cache_file), recursive = TRUE, showWarnings = FALSE)
  chunk_dir <- file.path(dirname(cache_file), "pluto_chunks")
  dir.create(chunk_dir, recursive = TRUE, showWarnings = FALSE)
  
  # Exact SODA2 CSV API endpoint you verified
  base_url <- "https://data.cityofnewyork.us/resource/64uk-42ks.csv"
  
  # Use Windows native wininet stack (matches browser connection behavior)
  dl_method <- if (.Platform$OS.type == "windows") "wininet" else "auto"
  
  chunks <- list()
  offset <- 0
  page <- 1
  
  repeat {
    chunk_file <- file.path(chunk_dir, sprintf("pluto_page_%03d.rds", page))
    
    # Resume from saved page if interrupted mid-download
    if (file.exists(chunk_file)) {
      message(sprintf("Loading cached page %d (offset = %d)...", page, offset))
      chunk <- readRDS(chunk_file)
    } else {
      message(sprintf("Downloading PLUTO page %d (offset = %d, limit = %d)...", page, offset, limit))
      
      # Build URL with $limit and $offset
      query_url <- sprintf("%s?$limit=%d&$offset=%d", base_url, as.integer(limit), as.integer(offset))
      if (!is.null(select_cols)) {
        query_url <- paste0(query_url, "&$select=", paste(select_cols, collapse = ","))
      }
      
      tmp_csv <- tempfile(fileext = ".csv")
      
      # Download with up to 3 retries if a transient network glitch occurs
      success <- FALSE
      for (attempt in 1:3) {
        tryCatch({
          utils::download.file(query_url, destfile = tmp_csv, method = dl_method, quiet = TRUE)
          success <- TRUE
        }, error = function(e) {
          message(sprintf("  Attempt %d failed (%s). Retrying in 3s...", attempt, e$message))
          Sys.sleep(3)
        })
        if (success) break
      }
      
      if (!success) {
        stop("Failed to download page ", page, " after 3 attempts. Re-run the function to resume from page ", page, ".")
      }
      
      # Read all columns as character initially so bind_rows() never hits type conflicts across batches
      chunk <- readr::read_csv(
        tmp_csv,
        col_types = cols(.default = col_character()),
        show_col_types = FALSE
      )
      unlink(tmp_csv)
      
      saveRDS(chunk, chunk_file)
      Sys.sleep(0.5) # Polite pause between API calls
    }
    
    # Stop if 0 rows returned
    if (nrow(chunk) == 0) break
    
    chunks[[page]] <- chunk
    
    # Stop when fewer rows than `limit` are returned (end of dataset reached)
    if (nrow(chunk) < limit) break
    
    offset <- offset + limit
    page <- page + 1
  }
  
  # iii. Combine all API responses using dplyr::bind_rows()
  pluto_combined <- dplyr::bind_rows(chunks)
  
  # iv. Save combined dataset as CSV and read back with readr::read_csv()
  readr::write_csv(pluto_combined, cache_file)
  message("Saved full PLUTO dataset (", nrow(pluto_combined), " rows) to: ", cache_file)
  
  # Clean up temporary page files once the full CSV is safely written
  unlink(chunk_dir, recursive = TRUE)
  
  readr::read_csv(cache_file, show_col_types = FALSE)
}
# Select necessary columns for exploratory analysis
pluto_cols <- c(
  "bbl",
  "borough",
  "bct2020",
  "officearea",
  "unitsres",
  "resarea",
  "comarea",
  "bldgarea",
  "landuse",
  "numfloors",
  "latitude",
  "longitude"
)

pluto_df <- load_nyc_pluto(select_cols = pluto_cols)

