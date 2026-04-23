
# "CREATE TABLE IF NOT EXISTS loc_processing_log (
#         log_id INTEGER PRIMARY KEY AUTOINCREMENT,
#         table_name TEXT,
#         endpoint TEXT,
#         request_time TEXT,
#         load_time TEXT,
#         status TEXT,
#         n_rows_raw INTEGER,
#         n_rows_inserted INTEGER,
#         response_hash TEXT,
#         script_name TEXT,
#         query_params TEXT,
#         notes TEXT
#     );"


loc_log_processing <- function(db,
                                table_name,
                                endpoint = NA_character_,
                                request_time = Sys.time(),
                                load_time = Sys.time(),
                                status = "success",
                                n_rows_raw = NA_integer_,
                                n_rows_inserted = NA_integer_,
                                response_hash = NA_character_,
                                script_name = NA_character_,
                                query_params = NA_character_,
                                notes = NA_character_) {
  
  log_entry <- tibble::tibble(
    table_name = table_name,
    endpoint = endpoint,
    request_time = as.character(request_time),
    load_time = as.character(load_time),
    status = status,
    n_rows_raw = n_rows_raw,
    n_rows_inserted = n_rows_inserted,
    response_hash = response_hash,
    script_name = script_name,
    query_params = query_params,
    notes = notes,
  )
  
  DBI::dbWriteTable(
    conn = db,
    name = "loc_processing_log",
    value = log_entry,
    append = TRUE
  )
  
  invisible(log_entry)
}



loc_db_seed_source_from_bib <- function(db, bib_file, entry = 1, verbose = FALSE) {
  request_time <- Sys.time()
  
  source_row <- bibutils::bib_entry_to_tibble(bib_file, entry = entry)
  
  existing <- DBI::dbReadTable(db, "loc_sources")
  
  already_exists <- if (!is.na(source_row$doi) && nzchar(source_row$doi)) {
    existing |>
      dplyr::filter(!is.na(doi), doi == source_row$doi)
  } else {
    existing |>
      dplyr::filter(
        !is.na(title),
        title == source_row$title,
        source_year == source_row$source_year
      )
  }
  
  n_inserted <- 0L
  
  if (nrow(already_exists) == 0) {
    DBI::dbWriteTable(
      conn = db,
      name = "loc_sources",
      value = source_row,
      append = TRUE
    )
    n_inserted <- 1L
  }
  
  response_hash <- digest::digest(file = bib_file, algo = "sha256")
  
  loc_log_processing(
    db = db,
    table_name = "loc_sources",
    endpoint = normalizePath(bib_file),
    request_time = request_time,
    load_time = Sys.time(),
    status = "success",
    n_rows_raw = 1L,
    n_rows_inserted = n_inserted,
    script_name = "loc_db_seed_source_from_bib",
    response_hash = response_hash,
    notes = "Registro de fonte bibliográfica a partir de arquivo BibTeX"
  )
  
  if (verbose) {
    if (n_inserted == 1L) {
      message("Fonte inserida: ", source_row$title)
    } else {
      message("Fonte já existente no banco: ", source_row$title)
    }
  }
  
  source_id <- loc_sql(
    paste0(
      "select source_id from loc_sources where source_key = '",
      source_row$source_key,
      "'"
    )
  )$source_id
  
  invisible(source_row |> dplyr::mutate(source_id = source_id))
}

loc_compute_file_hash <- function(path) {
  if (dir.exists(path)) {
    files <- list.files(path, recursive = TRUE, full.names = TRUE)
    return(digest::digest(
      paste(vapply(files, digest::digest, file = TRUE, FUN.VALUE = character(1)), collapse = ""),
      algo = "xxhash64"
    ))
  } else {
    return(digest::digest(file = path, algo = "xxhash64"))
  }
}


loc_db_attach_location_id <- function(db, new_assets, register_all_meta = TRUE) {
  
  if (nrow(new_assets) == 0) {
    return(new_assets)
  }
  
  if (register_all_meta) {
    
    res <- DBI::dbGetQuery(
      db,
      "SELECT asset_id, file_hash, file_path FROM map_assets"
    ) |>
      dplyr::filter(file_hash %in% new_assets$file_hash)
    
    new_assets_with_id <- new_assets |>
      dplyr::left_join(res, by = c("file_hash", "file_path"))
    
  } else {
    
    res <- DBI::dbGetQuery(
      db,
      "SELECT asset_id, file_path FROM map_assets"
    ) |>
      dplyr::filter(file_path %in% new_assets$file_path)
    
    new_assets_with_id <- new_assets |>
      dplyr::left_join(res, by = "file_path")
  }
  
  return(new_assets_with_id)
}
