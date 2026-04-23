#Sys.setenv(GEOPR_LOC_DB_PATH = path.expand(here::here("database", "maps_catalog.sqlite")))

# loc_db_config.R ----

#' Retorna configuração do banco de dados
#'
#' @return lista com tipo e caminho do banco
loc_db_config <- function(db_path = NULL) {
  if(is.null(db_path)){
    # permite override via variável de ambiente
    db_path <- Sys.getenv("GEOPR_LOC_DB_PATH")
    
    if (db_path == "") {
      db_path <- here::here("database", "loc_catalog.sqlite")
    }
  }
  
  list(
    db_type = "sqlite",
    db_path = db_path
  )
}
