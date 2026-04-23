# loc_db_connection.R ----

#' Conecta ao banco de dados
#'
#' @return objeto de conexão DBI
loc_db_connect <- function(db_path = NULL) {
  cfg <- loc_db_config(db_path)
  
  if (cfg$db_type == "sqlite") {
    if (!file.exists(cfg$db_path)) {
      stop("Banco não encontrado em: ", cfg$db_path)
    }
    
    con <- DBI::dbConnect(
      RSQLite::SQLite(),
      dbname = cfg$db_path
    )
    
    DBI::dbExecute(con, "PRAGMA foreign_keys = ON;")
    return(con)
  }
  
  stop("Tipo de banco não suportado: ", cfg$db_type)
}


#' Desconecta do banco
loc_db_disconnect <- function(con) {
  if (!is.null(con) && DBI::dbIsValid(con)) {
    DBI::dbDisconnect(con)
  }
}

#' Executa expressão com conexão segura
#'
#' @param code expressão que usa o objeto `con`
loc_db_execute <- function(code) {
  con <- loc_db_connect()
  on.exit(loc_db_disconnect(con), add = TRUE)
  
  env <- parent.frame()
  env$con <- con
  
  eval(substitute(code), envir = env)
}