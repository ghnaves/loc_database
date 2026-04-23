# maps_db_queries.R ----

loc_project_root <- function() {
  dirname(dirname(path.expand(Sys.getenv("GEOPR_LOC_DB_PATH"))))
}

loc_rel_path <- function(full_path, project_root = maps_project_root()) {
  full_path <- normalizePath(full_path, winslash = "/", mustWork = FALSE)
  project_root <- normalizePath(project_root, winslash = "/", mustWork = FALSE)
  
  sub(paste0("^", project_root, "/?"), "", full_path)
}

loc_abs_path <- function(rel_path, project_root = maps_project_root()) {
  file.path(project_root, rel_path)
}


# =========================================================
# 1. CONSULTAS SQL BÁSICAS
# =========================================================

#' Executa uma consulta SQL e retorna data.frame
#'
#' @param query string SQL
#' @return data.frame
loc_sql <- function(query, con = NULL, db_path = NULL) {
  if (is.null(con)) {
    con <- loc_db_connect(db_path = db_path)
    on.exit(loc_db_disconnect(con), add = TRUE)
  }
  
  DBI::dbGetQuery(con, query)
}


# =========================================================
# 2. INSPEÇÃO DO BANCO
# =========================================================
#' Lista todos os objetos do banco
#'
#' @return vetor de nomes
loc_db_list_objects <- function(con = NULL, db_path = NULL) {
  if (is.null(con)) {
    con <- loc_db_connect(db_path = db_path)
    on.exit(loc_db_disconnect(con), add = TRUE)
  }
  
  DBI::dbGetQuery(
    con,
    "SELECT type, name 
     FROM sqlite_master
     ORDER BY type, name;"
  )
}


#' Lista tabelas e views do banco
#'
#' @return vetor de nomes
loc_db_list_tables <- function(con = NULL, db_path = NULL) {
  if (is.null(con)) {
    con <- loc_db_connect(db_path = db_path)
    on.exit(loc_db_disconnect(con), add = TRUE)
  }
  
  DBI::dbListTables(con)
}

#' Lista tabelas e views do banco
#'
#' @return vetor de nomes
loc_db_list_views <- function(con = NULL, db_path = NULL) {
  if (is.null(con)) {
    con <- loc_db_connect(db_path = db_path)
    on.exit(loc_db_disconnect(con), add = TRUE)
  }
  
  DBI::dbGetQuery(
    con,
    "SELECT name 
     FROM sqlite_master 
     WHERE type = 'view'
     ORDER BY name;"
  )$name
}

#' Lista campos de uma tabela
#'
#' @param table_name nome da tabela
#' @return vetor de nomes das colunas
loc_db_list_fields <- function(table_name, con = NULL, db_path = NULL) {
  if (is.null(con)) {
    con <- loc_db_connect(db_path = db_path)
    on.exit(loc_db_disconnect(con), add = TRUE)
  }
  
  DBI::dbListFields(con, table_name)
}

#' Verifica se tabela/view existe
#'
#' @param table_name nome da tabela
#' @return lógico
loc_db_table_exists <- function(table_name, con = NULL, db_path = NULL) {
  if (is.null(con)) {
    con <- loc_db_connect(db_path = db_path)
    on.exit(loc_db_disconnect(con), add = TRUE)
  }
  table_name %in% loc_db_list_tables(con)
}
