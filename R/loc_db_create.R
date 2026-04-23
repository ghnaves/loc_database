
loc_db_create <- function(db_path = NULL, overwrite = FALSE) {
  if (is.null(db_path)) {
    stop("O caminho do banco de dados deve ser fornecido.")
  }
  
  if (file.exists(db_path) && overwrite) {
    file.remove(db_path)
  }
  
  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON;")
  
  loc_db_create_tables(con)
  loc_db_create_indexes(con)
  loc_db_create_views(con)
  loc_db_create_log(con)
  
  invisible(TRUE)
}

loc_db_create_tables <- function(db, verbose = FALSE) {
  
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS loc_sources (
        source_id INTEGER PRIMARY KEY AUTOINCREMENT,
        source_key TEXT,
        source_type TEXT,
        title TEXT NOT NULL,
        author TEXT,
        publisher TEXT,
        source_year INTEGER,
        source_date TEXT,
        doi TEXT,
        url TEXT,
        urldate TEXT,
        abstract TEXT,
        keywords TEXT,
        citation TEXT,
        license TEXT,
        notes TEXT
    );"
  )
  
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS loc_locations_types (
        loc_type_id TEXT PRIMARY KEY,
        description TEXT NOT NULL,
        notes TEXT);"
  )
  
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS loc_locations_admin_levels (
        admin_level_id INTEGER PRIMARY KEY,
        description TEXT NOT NULL,
        label TEXT,
        notes TEXT
    );"
  )
  
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS loc_locations_code_types (
        code_type TEXT PRIMARY KEY,
        description TEXT NOT NULL,
        notes TEXT
    );"
  )
  
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS loc_locations_types (
        loc_type_id TEXT PRIMARY KEY,
        description TEXT NOT NULL,
        notes TEXT
    );"
  )
  
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS loc_locations (
        location_id INTEGER PRIMARY KEY,
        location TEXT NOT NULL,
        admin_level INTEGER  NOT NULL,
        loc_type TEXT  NOT NULL,
        notes TEXT,
        source_id INTEGER,

        FOREIGN KEY (source_id) REFERENCES loc_sources(source_id),
        FOREIGN KEY (loc_type) REFERENCES loc_locations_types(loc_type_id),
        FOREIGN KEY (admin_level) REFERENCES loc_locations_admin_levels(admin_level_id),
        UNIQUE (location, admin_level, loc_type, source_id)
    );"
  )
  
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS loc_locations_codes (
        location_code_id INTEGER PRIMARY KEY AUTOINCREMENT,
        location_id INTEGER NOT NULL,
        code TEXT NOT NULL,
        code_type TEXT NOT NULL,
        is_primary INTEGER NOT NULL DEFAULT 0,
        notes TEXT,
    
        FOREIGN KEY (location_id) REFERENCES loc_locations(location_id),
        FOREIGN KEY (code_type) REFERENCES loc_locations_code_types(code_type),
        UNIQUE (location_id, code, code_type),
        CHECK (is_primary IN (0, 1))
    );"
  )
  
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS loc_locations_list_types (
        list_type_id INTEGER PRIMARY KEY,
        list_type TEXT NOT NULL,
        notes TEXT,
        is_hierarchical INTEGER NOT NULL DEFAULT 0,
        CHECK (is_hierarchical IN (0, 1))
    );"
  )
  
  
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS loc_locations_lists (
        list_id INTEGER PRIMARY KEY AUTOINCREMENT,
        list_type_id INTEGER NOT NULL,
        parent_location_id INTEGER NOT NULL,
        child_location_id INTEGER NOT NULL,
        tree_level INTEGER,
        notes TEXT,
    
        FOREIGN KEY (list_type_id) REFERENCES loc_locations_list_types(list_type_id),
        FOREIGN KEY (parent_location_id) REFERENCES loc_locations(location_id),
        FOREIGN KEY (child_location_id) REFERENCES loc_locations(location_id),
        UNIQUE (parent_location_id, child_location_id, list_type_id)
    );"
  )
  
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS loc_locations_variants (
      location_id INTEGER NOT NULL,
      lang TEXT NOT NULL,
      variant TEXT NOT NULL,
      location_name TEXT NOT NULL,
      source_id INTEGER,
      
      PRIMARY KEY (location_id, lang, variant),
      FOREIGN KEY (source_id) REFERENCES loc_sources(source_id),
      FOREIGN KEY (location_id) REFERENCES loc_locations(location_id)
    );"
  )
  
  if (verbose) {
    return(DBI::dbListTables(db))
  }
  
  invisible(TRUE)
}

loc_db_create_indexes <- function(db, verbose = FALSE) {
  
  DBI::dbExecute(
    db,
    "CREATE INDEX IF NOT EXISTS idx_loc_locations_admin_level
     ON loc_locations(admin_level);"
  )
  
  if (verbose) {
    message("Índices criados com sucesso.")
  }
  
  invisible(TRUE)
}

loc_db_create_views <- function(db, verbose = FALSE) {
  
  DBI::dbExecute(db, "DROP VIEW IF EXISTS maps_locations;")
  
  DBI::dbExecute(
    db,
    "CREATE VIEW maps_locations AS
    SELECT
    l.location_id,
    
    (
      SELECT c.code
      FROM loc_locations_codes c
      WHERE c.location_id = l.location_id
      AND c.code_type = 'wpp_locid'
      LIMIT 1
    ) AS location_id_wpp,
    
    (
      SELECT c.code
      FROM loc_locations_codes c
      WHERE c.location_id = l.location_id
      AND c.code_type = 'iso2'
      LIMIT 1
    ) AS iso2_code,
    
    (
      SELECT c.code
      FROM loc_locations_codes c
      WHERE c.location_id = l.location_id
      AND c.code_type = 'iso3'
      LIMIT 1
    ) AS iso3_code,
    
    (
      SELECT c.code
      FROM loc_locations_codes c
      WHERE c.location_id = l.location_id
      AND c.code_type = 'sdmx'
      LIMIT 1
    ) AS sdmx_code,
    
    l.location AS location_name_wpp,
    
    (
      SELECT v.location_name
      FROM loc_locations_variants v
      WHERE v.location_id = l.location_id
      AND v.lang = 'pt-BR'
      AND v.variant = 'default'
      LIMIT 1
    ) AS location_name_ptbr,
    
    l.admin_level,
    ala.label AS admin_level_label,
    ala.description AS admin_level_description,
    l.loc_type,
    
    (
      SELECT p.location_id
      FROM loc_locations_lists ll
      INNER JOIN loc_locations_list_types lt
      ON lt.list_type_id = ll.list_type_id
      INNER JOIN loc_locations p
      ON p.location_id = ll.parent_location_id
      WHERE ll.child_location_id = l.location_id
      AND lt.list_type = 'un_standard'
      AND p.admin_level = 10
      LIMIT 1
    ) AS parent_id_region,
    
    (
      SELECT p.location
      FROM loc_locations_lists ll
      INNER JOIN loc_locations_list_types lt
      ON lt.list_type_id = ll.list_type_id
      INNER JOIN loc_locations p
      ON p.location_id = ll.parent_location_id
      WHERE ll.child_location_id = l.location_id
      AND lt.list_type = 'un_standard'
      AND p.admin_level = 10
      LIMIT 1
    ) AS parent_name_region,
    
    (
      SELECT p.location_id
      FROM loc_locations_lists ll
      INNER JOIN loc_locations_list_types lt
      ON lt.list_type_id = ll.list_type_id
      INNER JOIN loc_locations p
      ON p.location_id = ll.parent_location_id
      WHERE ll.child_location_id = l.location_id
      AND lt.list_type = 'un_standard'
      AND p.admin_level = 15
      LIMIT 1
    ) AS parent_id_subregion,
    
    (
      SELECT p.location
      FROM loc_locations_lists ll
      INNER JOIN loc_locations_list_types lt
      ON lt.list_type_id = ll.list_type_id
      INNER JOIN loc_locations p
      ON p.location_id = ll.parent_location_id
      WHERE ll.child_location_id = l.location_id
      AND lt.list_type = 'un_standard'
      AND p.admin_level = 15
      LIMIT 1
    ) AS parent_name_subregion
    
    FROM loc_locations l
    LEFT JOIN loc_locations_admin_levels ala
    ON ala.admin_level_id = l.admin_level
    WHERE admin_level IN (0,10, 15, 20);"
  )
  
  if (verbose) {
    message("Views criadas com sucesso.")
  }
  
  invisible(TRUE)
}

loc_db_create_log <- function(db, verbose = FALSE) {
  
  DBI::dbExecute(
    db,
    "CREATE TABLE IF NOT EXISTS loc_processing_log (
        log_id INTEGER PRIMARY KEY AUTOINCREMENT,
        table_name TEXT,
        endpoint TEXT,
        request_time TEXT,
        load_time TEXT,
        status TEXT,
        n_rows_raw INTEGER,
        n_rows_inserted INTEGER,
        response_hash TEXT,
        script_name TEXT,
        query_params TEXT,
        notes TEXT
    );"
  )
  
  if (verbose) {
    message("Tabela loc_processing_log criada com sucesso.")
  }
  
  invisible(TRUE)
}

loc_db_seed_domains <- function(db) {
  loc_db_seed_admin_levels
  maps_db_seed_locations_by_wpp(db)

  invisible(TRUE)
}

loc_db_seed_admin_levels <- function(db, verbose = FALSE) {
  admin_levels <- tibble::tribble(
    ~admin_level_id, ~description, ~label, ~notes,
    
    # Base global
    0L,  "Mundo", "Mundo", NA_character_,
    
    # Agrupamentos supranacionais (não territoriais estritos)
    5L,  "Agrupamento supranacional temático", "Grupo", "Ex.: Developed countries",
    6L,  "Grupo de renda supranacional", "Grupo", "Ex.: Income group",
    7L,  "Agrupamento especial", "Grupo", "Ex.: Special other (ONU)",
    8L,  "Agrupamento ad hoc", "Grupo", "Ex.: SIDS, grupos definidos sob demanda",
    
    # Estrutura geográfica global (ONU)
    10L, "Continente ou macro-região global", "Continente", NA_character_,
    12L, "Região ODS (SDG region)", "Região", "Classificação usada nos SDGs",
    15L, "Sub-região geográfica", "Sub-região", "Subregion (ONU)",
    16L, "Sub-região geográfica", "Sub-região", "Subregion (ONU)",
    
    # Territorial clássico
    20L, "País ou território nacional", "País", NA_character_,
    25L, "Região intermediária nacional", "Região", "Ex.: Norte, Nordeste",
    30L, "Unidade administrativa de 1º nível", "Estado", "Ex.: estado, província",
    40L, "Unidade administrativa local", "Município", NA_character_,
    45L, "Subunidade administrativa local", "Distrito/Bairro", NA_character_,
    
    # Agrupamento Territorial que totoliza outros agrupamentos (sum parent_id = sum loc_id)
    99L, "Agregador de Grupos", "Label/Separator", "Agrupamento Territorial que totoliza outros agrupamentos (útil para conferencias)"
  )
  
  response_hash = digest::digest(admin_levels, algo = "sha256")
  
  if (nrow(admin_levels) > 0) {
    DBI::dbWriteTable(
      conn = db,
      name = "loc_locations_admin_levels",
      value = admin_levels,
      append = TRUE
    )
  }
  
  loc_log_processing(
    db = db,
    table_name = "loc_locations_admin_levels",
    endpoint = NA_character_,
    request_time = Sys.time(),
    load_time = Sys.time(),
    status = "success",
    n_rows_raw = nrow(admin_levels),
    n_rows_inserted = nrow(admin_levels),
    response_hash = response_hash,
    script_name = "loc_db_seed_admin_levels",
    notes = "Carga inicial dos níveis administrativos para as localizações"
  )
  
  if (verbose) {
    message("Admin levels inseridos: ", nrow(admin_levels))
  }
  
  invisible(admin_levels)
}

loc_db_seed_locations_types <- function(db, verbose = FALSE) {
  loc_locations_types <- tibble::tribble(
    ~loc_type_id,                ~description,                                   ~notes,
    # --- Estrutura territorial ONU ---
    "un_world",                  "World (UN)",                                   "Nível global da ONU",
    "un_region",                 "UN region",                                    "Região geográfica da ONU",
    "un_subregion",              "UN subregion",                                 "Sub-região da ONU",
    "un_country_area",           "Country/Area (UN)",                            "País ou território na classificação da ONU",
    # --- Agregações ONU ---
    "un_development_group",      "UN development group",                          "Grupo de desenvolvimento (WPP)",
    "un_income_group",           "UN income group",                               "Grupo de renda (WPP)",
    "un_sdg_region",             "UN SDG region",                                 "Região dos Objetivos de Desenvolvimento Sustentável",
    "un_special_group",          "UN special group",                              "Grupo especial da ONU",
    "un_ad_hoc_group",           "UN ad hoc group",                               "Agrupamento ad hoc da ONU",
    "un_editorial_aggregate",    "UN editorial aggregate",                        "Agregador editorial (ex: Americas)",
    # --- IBGE ---
    "ibge_regiao",               "IBGE região",                                   "Grande região do Brasil",
    "ibge_uf",                   "IBGE unidade federativa",                       "Estado brasileiro",
    "ibge_municipio",            "IBGE município",                                "Município",
    "ibge_mesorregiao",          "IBGE mesorregião",                              "Classificação legada IBGE",
    "ibge_microrregiao",         "IBGE microrregião",                             "Classificação legada IBGE",
    "ibge_regiao_intermediaria", "IBGE região intermediária",                     "Nova regionalização IBGE",
    "ibge_regiao_imediata",      "IBGE região imediata",                          "Nova regionalização IBGE",
    "ibge_setor",                "IBGE setor censitário",                         "Unidade mínima censitária",
    # --- Outros ---
    "metropolitan_area",         "Metropolitan area",                             "Região metropolitana",
    "custom",                    "Custom grouping",                               "Agrupamentos definidos pelo usuário"
  )
  
  response_hash = digest::digest(loc_locations_types, algo = "sha256")
  
  if (nrow(loc_locations_types) > 0) {
    DBI::dbWriteTable(
      conn = db,
      name = "loc_locations_types",
      value = loc_locations_types,
      append = TRUE
    )
  }
  
  loc_log_processing(
    db = db,
    table_name = "loc_locations_types",
    endpoint = NA_character_,
    request_time = Sys.time(),
    load_time = Sys.time(),
    status = "success",
    n_rows_raw = nrow(loc_locations_types),
    n_rows_inserted = nrow(loc_locations_types),
    response_hash = response_hash,
    script_name = "loc_db_seed_locations_types",
    notes = "Carga inicial dos tipos de unidade territoriais"
  )
  
  if (verbose) {
    message("Tipos de localizações inseridos: ", nrow(loc_locations_types))
  }
  
  invisible(loc_locations_types)
}

download_locations_wpp = function(sheet, range) {
  destfile_onu <- here::here("data", "raw", "WPP2024_F01_LOCATIONS.xlsx")
  endpoint <- "https://population.un.org/wpp/assets/Excel%20Files/4_Metadata/WPP2024_F01_LOCATIONS.xlsx"
  
  dir.create(here::here("data", "raw"), recursive = TRUE, showWarnings = FALSE)
  
  if (!file.exists(destfile_onu)) {
    download.file(endpoint, destfile = destfile_onu, mode = "wb")
  }
  
  raw = readxl::read_xlsx(destfile_onu, range = range, sheet = sheet)
  names(raw) = snakecase::to_snake_case(names(raw))
  invisible(raw)
}

loc_db_seed_locations_code_types <- function(db, verbose = FALSE) {
  locations_code_types <- tibble::tribble(
    ~code_type,   ~description, ~notes, 
    "iso2",       "ISO 3166-1 alpha-2", NA_character_,
    "iso3",       "ISO 3166-1 alpha-3", NA_character_,
    "sdmx",       "SDMX statistical code", NA_character_,
    "wpp_locid",  "Location ID (UN WPP 2024)", NA_character_,
    "ibge",       "IBGE territorial codes", NA_character_
  )
  
  response_hash = digest::digest(locations_code_types, algo = "sha256")
  
  if (nrow(locations_code_types) > 0) {
    DBI::dbWriteTable(
      conn = db,
      name = "loc_locations_code_types",
      value = locations_code_types,
      append = TRUE
    )
  }
  
  loc_log_processing(
    db = db,
    table_name = "loc_locations_code_types",
    endpoint = NA_character_,
    request_time = Sys.time(),
    load_time = Sys.time(),
    status = "success",
    n_rows_raw = nrow(locations_code_types),
    n_rows_inserted = nrow(locations_code_types),
    response_hash = response_hash,
    script_name = "loc_db_seed_locations_code_types",
    notes = "Carga inicial dos tipos de códigos de localização (ISO, SDMX, etc.)"
  )
  
  if (verbose) {
    message("Locations Codes Types inseridos: ", nrow(locations_code_types))
  }
  
  invisible(locations_code_types)
}

loc_db_seed_locations_list_types <- function(db, verbose = FALSE) {
  request_time <- Sys.time()
  
  locations_list_types_raw = 
    download_locations_wpp(range = "A1:L9619", 
                           sheet = "Aggregation_Lists")
  
  new_locations_list_types = locations_list_types_raw %>%
    distinct(list_id, .keep_all = TRUE) %>%
    mutate(list_type_id = list_id,
           list_type = paste0('un', '_', stringr::str_to_lower(list_name)),
           list_type = stringr::str_replace_all(list_type, "un_un_","un_"),
           notes = NA_character_,
           is_hierarchical = if_else(list_type %in% c("un_standard"), 1L, 0L)) %>%
    select(list_type_id, list_type, notes, is_hierarchical)
  
  response_hash = digest::digest(new_locations_list_types, algo = "sha256")
  
  if (!DBI::dbExistsTable(db, "loc_locations_list_types")) {
    stop("Tabela não existe")
  }
  
  if (nrow(new_locations_list_types) > 0) {
    DBI::dbWriteTable(
      conn = db,
      name = "loc_locations_list_types",
      value = new_locations_list_types,
      append = TRUE
    )
  }
  
  loc_log_processing(
    db = db,
    table_name = "loc_locations_list_types",
    endpoint = NA_character_,
    request_time = request_time,
    load_time = Sys.time(),
    status = "success",
    n_rows_raw = nrow(new_locations_list_types),
    n_rows_inserted = nrow(new_locations_list_types),
    response_hash = response_hash,
    script_name = "loc_db_seed_loc_locations_list_types",
    notes = "Carga inicial dos tipos de lista de localizações"
  )
  
  if (verbose) {
    message("List Types inseridos: ", nrow(new_locations_list_types))
  }
  
  invisible(new_locations_list_types)
}

loc_db_seed_locations_lists_by_wpp <- function(db, verbose = FALSE) {
  
  request_time <- Sys.time()
  locations_lists_raw = 
    download_locations_wpp(range = "A1:L9619", 
                           sheet = "Aggregation_Lists")
  
  
  locations = loc_sql("select * from loc_locations")
  
  locations_lists = locations_lists_raw %>%
    mutate(list_type_id = list_id,
           parent_location_id = parent_id,
           child_location_id = loc_id,
           tree_level = tree_level,
           notes = NA_character_) %>%
    select(list_type_id, parent_location_id, child_location_id, tree_level, notes) %>%
    dplyr::semi_join(
      locations %>% dplyr::select(parent_location_id = location_id),
      by = "parent_location_id"
    ) %>%
    dplyr::semi_join(
      locations %>% dplyr::select(child_location_id = location_id),
      by = "child_location_id"
    )
  
  response_hash = digest::digest(locations_lists, algo = "sha256")
  
  if (!DBI::dbExistsTable(db, "loc_locations_lists")) {
    stop("Tabela não existe")
  }
  
  existing_locations_lists = DBI::dbGetQuery(
    db,
    "SELECT * 
     FROM loc_locations_lists;"
  )
  
  new_locations_lists = locations_lists %>%
    anti_join(existing_locations_lists, by = c("list_type_id", "parent_location_id", "child_location_id"))
  
  if (nrow(new_locations_lists) > 0) {
    DBI::dbWriteTable(
      conn = db,
      name = "loc_locations_lists",
      value = new_locations_lists,
      append = TRUE
    )
  }
  
  loc_log_processing(
    db = db,
    table_name = "loc_locations_lists",
    endpoint = NA_character_,
    request_time = request_time,
    load_time = Sys.time(),
    status = "success",
    n_rows_raw = nrow(locations_lists),
    n_rows_inserted = nrow(new_locations_lists),
    response_hash = response_hash,
    script_name = "loc_db_seed_locations_lists",
    notes = "Carga inicial dos relacionamentos entre as localizações/listas de localizações"
  )
  
  if (verbose) {
    message("List Types inseridos: ", nrow(new_locations_lists))
  }
  
  invisible(new_locations_lists)
}

loc_db_seed_locations_by_wpp <- function(db, verbose = FALSE) {
  request_time <- Sys.time()
  
  locations_raw = 
    download_locations_wpp(range = "A1:AX327", 
                           sheet = "DB")
  
  
  compat_admin = readxl::read_xlsx(here::here("data", "raw", "compatibilizacao.xlsx"),
                                   range = "A1:F15", sheet = "loc_locations_admin_levels") %>%
    select(admin_level_id, loc_type_wpp, loc_type_name_wpp)
  
  request_time <- Sys.time()
  
  source_id = DBI::dbGetQuery(db, "SELECT source_id FROM loc_sources WHERE source_key = 'un-desa2024a'")$source_id 
  
  locations = locations_raw %>% 
    mutate(location_id = loc_id)%>%
    rename(loc_type_wpp = loc_type,
           loc_type_name_wpp = loc_type_name) %>%
    filter(loc_type_wpp == 13) %>%
    inner_join(compat_admin, by = join_by("loc_type_wpp","loc_type_name_wpp")) %>%
    select(location_id, location, admin_level=admin_level_id, loc_type_wpp,loc_type_name_wpp) %>%
    rbind(tibble::tibble(
      location_id = 918,
      location = "Nothern America",
      admin_level = 15L,
      loc_type_wpp = 25L,
      loc_type_name_wpp = "Label/Separator")) %>%
    rbind(
      locations_raw %>% 
        mutate(location_id = loc_id)%>%
        rename(loc_type_wpp = loc_type,
               loc_type_name_wpp = loc_type_name) %>%
        filter(loc_type_wpp != 13) %>%
        inner_join(compat_admin %>%
                     select(-loc_type_name_wpp), by = join_by("loc_type_wpp")) %>%
        select(location_id, location, admin_level=admin_level_id, loc_type_wpp,loc_type_name_wpp)) %>%
    arrange(location_id)%>%
    mutate(notes = NA_character_,
           source_id = source_id,
           loc_type = case_when(
             loc_type_wpp == 1  ~ "un_world",
             loc_type_wpp == 2  ~ "un_region",
             loc_type_wpp == 3  ~ "un_subregion",
             loc_type_wpp == 4  ~ "un_country_area",
             loc_type_wpp == 5  ~ "un_development_group",
             loc_type_wpp == 12 ~ "un_sdg_region",
             loc_type_wpp == 13 & loc_type_name_wpp == "Income group" ~ "un_income_group",
             loc_type_wpp == 13 & loc_type_name_wpp == "Special other" ~ "un_special_group",
             loc_type_wpp == 14 ~ "un_ad_hoc_group",
             loc_type_wpp == 25 ~ "un_editorial_aggregate",
             TRUE ~ NA_character_
           )) %>%
    select(location_id, location, admin_level, loc_type, notes, source_id)
  
  locations_by_list_raw = 
    download_locations_wpp(range = "A1:L9619", 
                           sheet = "Aggregation_Lists")
  
  locations_by_list = locations_by_list_raw %>%
    rename(location_id = parent_id,
           location = parent_print_name,
           loc_type_wpp = parent_type_id,
           loc_type_name_wpp = parent_type_name) %>%
    filter(loc_type_wpp == 13) %>%
    inner_join(compat_admin, by = join_by("loc_type_wpp","loc_type_name_wpp")) %>%
    distinct(location_id, location, admin_level=admin_level_id, loc_type_wpp, loc_type_name_wpp) %>%
    rbind(locations_by_list_raw %>%
            rename(location_id = parent_id,
                   location = parent_print_name,
                   loc_type_wpp = parent_type_id,
                   loc_type_name_wpp = parent_type_name) %>%
            filter(loc_type_wpp != 13) %>%
            inner_join(compat_admin %>%
                         select(-loc_type_name_wpp), by = join_by("loc_type_wpp")) %>%
            distinct(location_id, location, admin_level=admin_level_id, loc_type_wpp, loc_type_name_wpp)) %>%
    arrange(location_id)%>%
    mutate(notes = NA_character_,
           source_id = source_id,
           loc_type = case_when(
             loc_type_wpp == 1  ~ "un_world",
             loc_type_wpp == 2  ~ "un_region",
             loc_type_wpp == 3  ~ "un_subregion",
             loc_type_wpp == 4  ~ "un_country_area",
             loc_type_wpp == 5  ~ "un_development_group",
             loc_type_wpp == 12 ~ "un_sdg_region",
             loc_type_wpp == 13 & loc_type_name_wpp == "Income group" ~ "un_income_group",
             loc_type_wpp == 13 & loc_type_name_wpp == "Special other" ~ "un_special_group",
             loc_type_wpp == 14 ~ "un_ad_hoc_group",
             loc_type_wpp == 25 ~ "un_editorial_aggregate",
             TRUE ~ NA_character_
           )) %>%
    select(location_id, location, admin_level, loc_type, notes, source_id) %>%
    anti_join(locations %>%
                select(location_id), by = "location_id")
  
  locations = bind_rows(locations, locations_by_list)
  
  if (!DBI::dbExistsTable(db, "loc_locations")) {
    stop("Tabela não existe")
  }
  
  existing_locations = DBI::dbGetQuery(
    db,
    "SELECT * 
     FROM loc_locations;"
  )
  
  new_locations = locations %>%
    anti_join(existing_locations, by = c("location_id"))
  
  response_hash = digest::digest(new_locations, algo = "sha256")

  if (nrow(new_locations) > 0) {
    DBI::dbWriteTable(
      conn = db,
      name = "loc_locations",
      value = new_locations,
      append = TRUE
    )
  }
  
  loc_log_processing(
    db = db,
    table_name = "loc_locations",
    endpoint = NA_character_,
    request_time = request_time,
    load_time = Sys.time(),
    status = "success",
    n_rows_raw = nrow(new_locations),
    n_rows_inserted = nrow(new_locations),
    response_hash = response_hash,
    script_name = "loc_db_seed_locations_by_wpp",
    notes = "Carga inicial das localizações a partir da base de localizações da ONU (WPP 2024)"
  )
  
  if (verbose) {
    message("List Types inseridos: ", nrow(new_locations))
  }
  
  invisible(new_locations)
}

loc_db_seed_locations_codes <- function(db, verbose = FALSE) {

  request_time <- Sys.time()
  
  codes_raw = download_locations_wpp(range = "A1:AX327", 
                                     sheet = "DB")
  codes = codes_raw %>% 
    mutate(location_id = loc_id,
           wpp_locid = as.character(loc_id),
           sdmx = as.character(sdmx_code),
           iso2 = iso_2_code,
           iso3 = iso_3_code) %>%
    select(location_id, wpp_locid, sdmx, iso2, iso3) %>%
    tidyr::pivot_longer(cols = c(wpp_locid, sdmx, iso2, iso3), 
                        names_to = "code_type", 
                        values_to = "code") %>%
    filter(!is.na(code))%>%
    mutate(is_primary = if_else(code_type == 'iso3', 1, 0),
           notes = NA_character_
           )
  
  if (!DBI::dbExistsTable(db, "loc_locations_code_types")) {
    stop("Tabela não existe")
  }
  
  existing_codes = DBI::dbGetQuery(
    db,
    "SELECT * 
     FROM loc_locations_codes;"
  )
  
  new_codes = codes %>%
    anti_join(existing_codes, by = c("location_id", "code", "code_type"))
  
  response_hash = digest::digest(new_codes, algo = "sha256")
  
  if (nrow(new_codes) > 0) {
    DBI::dbWriteTable(
      conn = db,
      name = "loc_locations_codes",
      value = new_codes,
      append = TRUE
    )
  }
  
  loc_log_processing(
    db = db,
    table_name = "loc_locations_codes",
    endpoint = NA_character_,
    request_time = request_time,
    load_time = Sys.time(),
    status = "success",
    n_rows_raw = nrow(codes),
    n_rows_inserted = nrow(new_codes),
    response_hash = response_hash,
    script_name = "loc_db_seed_locations_codes",
    notes = "Carga inicial dos códigos alternativos de localizações da ONU (WPP 2024)"
  )
  
  if (verbose) {
    message("List Types inseridos: ", nrow(new_codes))
  }
  
  invisible(new_codes)
}

loc_db_seed_locations_variants <- function(db, verbose = FALSE) {
  
  request_time = Sys.time()
  destfile_ibge <- here::here("data/raw", "paises_e_territorios_codigos_e_abreviacoes.xls")
  if(!file.exists(destfile_ibge)) {
    download.file('https://ftp.ibge.gov.br/Registro_Civil/Codigos_dos_paises/paises_e_territorios_codigos_e_abreviacoes.xls',
                  destfile = destfile_ibge, mode = "wb")
  }
  source_id = DBI::dbGetQuery(db, "SELECT source_id FROM loc_sources WHERE source_key = 'ibge2017c'")$source_id 
  
  # "CREATE TABLE IF NOT EXISTS loc_locations_variants (
  #     location_id INTEGER NOT NULL,
  #     lang TEXT NOT NULL,
  #     variant TEXT NOT NULL,
  #     location_name TEXT NOT NULL,
  #     source_id INTEGER,
  #     
  #     PRIMARY KEY (location_id, lang, variant),
  #     FOREIGN KEY (source_id) REFERENCES loc_sources(source_id),
  #     FOREIGN KEY (location_id) REFERENCES loc_locations(location_id)
  #   );"
  
  
  iso3 <- DBI::dbGetQuery(db, "SELECT location_id, code FROM loc_locations_codes WHERE code_type = 'iso3';")
  
  variants_ibge = readxl::read_xls(destfile_ibge,
                                    sheet = 'Planilha1',
                                    col_names = c('locationId_IBGE',
                                                  'location_name',
                                                  'location_iso3code'),
                                    range = 'A4:C244') %>%
    dplyr::filter(!is.na(location_iso3code)) %>%
    mutate(lang = 'pt-BR',
           variant = 'default',
           source_id = source_id)%>%
    inner_join(iso3, by = c("location_iso3code" = 'code'))%>%
    select(-locationId_IBGE, -location_iso3code)
  
  response_hash <- digest::digest(variants_ibge, algo = "sha256")
  
  if (nrow(variants_ibge) > 0) {
    DBI::dbWriteTable(
      conn = db,
      name = "loc_locations_variants",
      value = variants_ibge,
      append = TRUE
    )
  }
  
  loc_log_processing(
    db = db,
    table_name = "loc_locations_variants",
    endpoint = NA_character_,
    request_time = request_time,
    load_time = Sys.time(),
    status = "success",
    n_rows_raw = nrow(variants_ibge),
    n_rows_inserted = nrow(variants_ibge),
    response_hash = response_hash,
    script_name = "loc_db_seed_locations_variants",
    notes = "Carga inicial das variantes e traduções dos nomes das localizações da ONU (WPP 2024)"
  )
  
  if (verbose) {
    message("Variantes inseridas: ", nrow(variants_ibge))
  }
  
  invisible(variants_ibge)
}

loc_log_processing <- function(db,
                                table_name,
                                endpoint = NA_character_,
                                request_time = Sys.time(),
                                load_time = Sys.time(),
                                status = "success",
                                n_rows_raw = NA_integer_,
                                n_rows_inserted = NA_integer_,
                                script_name = NA_character_,
                                query_params = NA_character_,
                                response_hash = NA_character_,
                                notes = NA_character_,
                                asset_id = NA_integer_,
                                location_id = NA_integer_,
                                country_iso2 = NA_character_,
                                country_iso3 = NA_character_,
                                theme_name = NA_character_) {
  
  log_entry <- tibble::tibble(
    table_name = table_name,
    endpoint = endpoint,
    request_time = as.character(request_time),
    load_time = as.character(load_time),
    status = status,
    n_rows_raw = n_rows_raw,
    n_rows_inserted = n_rows_inserted,
    script_name = script_name,
    query_params = query_params,
    response_hash = response_hash,
    notes = notes,
    asset_id = asset_id,
    location_id = location_id,
    country_iso2 = country_iso2,
    country_iso3 = country_iso3,
    theme_name = theme_name
  )
  
  DBI::dbWriteTable(
    conn = db,
    name = "loc_processing_log",
    value = log_entry,
    append = TRUE
  )
  
  invisible(log_entry)
}






