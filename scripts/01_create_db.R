
source('scripts/loc_init.R')

loc_db_create(Sys.getenv("GEOPR_LOC_DB_PATH"), overwrite = TRUE)

db = loc_db_connect()

loc_db_list_tables(db)

loc_db_seed_source_from_bib(db, "data/raw/locations_wpp_source.bib")
loc_db_seed_source_from_bib(db, "data/raw/locations_ibge_variants_source.bib")
loc_sql("select * from loc_sources")


loc_db_seed_locations_types(db)
loc_sql("select * from loc_locations_types")

loc_db_seed_admin_levels(db)
loc_sql("select * from loc_locations_admin_levels")

loc_db_seed_locations_code_types(db)
loc_sql("select * from loc_locations_code_types")

loc_db_seed_locations_list_types(db)
loc_sql("select * from loc_locations_list_types")

loc_db_seed_locations_by_wpp(db)
loc_sql("select * from loc_locations")

loc_db_seed_locations_lists_by_wpp(db)
loc_sql("select * from loc_locations_lists")

loc_db_seed_locations_codes(db)
loc_sql("select * from loc_locations_codes")

loc_db_seed_locations_variants(db)
loc_sql("select * from loc_locations_variants")


loc_db_disconnect(db)

loc_db_list_tables()