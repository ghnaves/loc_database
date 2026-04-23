library('DBI')
library('RSQLite')


# ---- Consultas em outros bancos
#db = loc_db_connect()


unique(
loc_sql("SELECT 
    p.location AS parent,
    p.location_id AS parent_id,
    c.location AS child,
    al.description AS p_admin_desc ,
    al.admin_level_id AS p_admin_code,
    lt.list_type
  FROM loc_locations_lists AS ll
  INNER JOIN loc_locations AS p
    ON p.location_id = ll.parent_location_id
  INNER JOIN loc_locations AS c
    ON c.location_id = ll.child_location_id
  INNER JOIN loc_locations_list_types AS lt
    ON lt.list_type_id = ll.list_type_id
  INNER JOIN loc_locations_admin_levels AS al
    ON al.admin_level_id = p.admin_level
  WHERE 
        lt.list_type = 'un_standard'
        AND p_admin_code IN (10,15)")$p_admin_desc)



