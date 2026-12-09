drop_if_exists <- function(con, tbl_name){
  if (DBI::dbExistsTable(con, tbl_name)){
    try(DBI::dbExecute(con, paste("drop table", tbl_name)), silent = TRUE)
    try(duckdb_unregister_arrow(con, tbl_name)            , silent = TRUE)
  }
  invisible()
}
