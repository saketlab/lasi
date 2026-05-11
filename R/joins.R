LASI_JOINS <- list(
  individual_biomarker = list(
    left = "individual",
    right = "biomarker",
    sql = paste0(
      "SELECT i.*, b.* EXCLUDE (hhid, prim_key, stateid, state, ssuid, ",
      "residence, stateindividualweight, indiaindividualweight, source) ",
      "FROM individual i LEFT JOIN biomarker b USING (prim_key)"
    )
  ),
  individual_household = list(
    left = "individual",
    right = "household",
    sql = paste0(
      "SELECT i.*, h.* EXCLUDE (hhid, stateid, state, ssuid, ",
      "residence, source) ",
      "FROM individual i LEFT JOIN household h USING (hhid)"
    )
  ),
  individual_hh_roster = list(
    left = "individual",
    right = "hh_roster",
    sql = paste0(
      "SELECT i.*, r.* EXCLUDE (hhid, stateid, state, ssuid, ",
      "residence, cv_stateweight, cv_indiaweight, source) ",
      "FROM individual i LEFT JOIN hh_roster r USING (hhid)"
    )
  ),
  hh_roster_cv_member = list(
    left = "hh_roster",
    right = "cv_memberfile",
    sql = paste0(
      "SELECT r.*, m.* EXCLUDE (hhid, stateid, state, ssuid, ",
      "residence, cv_stateweight, cv_indiaweight, source, metrocity) ",
      "FROM hh_roster r LEFT JOIN cv_memberfile m USING (hhid)"
    )
  ),
  household_community = list(
    left = "household",
    right = "community",
    sql = paste0(
      "SELECT h.*, c.* EXCLUDE (ssuid, source) ",
      "FROM household h LEFT JOIN community c USING (ssuid)"
    )
  ),
  individual_dbs = list(
    left = "individual",
    right = "dbs",
    sql = paste0(
      "SELECT i.*, d.* EXCLUDE (prim_key, hhid, stateid, state, ssuid, source) ",
      "FROM individual i LEFT JOIN dbs d USING (prim_key)"
    )
  ),
  individual_spirometry = list(
    left = "individual",
    right = "spirometry",
    sql = paste0(
      "SELECT i.*, s.* EXCLUDE (prim_key, hhid, stateid, state, ssuid, source) ",
      "FROM individual i LEFT JOIN spirometry s USING (prim_key)"
    )
  )
)

LASI_VIEW_NAMES <- names(LASI_JOINS)

.register_views <- function(con) {
  available <- DBI::dbListTables(con)
  for (view_name in names(LASI_JOINS)) {
    spec <- LASI_JOINS[[view_name]]
    if (!spec$left %in% available || !spec$right %in% available) next
    tryCatch(
      DBI::dbExecute(
        con,
        sprintf(
          "CREATE OR REPLACE VIEW %s AS %s",
          DBI::dbQuoteIdentifier(con, view_name), spec$sql
        )
      ),
      error = function(e) {
        cli::cli_warn("Could not register view {.val {view_name}}: {e$message}")
      }
    )
  }
}
