
library(DBI)
library(RPostgres)
library(dplyr)
library(readr)

con <- DBI::dbConnect(
  RPostgres::Postgres(),
  dbname   = Sys.getenv("PGDATABASE"),
  host     = Sys.getenv("PGHOST"),
  port     = Sys.getenv("PGPORT"),
  user     = Sys.getenv("PGUSER"),
  password = Sys.getenv("PGPASSWORD"),
  sslmode  = "require"
)

DBI::dbExecute(
  con,
  "TRUNCATE TABLE file_relations;"
)

list.files("resource/chain", full.names = TRUE) %>%
purrr::map(function(src){

  readr::read_csv(src, col_types = cols(.default = "c")) %>% 
  rename(
    survey_date_from = `SURVEY_DATE.FROM`,
    survey_date_to   = `SURVEY_DATE.TO`,
    format           = FORMAT
  ) %>%
  DBI::dbAppendTable(
    con,
    "file_relations",
    .
  )

})


DBI::dbDisconnect(con)