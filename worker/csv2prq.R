

library(jsonlite)
library(dplyr)
library(tidyr)
library(stringr)
library(glue)
library(readr)
library(arrow)


args <- commandArgs(trailingOnly = T)

src_dir <- args[1]
dest_dir <- args[2]

src_dir <- "temp/csv"
dest_dir <- "resource/org"

files <- list.files(src_dir, full.names = TRUE, recursive = TRUE)

files %>%
str_extract("[0-9]{8}") %>%
unique %>%
purrr::map(function(statcode){

    files %>%
    str_subset(statcode) %>%
    purrr::map_dfr(function(src){

        read_csv(src, col_types = cols(.default = "c"))

    }) %>%
    bind_rows %>%
    write_parquet(glue("{dest_dir}/{statcode}_catalog.parquet"))

})
