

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


files <- list.files(src_dir, full.names = TRUE, recursive = TRUE)

files %>%
str_extract("[0-9]{8}") %>%
unique %>%
purrr::map(function(statcode){

    dest <- glue("{dest_dir}/{statcode}_catalog.parquet")

    base <- files %>%
    str_subset(statcode) %>%
    purrr::map_dfr(function(src){

        read_csv(src, col_types = cols(.default = "c")) %>%
        filter(FORMAT != "DB")

    }) %>%
    bind_rows


    if (file.exists(dest)){

        ids <- base %>% select(`@id`,FORMAT) %>% mutate(flg = "1")

        read_parquet(dest) %>%
        left_join(ids, by = c("@id", "FORMAT")) %>%
        filter(is.na(flg)) %>%
        select(-flg) %>%
        bind_rows(base) %>%
        write_parquet(dest)
        

    } else {
        base %>% write_parquet(dest)
    }


})
