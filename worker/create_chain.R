
library(arrow)
library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(digest)


args <- commandArgs(trailingOnly = T)

src_dir <- args[1]
dest_dir <- args[2]

src_dir <- "resource/org"
dest_dir <- "resource/chain"


if (dir.exists(dest_dir)){
    unlink(dest_dir, recursive = TRUE, force = TRUE)
}
dir.create(dest_dir)


# 時間軸でのパネル
list.files(src_dir, full.names = TRUE) %>%
purrr::map(function(src){

    statcode <- str_extract(basename(src), "[0-9]{8}")

    base <- read_parquet(src) %>% 
            mutate(across(everything() , ~ replace_na(.x, "")))

    # teikyo <- base %>%
    #           select(starts_with("TABULATION")) %>%
    #           distinct %>%
    #           arrange %>%
    #           mutate(list_id = dplyr::row_number()) %>%
    #           mutate(list_id = paste0(statcode, str_pad(list_id, side = "left", pad = "0", width = 6))) %>%
    #           relocate(list_id)

    # keys <- teikyo %>% select(-list_id) %>% names

    chain <- base %>%
    filter(!FORMAT %in% c("DB","PDF","XML")) %>%
    select(URL, LANDING_PAGE,FORMAT, starts_with("TABULATION"), SURVEY_DATE, COLLECT_AREA,TABLE_CATEGORY,TABLE_NO,TABLE_NAME,TABLE_SUB_CATEGORY1,TABLE_SUB_CATEGORY2,TABLE_SUB_CATEGORY3) %>%

    mutate(TABLE_NAME = str_replace_all(TABLE_NAME, "（第[０-９0-9]+?表）", "")) %>%
    mutate(TABLE_NAME = str_replace_all(TABLE_NAME, "第[０-９0-9]+?表", "")) %>%

    extract(URL, into = c("statinfid"), regex = "statInfId=(.+?)&", remove = FALSE) %>%

    select(-URL) %>%
    nest(FORMATs =  FORMAT) %>%
    mutate(FORMAT = purrr::map(FORMATs, function(data){

        data %>% pull(FORMAT) %>% str_c(collapse = ",") %>% return


    })) %>%
    unnest(FORMAT) %>%
    unite(KEY, starts_with("TABULATION"), "TABLE_NAME", starts_with("TABLE_SUB_")) %>%


    # separate("SURVEY_DATE", into = c("SURVEY_DATE.FROM","SURVEY_DATE.TO"), sep = "-") %>%
    extract(
    SURVEY_DATE,
    into = c("SURVEY_DATE.FROM", "SURVEY_DATE.TO"),
    regex = "^([^-]+)(?:-(.+))?$",
    remove = TRUE
    ) %>%

    mutate(SURVEY_DATE.TO = if_else(SURVEY_DATE.TO == "", SURVEY_DATE.FROM, SURVEY_DATE.TO)) %>%
    mutate(SURVEY_DATE.FROM = if_else(str_length(SURVEY_DATE.FROM) == 4, paste0(SURVEY_DATE.FROM, "01"), SURVEY_DATE.FROM)) %>%
    mutate(SURVEY_DATE.TO = if_else(str_length(SURVEY_DATE.TO) == 4, paste0(SURVEY_DATE.TO, "12"), SURVEY_DATE.TO)) %>%


    mutate(KEY = str_replace_all(KEY, "（平成[０-９0-9]+年[０-９0-9]+月[０-９0-9]+日現在）", "")) %>%
    rowwise() %>%
    mutate(key_hash = digest(KEY,algo = "sha256")) %>%
    arrange(KEY, SURVEY_DATE.FROM, SURVEY_DATE.TO) %>%
    group_by(key_hash) %>%
    mutate(seq_no = dplyr::row_number(), count = n()) %>%
    ungroup %>%
    filter(count >= 2) 

    if (nrow(chain) >= 1){
        chain %>%
        select(key_hash, seq_no, statinfid, SURVEY_DATE.FROM, SURVEY_DATE.TO, FORMAT) %>%
        mutate(relation_type = "time") %>%
        write_excel_csv(glue("{dest_dir}/{statcode}_chain.csv"), quote = "all")
    }




}) 

