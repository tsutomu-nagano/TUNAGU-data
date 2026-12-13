

library(jsonlite)
library(dplyr)
library(tidyr)
library(stringr)
library(glue)
library(readr)

readDATASET <- function(dataset){

    stat_name <- dataset$STAT_NAME %>% as_tibble %>% setNames(c("STATCODE", "STATNAME"))
    orgnization <- dataset$ORGANIZATION %>% as_tibble %>% setNames(c("KIKANCODE","KIKANNAME"))
    title <- dataset$TITLE %>% as_tibble %>% rename(TITLE_NAME = NAME)

    if (length(names(dataset$DESCRIPTION)) != 0){
        dataset$DESCRIPTION <- ""
    }


    dataset$STAT_NAME <- NULL
    dataset$ORGANIZATION <- NULL
    dataset$TITLE <- NULL

    datas <- dataset %>% as_tibble

    bind_cols(
        stat_name, orgnization, title, datas
    ) %>%
    return


}

readRESOURCE <- function(resource){



    if (length(names(resource)) == 0){
        resource %>%
        purrr::map_dfr(function(r){
            title <- r$TITLE %>% as_tibble %>% rename(TITLE_NAME = NAME)
            r$TITLE <- NULL
            datas <- r %>% as_tibble
            bind_cols(
                title, datas
            ) %>% return
        }) %>% return

    } else {
        title <- resource$TITLE %>% as_tibble %>% rename(TITLE_NAME = NAME)

        resource$TITLE <- NULL

        datas <- resource %>% as_tibble

        bind_cols(
            title, datas
        ) %>%
        return

    }



}

array_ <- function(x){

    if (length(names(x)) != 0){

        x <- list(x)

    }

    return(x)
}


args <- commandArgs(trailingOnly = T)

src_dir <- args[1]
dest_dir <- args[2]


if (dir.exists(dest_dir)){
    unlink(dest_dir, recursive = TRUE, force = TRUE)
}
dir.create(dest_dir, recursive = TRUE)

list.files(src_dir, full.names = TRUE, recursive = TRUE) %>%
purrr::map(function(src){

    statcode <- str_extract(src, "[0-9]{8}")

    filename <- str_replace(basename(src), "\\.json", "\\.csv")

    stat.dir <- glue("{dest_dir}/{statcode}")
    if (!dir.exists(stat.dir)){
        dir.create(stat.dir, recursive = TRUE)
    }

    dest <- glue("{stat.dir}/{filename}")

    print(dest)

    if (!file.exists(dest)){

        catalogs <- read_json(src)$GET_DATA_CATALOG$DATA_CATALOG_LIST_INF$DATA_CATALOG_INF

        catalogs %>%
        array_ %>%
        purrr::map_dfr(function(catalog){


            dataset <- catalog$DATASET %>% readDATASET

            resources <- catalog$RESOURCES$RESOURCE %>%
                         readRESOURCE

            # bind_cols(dataset, resources) %>% print

            bind_cols(dataset, resources) %>%
            mutate(across(everything(), ~ as.character(.x))) %>%
            return

        }) %>% bind_rows() %>%
        write_excel_csv(dest, quote = "all")

    }

    if (statcode == "00000000"){
        read_csv(dest, col_types = cols(.default = "c")) %>%
        mutate(key = STATCODE) %>%
        nest(data = -key) %>%
        mutate(w = purrr::pmap(
            list(key, data),
            function(key, data){

                div.dir <- glue("{dest_dir}/{key}")
                if (!dir.exists(div.dir)){
                    dir.create(div.dir, recursive = TRUE)
                }

                # ページごとに別ファイルにする（catalog_1.csv 固定だと
                # 複数ページある増分取得で前のページが上書きされて消える）
                data %>%
                write_excel_csv(glue("{div.dir}/{filename}"), quote = "all")

            }))
        
        unlink(stat.dir, recursive = TRUE, force = TRUE)
    }

})