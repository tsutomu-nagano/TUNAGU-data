library(dplyr)
library(httr)
library(httr2)
library(glue)
library(readr)
library(tidyr)
library(stringr)
library(rvest)
library(jsonlite)


get_catalog_core <- function(statcode, appid, dest){

    stat.dir <- glue("{dest}/{statcode}")
    print(stat.dir)
    if (!dir.exists(stat.dir)){
        dir.create(stat.dir, recursive = TRUE)
    }

    url <- glue("https://api.e-stat.go.jp/rest/3.0/app/json/getDataCatalog?appId={appid}&statsCode={statcode}&startPosition=1&limit=1&updatedDate=20260805")
    print(url)

    res <- RETRY(
            "GET",
            url,
            times = 5,          # 最大リトライ回数
            pause_base = 1,     # 待機秒（指数バックオフのベース）
            pause_cap = 10      # 最大待機秒
            )

    total <- content(res)$GET_DATA_CATALOG$DATA_CATALOG_LIST_INF$NUMBER

    print(total)

    if (total > 0){

        count <- 100
        for (i in seq(1, total, by = count)) {

            dest <- glue("{stat.dir}/catalog_{i}.json")

            if (!file.exists(dest)){

                url <- glue("https://api.e-stat.go.jp/rest/3.0/app/json/getDataCatalog?appId={appid}&statsCode={statcode}&startPosition={i}&limit={count}&updatedDate=20260805")
                res <- RETRY("GET", url)

                txt <- content(res, as = "text", encoding = "UTF-8")

                # JSONとしてパース → pretty化
                json_obj <- fromJSON(txt)

                # pretty形式で保存（UTF-8）
                write_json(json_obj, dest, pretty = TRUE, auto_unbox = TRUE)

                print(dest)

            }

        }

    }


}





get_catalog <- function(appid, dest_dir){

    url <- glue("https://www.e-stat.go.jp/stat-search?page=1")


    res <- request(url) %>%
            req_method("GET") %>%
            # req_retry(max_tries = 5) %>%
            req_perform()
    
    pageText <- resp_body_html(res) %>%
                html_element("body") %>%
                html_element("div.stat-paginate-index.rig") %>%
                html_text()

    last_page <- as.integer(str_match(pageText, "([0-9]+)/([0-9]+)ページ")[1,3])
    # last_page <- 1

    1:last_page %>% 
    purrr::map(function(page){

        print(glue("{page} PAGE"))
        url <- glue("https://www.e-stat.go.jp/stat-search?page={page}")
        res <- request(url) %>%
                req_method("GET") %>%
                # req_retry(max_tries = 5) %>%
                req_perform()
                
        doc <- resp_body_html(res) %>% html_element("body")

        doc %>%
        html_elements('span.stat-title') %>%
        html_text() %>%
        str_subset("[0-9]{8}") %>%
        # .[2] %>%
        purrr::map(function(statcode){
            get_catalog_core(statcode, appid, dest_dir)
        })

    })

}



appid <- Sys.getenv("APPID")

get_catalog(appid, "temp/json")
