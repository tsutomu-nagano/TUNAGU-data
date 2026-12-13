library(dplyr)
library(httr)
library(httr2)
library(glue)
library(readr)
library(tidyr)
library(stringr)
library(rvest)
library(jsonlite)

# e-Stat への負荷配慮: APIリクエスト間の待機秒（環境変数で変更可）
sleep_sec <- as.numeric(Sys.getenv("ESTAT_SLEEP_SEC", "1"))

# 取得結果のマニフェスト行を作る。
# csv2prq.R の full（置換）マージは、このマニフェストで
# 「取得が完全だった」ことを確認できた調査だけを置換する。
manifest_row <- function(statcode, total, pages_expected, pages_fetched, status){
    tibble(
        statcode = replace_na(statcode, "00000000"),
        total_datasets = as.integer(total),
        pages_expected = as.integer(pages_expected),
        pages_fetched = as.integer(pages_fetched),
        status = status
    )
}

get_catalog_core <- function(statcode = NA, appid, dest, updated_date = NA){

    print(statcode)

    stat.dir <- glue("{dest}/{replace_na(statcode,'00000000')}")

    if (is.na(statcode)){
        statcode.condition <- ""
    } else {
        statcode.condition <- glue("&statsCode={statcode}")
    }

    if (is.na(updated_date)){
        updated_date.condition <- ""
    } else {
        updated_date.condition <- glue("&updatedDate={updated_date}")
    }


    url <- glue("https://api.e-stat.go.jp/rest/3.0/app/json/getDataCatalog?appId={appid}{statcode.condition}&startPosition=1&limit=1{updated_date.condition}")

    res <- RETRY(
            "GET",
            url,
            times = 5,          # 最大リトライ回数
            pause_base = 1,     # 待機秒（指数バックオフのベース）
            pause_cap = 10      # 最大待機秒
            )

    if (status_code(res) != 200){
        print(glue("ERROR: statcode={statcode} status={status_code(res)}"))
        return(manifest_row(statcode, NA, NA, 0, "error"))
    }

    total <- content(res)$GET_DATA_CATALOG$DATA_CATALOG_LIST_INF$NUMBER

    print(total)

    count <- 100
    pages_expected <- if (total > 0) length(seq(1, total, by = count)) else 0
    pages_fetched <- 0

    if (total > 0){

        print(stat.dir)
        if (!dir.exists(stat.dir)){
            dir.create(stat.dir, recursive = TRUE)
        }

        for (i in seq(1, total, by = count)) {

            dest_file <- glue("{stat.dir}/catalog_{i}.json")

            if (!file.exists(dest_file)){

                Sys.sleep(sleep_sec)

                url <- glue("https://api.e-stat.go.jp/rest/3.0/app/json/getDataCatalog?appId={appid}{statcode.condition}&startPosition={i}&limit={count}{updated_date.condition}")
                res <- RETRY("GET", url,
                            times = 5,          # 最大リトライ回数
                            pause_base = 2,     # 待機秒（指数バックオフのベース）
                            pause_cap = 20      # 最大待機秒
                            )

                if (status_code(res) != 200){
                    print(glue("ERROR: statcode={statcode} startPosition={i} status={status_code(res)}"))
                    return(manifest_row(statcode, total, pages_expected, pages_fetched, "error"))
                }

                txt <- content(res, as = "text", encoding = "UTF-8")

                # JSONとしてパース → pretty化
                json_obj <- fromJSON(txt)

                # pretty形式で保存（UTF-8）
                write_json(json_obj, dest_file, pretty = TRUE, auto_unbox = TRUE)

                print(dest_file)

            }

            pages_fetched <- pages_fetched + 1

        }

    }

    # total = 0 の調査もマニフェストに残す（従来は素通りしていた）。
    # 調査自体が消えたのか、単にカタログが無いのかを後段で判断できるようにする。
    status <- if (total > 0) "ok" else "zero"
    manifest_row(statcode, total, pages_expected, pages_fetched, status)

}





get_catalog <- function(appid, dest_dir, updated_date){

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

    manifest <- 1:last_page %>%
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
        purrr::map(function(statcode){
            get_catalog_core(statcode, appid, dest_dir, updated_date)
        }) %>% bind_rows()

    }) %>% bind_rows()

    manifest

}

args <- commandArgs(trailingOnly = T)

root_dir <- args[1]
updated_date <- args[2]
mode <- args[3]
# reconcile モード用: 照合対象の政府統計コードを1行1件で書いたファイル
statcode_list <- if (length(args) >= 4) args[4] else NA

appid <- Sys.getenv("APPID")



temp_dir <- glue("{root_dir}/temp/json")


if (dir.exists(temp_dir)){
    unlink(temp_dir, recursive = TRUE, force = TRUE)
}
dir.create(temp_dir, recursive = TRUE)


manifest <- NULL

if (mode == "stat"){
    manifest <- get_catalog(appid, temp_dir, as.character(NA))
}

if (mode == "all"){
    manifest <- get_catalog_core(as.character(NA), appid, temp_dir, updated_date)
}

# 照合（reconcile）: 指定された調査だけを全件取得する。
# 削除反映は csv2prq.R の full マージ側で行う。
if (mode == "reconcile"){
    statcodes <- read_lines(statcode_list) %>%
        str_trim() %>%
        str_subset("^[0-9]{8}$")

    manifest <- statcodes %>%
        purrr::map(function(statcode){
            get_catalog_core(statcode, appid, temp_dir, as.character(NA))
        }) %>% bind_rows()
}

if (!is.null(manifest)){
    write_excel_csv(manifest, glue("{root_dir}/temp/manifest.csv"), quote = "all")
    print(manifest %>% count(status))
}
