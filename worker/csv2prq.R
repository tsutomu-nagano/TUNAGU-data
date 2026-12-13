library(jsonlite)
library(dplyr)
library(tidyr)
library(stringr)
library(glue)
library(readr)
library(arrow)


# 使い方:
#   Rscript worker/csv2prq.R <src_dir> <dest_dir> [mode] [manifest]
#     mode = "upsert"（既定）: 追加・更新のみ。削除は判定しない（日次増分用）
#     mode = "full"          : 調査単位で置換し、今回の取得に無いリソースを
#                              削除として落とす（照合用）。manifest 必須。
#     manifest               : getter.R が書く temp/manifest.csv
#
# キーは URL ではなく @id（statInfId）を使う。
# 削除した行は <dest_dir>/../deleted/<YYYY-MM-DD>.csv にログとして残す。
# 照合結果は <dest_dir>/../sync_state.csv に記録する（選定スクリプトが参照）。
# 急減ガードで保留された調査のうち、正当な減少と確認できたものは
# <dest_dir>/../force_accept.csv に statcode を書くと次回照合で強制反映される。
# 反映できたらその行は自動で消える（1回限り）。マニフェスト不完全は強制でも止まる。

args <- commandArgs(trailingOnly = T)

src_dir <- args[1]
dest_dir <- args[2]
mode <- if (length(args) >= 3 && !is.na(args[3])) args[3] else "upsert"
manifest_path <- if (length(args) >= 4) args[4] else NA

if (!mode %in% c("upsert", "full")){
    stop(glue("unknown mode: {mode} (upsert / full)"))
}
if (mode == "full" && (is.na(manifest_path) || !file.exists(manifest_path))){
    stop("full mode requires a manifest file from getter.R")
}

# 急減ガード: 置換後の件数が既存のこの割合を下回ったら自動反映せず保留する
guard_ratio <- as.numeric(Sys.getenv("CATALOG_GUARD_RATIO", "0.8"))

resource_dir <- dirname(dest_dir)
today <- format(as.Date(Sys.time(), tz = "Asia/Tokyo"), "%Y-%m-%d")  # ランナーはUTCなのでJSTで日付を取る

manifest <- NULL
if (mode == "full"){
    manifest <- read_csv(manifest_path, col_types = cols(.default = "c")) %>%
        mutate(across(c(total_datasets, pages_expected, pages_fetched), as.integer))
}

# 強制反映リスト（急減ガードの例外）。statcode は文字列で読む（先頭ゼロ保持）
force_path <- glue("{resource_dir}/force_accept.csv")
force_accept <- tibble(statcode = character())
if (mode == "full" && file.exists(force_path)){
    force_accept <- read_csv(force_path, col_types = cols(.default = "c"))
}
force_consumed <- character()

files <- list.files(src_dir, full.names = TRUE, recursive = TRUE)

# 対象調査: CSVのある調査。full モードではマニフェストにある調査も含める
# （total = 0 でCSVが無い調査を素通りさせないため）
statcodes <- files %>% str_extract("[0-9]{8}") %>% unique()
if (mode == "full"){
    statcodes <- union(statcodes, manifest$statcode)
}
statcodes <- statcodes[!is.na(statcodes) & statcodes != "00000000"]

read_base <- function(statcode){
    srcs <- files %>% str_subset(statcode)
    if (length(srcs) == 0){
        return(tibble(`@id` = character()))
    }
    srcs %>%
    purrr::map_dfr(function(src){
        read_csv(src, col_types = cols(.default = "c")) %>%
        filter(FORMAT != "DB")
    }) %>%
    bind_rows() %>%
    distinct(`@id`, .keep_all = TRUE)
}

write_deleted_log <- function(deleted, statcode){
    if (nrow(deleted) == 0){
        return(invisible(NULL))
    }
    log_dir <- glue("{resource_dir}/deleted")
    if (!dir.exists(log_dir)){
        dir.create(log_dir, recursive = TRUE)
    }
    log_path <- glue("{log_dir}/{today}.csv")
    out <- deleted %>%
        select(any_of(c("STATCODE", "@id", "URL", "FORMAT"))) %>%
        mutate(statcode = statcode, detected_at = today)
    write_excel_csv(out, log_path, quote = "all", append = file.exists(log_path))
    print(glue("{statcode}: deleted {nrow(deleted)} resources -> {log_path}"))
}

sync_rows <- list()

for (statcode in statcodes){

    dest <- glue("{dest_dir}/{statcode}_catalog.parquet")
    base <- read_base(statcode)
    old <- if (file.exists(dest)) read_parquet(dest) else NULL
    prev_count <- if (is.null(old)) 0L else nrow(old)

    if (mode == "upsert"){

        if (nrow(base) == 0){
            next
        }
        if (!is.null(old)){
            old %>%
            anti_join(base, by = "@id") %>%
            bind_rows(base) %>%
            write_parquet(dest)
        } else {
            base %>% write_parquet(dest)
        }
        print(glue("{statcode}: upsert {nrow(base)} resources"))

    } else {  # full: 置換マージ（削除を即時反映）

        m <- manifest %>% filter(statcode == !!statcode)
        complete <- nrow(m) == 1 &&
            m$status %in% c("ok", "zero") &&
            !is.na(m$pages_expected) &&
            m$pages_fetched == m$pages_expected

        if (!complete){
            print(glue("{statcode}: SKIP (manifest incomplete or error)"))
            sync_rows[[statcode]] <- tibble(
                statcode = statcode, last_reconciled_at = NA_character_,
                prev_count = prev_count, new_count = nrow(base),
                deleted_count = 0L, status = "skipped")
            next
        }

        # 急減ガード: 0件、または既存の guard_ratio 未満への減少は保留する。
        # 調査自体の廃止など正当な急減は、force_accept.csv に書いて強制反映する。
        forced <- statcode %in% force_accept$statcode
        if (!forced && !is.null(old) && prev_count > 0 &&
            (nrow(base) == 0 || nrow(base) < prev_count * guard_ratio)){
            print(glue("{statcode}: HELD (prev={prev_count} new={nrow(base)}), not replaced"))
            sync_rows[[statcode]] <- tibble(
                statcode = statcode, last_reconciled_at = NA_character_,
                prev_count = prev_count, new_count = nrow(base),
                deleted_count = 0L, status = "held")
            next
        }

        deleted <- if (!is.null(old)) anti_join(old, base, by = "@id") else tibble()
        write_deleted_log(deleted, statcode)

        if (nrow(base) > 0){
            base %>% write_parquet(dest)
        } else if (file.exists(dest)){
            # 0件への置換（強制反映時など）は古いparquet自体を消す
            unlink(dest)
        }
        if (forced){
            force_consumed <- c(force_consumed, statcode)
            print(glue("{statcode}: FORCE ACCEPTED (guard bypassed via force_accept.csv)"))
        }
        print(glue("{statcode}: replace prev={prev_count} new={nrow(base)} deleted={nrow(deleted)}"))

        sync_rows[[statcode]] <- tibble(
            statcode = statcode, last_reconciled_at = today,
            prev_count = prev_count, new_count = nrow(base),
            deleted_count = nrow(deleted), status = "ok")
    }
}

# 照合状態を記録する。held / skipped は last_reconciled_at を更新しないので
# 次回の選定で再び対象になる（保留が解消するまで繰り返し報告される）。
if (mode == "full" && length(sync_rows) > 0){

    state_path <- glue("{resource_dir}/sync_state.csv")
    new_state <- bind_rows(sync_rows)

    if (file.exists(state_path)){
        old_state <- read_csv(state_path, col_types = cols(.default = "c")) %>%
            mutate(across(c(prev_count, new_count, deleted_count), as.integer))

        # 今回 held / skipped だった調査は、前回の照合日を引き継ぐ
        carried <- old_state %>%
            select(statcode, last_reconciled_at) %>%
            rename(prev_reconciled_at = last_reconciled_at)
        new_state <- new_state %>%
            left_join(carried, by = "statcode") %>%
            mutate(last_reconciled_at = coalesce(last_reconciled_at, prev_reconciled_at)) %>%
            select(-prev_reconciled_at)

        state <- old_state %>%
            anti_join(new_state, by = "statcode") %>%
            bind_rows(new_state)
    } else {
        state <- new_state
    }

    state %>%
        arrange(statcode) %>%
        write_excel_csv(state_path, quote = "all")
    print(glue("sync_state updated: {state_path}"))
}

# 強制反映できた調査はリストから消す（1回限り。次回の急減は再びガードが止める）
if (length(force_consumed) > 0){
    force_accept %>%
        filter(!statcode %in% force_consumed) %>%
        write_excel_csv(force_path, quote = "all")
    print(glue("force_accept consumed: {paste(force_consumed, collapse = ', ')}"))
}
