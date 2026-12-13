library(dplyr)
library(readr)
library(stringr)
library(glue)
library(arrow)


# 本日の照合対象を選ぶ。
#
# 使い方:
#   Rscript worker/select_reconcile.R <resource_dir> <output_file> [cycle_days]
#     resource_dir : resource/ （org/ と sync_state.csv がある場所）
#     output_file  : 選んだ政府統計コードを1行1件で書き出す先
#     cycle_days   : 一巡にかける日数（既定 7）
#
# 選定ルール:
#   - last_reconciled_at の古い調査から順に選ぶ（未照合が最優先）
#   - 1日の予算は「全リソース数 / cycle_days」。予算に達するまで選ぶ
#     （調査ごとの件数の偏りを吸収し、周期をほぼ一定に保つ）
#   - 最低1調査は必ず選ぶ
#
# 新規調査は日次増分（all モード）で parquet が作られてから
# このローテーションに入る。

args <- commandArgs(trailingOnly = T)

resource_dir <- args[1]
output_file <- args[2]
cycle_days <- if (length(args) >= 3) as.numeric(args[3]) else 7

org_dir <- glue("{resource_dir}/org")
state_path <- glue("{resource_dir}/sync_state.csv")

parquet_files <- list.files(org_dir, pattern = "_catalog\\.parquet$", full.names = TRUE)

surveys <- tibble(
    statcode = str_extract(basename(parquet_files), "[0-9]{8}"),
    path = parquet_files
) %>%
    mutate(count = purrr::map_int(path, function(p){
        # 行数だけならメタデータで足りるが、arrow のバージョン差を避けて
        # @id 列だけ読んで数える
        read_parquet(p, col_select = "@id") %>% nrow()
    })) %>%
    select(statcode, count)

if (file.exists(state_path)){
    state <- read_csv(state_path, col_types = cols(.default = "c")) %>%
        select(statcode, last_reconciled_at)
    surveys <- surveys %>% left_join(state, by = "statcode")
} else {
    surveys <- surveys %>% mutate(last_reconciled_at = NA_character_)
}

# 予算に少し余裕を持たせ、周期内に一巡し切れるようにする
budget <- sum(surveys$count) / cycle_days * 1.05

# 古い順に、予算に収まる調査を選ぶ。収まらない大きな調査は翌日に回し、
# 代わりに後ろの小さい調査で予算を埋める（大きな調査も翌日の先頭で必ず入る）。
# dplyr::arrange は NA を末尾に置くため、未照合を明示的に先頭にする。
ordered <- surveys %>%
    arrange(!is.na(last_reconciled_at), last_reconciled_at, statcode)

selected <- ordered[0, ]
cum <- 0
for (i in seq_len(nrow(ordered))){
    if (cum == 0 || cum + ordered$count[i] <= budget){
        selected <- bind_rows(selected, ordered[i, ])
        cum <- cum + ordered$count[i]
    }
}

dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
write_lines(selected$statcode, output_file)

print(glue("selected {nrow(selected)} surveys / {sum(selected$count)} resources ",
           "(budget {round(budget)}, cycle {cycle_days} days) -> {output_file}"))
