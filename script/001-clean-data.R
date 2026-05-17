# setwd("~/Desktop/jpstock")

library(dplyr)
library(stringr)
library(purrr)
library(readr)

rm(list = ls ())
# =========================
# SBI株データ
# =========================

# SBIから導出されるデータはカンマが怪しいので、読みこまれるデータがおかしい
raw <- read.csv(
  "./data/jp.csv",
  fileEncoding = "Shift-JIS",
  header = FALSE
)

names(raw) <- c("V1", "V2")

# =========================
# 区分を検出
# =========================
section_rows <- which(
  str_detect(raw$V1, "^株式|^投資信託")
)

section_names <- raw$V1[section_rows]

get_section <- function(i) {
  section_names[max(which(section_rows < i))]
}

# =========================
# 銘柄の行を検出
# =========================
start_rows <- which(
  str_detect(
    raw$V2,
    "^\\d{4}/\\d{1,2}/\\d{1,2}$|^----/--/--$"
  )
)

# =========================
# 1銘柄をそれぞれ抽出
# =========================
parse_one <- function(i) {
  
  tibble(
    section = get_section(i),
    
    銘柄 = raw$V1[i],
    
    買付日 = raw$V2[i],
    
    数量 = raw$V1[i + 1],
    
    取得単価 = raw$V2[i + 1],
    
    現在値 = raw$V1[i + 2],
    
    前日比 = raw$V2[i + 2],
    
    `前日比（％）` = raw$V1[i + 3],
    
    損益 = raw$V2[i + 3],
    
    `損益（％）` = raw$V1[i + 4],
    
    評価額 = raw$V2[i + 4]
  )
}

# =========================
# 全銘柄結合
# =========================
jp <- map_dfr(start_rows, parse_one) %>%
  mutate(
    
    買付日 = na_if(買付日, "----/--/--"),
    
    買付日 = as.Date(
      買付日,
      format = "%Y/%m/%d"
    ),
    
    across(
      -c(section, 銘柄, 買付日),
      ~ parse_number(as.character(.))
    )
  )

# 中間物のデータを保存
saveRDS(jp, "./data/jp.rds")