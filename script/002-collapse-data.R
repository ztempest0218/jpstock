# setwd("~/Desktop/jpstock")

library(dplyr)
library(stringr)
library(purrr)
library(readr)

rm(list = ls ())
jp <- readRDS("./data/jp.rds")

# =========================
# Collapse data
# =========================

jp_collapse <- jp %>%
  
  mutate(
    
    係数 = if_else(str_detect(section, "投資信託"), 10000, 1),
    
    取得額 = 評価額 - 損益
  ) %>%
  
# =========================
# 異なる証券会社の商品を統合
# =========================

# 全角日本語が面倒
mutate(
  
  銘柄 = case_when(
    
    str_detect(銘柄, "S.?P.?500|Ｓ.?＆.?Ｐ.?５００") ~ "SP500",
    
    str_detect(銘柄, "全世界株式|オール・カントリー") ~ "オールカン",
    
    str_detect(銘柄, "NASDAQ|ＮＡＳＤＡＱ") ~ "NASDAQ",
    
    str_detect(銘柄, "FANG|ＦＡＮＧ") ~ "FANG+",
    
    str_detect(銘柄, "日本高配当|日経平均高配当") ~ "日経高配当",
    
    str_detect(銘柄, "日経.?225|２２５|日経平均") ~ "日経225",
    
    str_detect(銘柄, "TOPIX|ＴＯＰＩＸ") ~ "TOPIX",
    
    str_detect(銘柄, "インド＆ベトナム") ~ "インド＆ベトナム",
    
    str_detect(銘柄, "インド・インフラ") ~ "インド・インフラ",
    
    TRUE ~ 銘柄
  )
) %>%
  
  group_by(銘柄) %>%
  
  summarise(
    
    数量 = sum(数量, na.rm = TRUE),
    
    取得額 = sum(取得額, na.rm = TRUE),
    
    平均取得単価 =
      sum(取得額, na.rm = TRUE) /
      sum(数量 / 係数, na.rm = TRUE),
    
    損益 = sum(損益, na.rm = TRUE),
    
    評価額 = sum(評価額, na.rm = TRUE),
    
    `平均損益率（％）` =
      sum(損益, na.rm = TRUE) /
      sum(取得額, na.rm = TRUE) * 100,
    
    .groups = "drop"
  ) %>%
  
  mutate(
    
    across(
      c(
        取得額,
        平均取得単価,
        損益,
        評価額,
        `平均損益率（％）`
      ),
      ~ round(.x, 2)
    )
  ) %>%
  
  arrange(desc(`平均損益率（％）`))

saveRDS(jp_collapse, "./data/collapsed.rds")
