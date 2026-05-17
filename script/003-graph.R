# setwd("~/Desktop/jpstock")

library(dplyr)
library(ggplot2)
library(scales)
library(showtext)
library(stringr)

font_add_google("Kaisei Decol", "jp")
showtext_auto()
rm(list = ls ())
jp_collapse <- readRDS("./data/collapsed.rds")


# 銘柄一覧
top_portfolio <- jp_collapse %>%
  mutate(
    # 長い文字列を折返し
    銘柄 = str_wrap(銘柄, width = 15),
    
    銘柄 = reorder(銘柄, 評価額)
  )

p1 <- ggplot(top_portfolio,
             aes(x = 銘柄,
                 y = 評価額)) +
  
  geom_col(width = 0.7) +
  
  geom_text(
    aes(label = comma(round(評価額))),
    hjust = -0.15,
    size = 3.5,
    family = "jp"
  ) +
  
  scale_y_continuous(
    labels = comma,
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "保有資産一覧",
    x = NULL,
    y = "評価額（円）"
  ) +
  
  theme_minimal(base_size = 14, base_family = "jp") +
  
  theme(
    plot.title = element_text(size = 28, face = "bold", hjust = 0.5),
    plot.title.position = "plot",
    axis.text.y = element_text(size = 11),
    panel.grid.minor = element_blank()
  ) +
  
  coord_flip()

print(p1)

dev.copy(
  png,
  filename = "./output/1-lists.png",
  width = 1800,
  height = 1200,
  res = 150
)

dev.off()