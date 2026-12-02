library(tidyverse)
library(ggimage)
library(ggtext)
library(shadowtext)

col_x_base <- 0.5

col_rank     <- 0.65
col_logo     <- 1.8
col_headshot <- 3.0
col_player   <- 5.8
col_value    <- 9.5

box_mid <- 8
box_end <- 11.0

nba_team_colors <- c(
  "ATL"="#E03A3E", "BOS"="#007A33", "BKN"="#000000", "CHA"="#00788C", "CHI"="#CE1141", "CLE"="#860038",
  "DAL"="#00538C", "DEN"="#FEC524", "DET"="#1D428A", "GSW"="#FFB81C", "HOU"="#CE1141", "IND"="#FDBB30",
  "LAC"="#002147", "LAL"="#552583", "MEM"="#5D76A9", "MIA"="#98002E", "MIL"="#00471B", "MIN"="#0C2340",
  "NOP"="#8C4A24", "NYK"="#F58426", "OKC"="#007AC1", "ORL"="#0077C0", "PHI"="#006BB6", "PHX"="#E56020",
  "POR"="#E03A3E", "SAC"="#5A2D81", "SAS"="#C4CED4", "TOR"="#CE1141", "UTA"="#002B5C", "WAS"="#E31837"
)
nba_team_colors_light <- c(
  "ATL"="#F4A6A6", "BOS"="#66B266", "BKN"="#666666", "CHA"="#66B2C1", "CHI"="#F27A8E", "CLE"="#C5667A",
  "DAL"="#66A3D1", "DEN"="#FFD76A", "DET"="#7893C9", "GSW"="#FFD36F", "HOU"="#F27A8E", "IND"="#FED584",
  "LAC"="#667D96", "LAL"="#9D7FCA", "MEM"="#9DB4D6", "MIA"="#D1667A", "MIL"="#4D8C4D", "MIN"="#5D7AAB",
  "NOP"="#bc8a5f", "NYK"="#F9B57D", "OKC"="#66B8E6", "ORL"="#66B2E6", "PHI"="#66A3D1", "PHX"="#EF9C6C",
  "POR"="#F4A6A6", "SAC"="#9D7FCA", "SAS"="#E1E7EB", "TOR"="#F27A8E", "UTA"="#668BB2", "WAS"="#F07C8C"
)
nba_team_colors_extra_light <- c(
  "ATL"="#FEEEEE", "BOS"="#EEF8EE", "BKN"="#F2F2F2", "CHA"="#F0F8F9", "CHI"="#FEEEEE", "CLE"="#F8EEF0",
  "DAL"="#EEF5FC", "DEN"="#FFFBF0", "DET"="#EEF2F9", "GSW"="#FFF9E6", "HOU"="#FEEEEE", "IND"="#FFFBF3",
  "LAC"="#E6E9ED", "LAL"="#F5F0FC", "MEM"="#F0F5FC", "MIA"="#F9F0F2", "MIL"="#F3F6F4", "MIN"="#F3F4F6",
  "NOP"="#F9F2ED", "NYK"="#FEF6EF", "OKC"="#F0F8FC", "ORL"="#F0F8FC", "PHI"="#EEF5FC", "PHX"="#FDF3EE",
  "POR"="#FEEEEE", "SAC"="#F5F0FC", "SAS"="#F9FAFB", "TOR"="#FEEEEE", "UTA"="#F3F4F6", "WAS"="#FEEEEE"
)

data <- tibble(
  排名 = 1:10,
  id = c(2544, 1495, 1938, 1628369, 203110, 764, 201939, 951, 202681, 201142),
  姓名 = c(
    "LeBron James", "Tim Duncan", "Manu Ginobili", "Jayson Tatum",
    "Draymond Green", "David Robinson", "Stephen Curry", "Ray Allen",
    "Kyrie Irving", "Kevin Durant"
  ),
  球队 = c("CLE", "SAS", "SAS", "BOS", "GSW", "SAS", "GSW", "BOS", "CLE", "GSW"),
  RAPM = c(7.32, 6.73, 6.67, 5.64, 5.42, 5.31, 5.31, 5.26, 4.96, 4.66)
)

df <- data %>%
  mutate(
    行号       = row_number(),
    abbr       = 球队,
    col_x      = col_x_base,
    row_y      = 行号 * 1.8,
    ymin       = row_y - 0.75,
    ymax       = row_y + 0.75,
    headshot   = paste0("https://cdn.nba.com/headshots/nba/latest/1040x760/", id, ".png"),
    team_logo  = paste0("D:/nba/球队logo/球队logo方/", abbr, ".png"),
    color      = nba_team_colors[abbr],
    bar_color  = nba_team_colors_light[abbr],
    bg_color   = nba_team_colors_extra_light[abbr],
    RAPM_label = sprintf("%.2f", RAPM)
  )

p <- ggplot(df) +
  
  # 第1层：底层背景与边框
  geom_rect(aes(xmin = col_x, xmax = col_x + box_mid,
                ymin = ymin, ymax = ymax, fill = bg_color), color = NA) +
  geom_rect(aes(xmin = col_x, xmax = col_x + box_mid,
                ymin = ymin, ymax = ymax, color = color), fill = NA, linewidth = 1.6) +
  
  # 第2层：数值条背景与边框
  geom_rect(aes(xmin = col_x + box_mid + 0.1, xmax = col_x + box_end - 0.1,
                ymin = ymin, ymax = ymax, fill = bar_color), color = NA) +
  geom_rect(aes(xmin = col_x + box_mid, xmax = col_x + box_end,
                ymin = ymin - 0.1, ymax = ymax + 0.1, color = color), fill = NA, linewidth = 1.6) +
  
  # 排名
  geom_text(aes(x = col_x + col_rank, y = row_y, label = paste0("#", 排名)),
            size = 12, fontface = "bold", family = "Consolas") +
  
  # 球队logo（本地）与头像（联网）
  geom_image(aes(x = col_x + col_logo, y = row_y, image = team_logo), size = 0.085) +
  geom_image(aes(x = col_x + col_headshot, y = row_y - 0.11, image = headshot), size = 0.12) +
  
  # 球员姓名
  geom_shadowtext(aes(x = col_x + col_player, y = row_y,
                      label = 姓名, bg.colour = bg_color),
                  size = 10, fontface = "bold", family = "Consolas",
                  colour = "black", bg.r = 0.12) +
  
  # RAPM
  geom_shadowtext(aes(x = col_x + col_value, y = row_y, label = RAPM_label),
                  size = 15, fontface = "bold", family = "Consolas",
                  colour = "white", bg.colour = "black") +
  
  # 表头
  annotate("text", x = col_x_base + col_rank,   y = 0.4, label = "排名", size = 8, fontface = "bold", family = "Microsoft YaHei") +
  annotate("text", x = col_x_base + col_logo,   y = 0.4, label = "球队", size = 8, fontface = "bold", family = "Microsoft YaHei") +
  annotate("text", x = col_x_base + col_player, y = 0.4, label = "球员", size = 8, fontface = "bold", family = "Microsoft YaHei") +
  annotate("text", x = col_x_base + col_value,  y = 0.4, label = "RAPM", size = 8, fontface = "bold", family = "Microsoft YaHei") +
  
  coord_cartesian(
    clip = "off",
    xlim = c(0.5, 11.8),
    ylim = c(19.5, -0.5)
  ) +
  scale_y_reverse(expand = c(0, 0)) +
  scale_fill_identity() +
  scale_color_identity() +
  theme_void() +
  theme(
    panel.background = element_rect(fill = "floralwhite", colour = NA),
    plot.background  = element_rect(fill = "floralwhite", colour = NA),
    plot.margin = margin(15, 0, 0, 0),
    
    plot.title = element_markdown(
      family = "Microsoft YaHei", face = "bold",
      hjust = 0.5, size = 30, lineheight = 1.3,
      margin = margin(b = 5)
    ),
    plot.subtitle = element_markdown(
      family = "Microsoft YaHei", size = 16, face = "bold", color = "#555555",
      hjust = 0.5, lineheight = 1.6,
      margin = margin(b = 0)
    )
  ) +
  
  labs(
    title = "NBA自PBP时代以来季后赛RAPM前十球员",
    subtitle = "数据源:Jeremias Engelmann|制图: <span style='font-size:18pt; color:black;'>**俗人罢了**</span>|制图时间：2026/11/27"
  )

ggsave("NBA_plo.png", p, width = 12, height = 16, dpi = 300)