rm(list = ls())

# =========================================================
# 0. 服务器路径设置
work_dir <- "/400T/guxiaoyang"

if (!dir.exists(work_dir)) dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)
setwd(work_dir)

library(ggplot2)
library(dplyr)
library(patchwork)   # 没装先运行：install.packages("patchwork")

# =========================================================
# 1. 数据（总数 = 67）
# =========================================================
df <- data.frame(
  species = c(
    "Naja atra",
    "Deinagkistrodon acutus",
    "Protobothrops mucrosquamatus"
  ),
  count = c(36, 29, 2),
  stringsAsFactors = FALSE
)

species_order <- c(
  "Naja atra",
  "Deinagkistrodon acutus",
  "Protobothrops mucrosquamatus"
)

df$species <- factor(df$species, levels = species_order)

df <- df %>% mutate(percent = count / sum(count) * 100)

# =========================================================
# 2. 配色
# =========================================================
old_figure_colors <- c(
  "Naja atra" = "#43A047",
  "Deinagkistrodon acutus" = "#F2A23A",
  "Protobothrops mucrosquamatus" = "#377DAF"
)

# =========================================================
# 3. 图例标签
# =========================================================
legend_label_text <- paste0(
  "bolditalic('",
  as.character(df$species),
  "') ~ bold('",
  sprintf("%.1f%%", df$percent),
  "')"
)

legend_labels <- parse(text = legend_label_text)
names(legend_labels) <- as.character(df$species)

# =========================================================
# 4. 饼图
# =========================================================
p <- ggplot(df, aes(x = 1, y = count, fill = species)) +
  geom_col(width = 1, color = "white", linewidth = 0.4) +
  xlim(0.5, 1.5) +
  coord_polar(theta = "y") +
  scale_fill_manual(
    values = old_figure_colors,
    breaks = species_order,
    labels = legend_labels[species_order]
  ) +
  guides(fill = guide_legend(ncol = 1, byrow = TRUE)) +
  labs(
    title = "Snake Venom Sample Prediction Results",
    subtitle = paste0("Total ", sum(df$count), " samples"),
    fill = NULL
  ) +
  theme_void() +
  theme(
    plot.title = element_text(
      hjust = 0.5, size = 8, face = "bold", margin = margin(b = 1)
    ),
    plot.subtitle = element_text(
      hjust = 0.5, size = 8, face = "bold", margin = margin(b = 3)
    ),
    legend.text = element_text(size = 5, margin = margin(l = 1.5)),
    legend.key.width = unit(2.662, "mm"),
    legend.key.height = unit(2.662, "mm"),
    legend.spacing.y = unit(0.06, "cm"),
    plot.margin = margin(t = 4, r = 6, b = 4, l = 6)
  )

# =========================================================
# 5. 拼图（摊平网格：A=左留白 B=饼图 C=右上留白 D=右下图例）
# =========================================================
pie_main <- p + theme(legend.position = "none")

legend_plot <- ggplot(df, aes(x = 1, y = 1, fill = species)) +
  geom_col(alpha = 0) +
  scale_fill_manual(
    values = old_figure_colors,
    breaks = species_order,
    labels = legend_labels[species_order]
  ) +
  guides(
    fill = guide_legend(
      ncol = 1,
      byrow = TRUE,
      override.aes = list(alpha = 1)
    )
  ) +
  labs(fill = NULL) +
  theme_void() +
  theme(
    legend.position = "left",
    legend.text = element_text(size = 5, margin = margin(l = 1.5)),
    legend.key.width = unit(2.662, "mm"),
    legend.key.height = unit(2.662, "mm"),
    legend.spacing.y = unit(0.06, "cm"),
    plot.margin = margin(0, 0, 0, 0)
  )

# 顺序必须是 A、B、C、D 对应四块
final <- plot_spacer() + pie_main + plot_spacer() + legend_plot +
  plot_layout(design = "ABBCCC
ABBCCC
ABBDDD") +
  plot_annotation(
    caption = "Classification of Unknown Snake Venoms Based on NDR/NDR2K Matrices",
    theme = theme(
      plot.caption = element_text(
        hjust = 0.22, size = 7, face = "bold", margin = margin(t = 4)
      )
    )
  )

# =========================================================
# 6. 显示 + 导出
# =========================================================
print(final)

ggsave(
  filename = file.path(work_dir, "Unknown_snake_prediction.pdf"),
  plot = final,
  width = 148.5,
  height = 52.5,
  units = "mm",
  bg = "white"
)

cat("✅ 完成，保存于：", work_dir, "\n")

# =========================================================
# 7. 保存当前脚本到文件（服务器上没有 RStudio，直接用当前脚本文件路径）
# =========================================================
script_path <- file.path(work_dir, "Unknown_Prediction_Pie.R")
if (!file.exists(script_path)) {
  # 服务器命令行运行（Rscript）时无法自动抓取脚本内容，
  # 提示一句即可；脚本本身已在服务器上，无需重复保存。
  cat("ℹ️ 脚本文件已存在于：", script_path, "（服务器上无需重复保存）\n")
}
cat("✅ 全部完成\n")