rm(list = ls())
graphics.off()

# ===================== 加载包 =====================
library(ggplot2)
library(dplyr)
library(grid)
library(ggtext)   

# ===================== 1. 数据准备 =====================
snake_data <- data.frame(
  Snake_Species = c(
    "Unknown",
    "Naja atra",
    "Deinagkistrodon acutus",
    "Protobothrops mucrosquamatus",
    "Bungarus multicinctus",
    "Trimeresurus stejnegeri"
  ),
  Count = c(67, 37, 27, 12, 3, 1),
  stringsAsFactors = FALSE
)

# ===================== 2. 饼图顺序 =====================
species_order <- c(
  "Unknown",
  "Naja atra",
  "Deinagkistrodon acutus",
  "Protobothrops mucrosquamatus",
  "Bungarus multicinctus",
  "Trimeresurus stejnegeri"
)
snake_data$Snake_Species <- factor(snake_data$Snake_Species, levels = species_order)

# ===================== 3. 百分比（自动计算，最大余数法保证合计=100%） =====================
snake_data$Percentage <- snake_data$Count / sum(snake_data$Count) * 100

floor_vals <- floor(snake_data$Percentage)
remainders <- snake_data$Percentage - floor_vals
need <- round(100 - sum(floor_vals))
if (need > 0) {
  idx <- order(remainders, decreasing = TRUE)[1:need]
  floor_vals[idx] <- floor_vals[idx] + 1
}
snake_data$Percentage_label <- as.character(floor_vals)

total_n <- sum(snake_data$Count)

# ===================== 4. 颜色 =====================
snake_colors <- c(
  "Unknown" = "#3BA3D0",
  "Naja atra" = "#3FA487",
  "Deinagkistrodon acutus" = "#F5E642",
  "Protobothrops mucrosquamatus" = "#CBD433",
  "Bungarus multicinctus" = "#82B83A",
  "Trimeresurus stejnegeri" = "#7B8E99"
)

# ===================== 5. 图例顺序 =====================
legend_order <- c(
  "Unknown",
  "Naja atra",
  "Deinagkistrodon acutus",
  "Protobothrops mucrosquamatus",
  "Bungarus multicinctus",
  "Trimeresurus stejnegeri"
)

# ===================== 6. 图例标签（自动生成） =====================
label_text <- ifelse(
  legend_order == "Unknown",
  legend_order,
  paste0("<i>", legend_order, "</i>")
)
legend_labels <- setNames(
  paste0(
    "<b>", label_text, "</b><br><b>",
    snake_data$Count[match(legend_order, snake_data$Snake_Species)],
    " cases (",
    snake_data$Percentage_label[match(legend_order, snake_data$Snake_Species)],
    "%)</b>"
  ),
  legend_order
)

# ===================== 7. 输出尺寸 =====================
plot_width <- 21 / 3      # 7 cm
plot_height <- 29.7 / 3   # 9.9 cm

# ===================== 8. 绘制饼图 =====================
p <- ggplot(
  snake_data,
  aes(x = "", y = Count, fill = Snake_Species)
) +
  geom_col(width = 1, color = "white", linewidth = 0.24, key_glyph = draw_key_point) +
  coord_polar(theta = "y", start = 0) +
  scale_fill_manual(values = snake_colors, breaks = legend_order, labels = legend_labels[legend_order]) +
  labs(
    title = "Proportion Statistics of Snake Venom Samples",
    caption = paste0("Total Samples: ", total_n),
    fill = NULL
  ) +
  theme_void() +
  theme(
    text = element_text(family = "sans"),
    plot.title = element_text(hjust = 0.5, size = 7.5, face = "bold", family = "sans", lineheight = 0.95, margin = margin(b = 1)),
    plot.margin = margin(t = 1, r = 1, b = 1, l = 1, unit = "pt"),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = ggtext::element_markdown(hjust = 0, size = 4.65, family = "sans", lineheight = 1.4),
    legend.key.height = unit(0.20, "cm"),
    legend.key.width = unit(0.20, "cm"),
    legend.spacing.x = unit(0.10, "cm"),
    legend.spacing.y = unit(0.00, "cm"),
    legend.box.spacing = unit(0.00, "cm"),
    legend.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "pt"),
    legend.box.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "pt"),
    plot.caption = element_text(hjust = 0.5, size = 5.2, face = "bold", family = "sans", margin = margin(t = 0)),
    plot.background = element_rect(fill = "white", color = NA)
  ) +
  guides(
    fill = guide_legend(
      ncol = 2,
      byrow = TRUE,
      keyheight = unit(0.20, "cm"),
      keywidth = unit(0.20, "cm"),
      override.aes = list(shape = 22, size = 5, color = NA, linewidth = 0, stroke = 0)
    )
  )

# ===================== 9. 显示图 =====================
print(p)

# ===================== 10. 导出 PDF（服务器路径） =====================
save_path <- "/400T/guxiaoyang"
file_name <- "Snake_Venom_Samples_Proportion.pdf"
full_path <- file.path(save_path, file_name)
if (!dir.exists(save_path)) dir.create(save_path, recursive = TRUE)

ggsave(
  filename = full_path,
  plot = p,
  width = plot_width,
  height = plot_height,
  units = "cm",
  device = cairo_pdf,
  bg = "white"
)

cat("\n✅ 饼图已显示并导出 PDF。\n")
cat("📁 输出文件：", full_path, "\n")
cat("✅ 字体已全局指定为 sans。\n")

# ===================== 11. 保存脚本（服务器路径） =====================
r_script_path <- file.path(save_path, "Snake_Venom_Samples_Proportion.R")

if (requireNamespace("rstudioapi", quietly = TRUE) &&
    rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, r_script_path, useBytes = TRUE)
} else {
  cat("⚠️ 未在 RStudio 中运行，脚本未自动保存，请手动另存为：", r_script_path, "\n")
}
cat("脚本路径：", r_script_path, "\n")