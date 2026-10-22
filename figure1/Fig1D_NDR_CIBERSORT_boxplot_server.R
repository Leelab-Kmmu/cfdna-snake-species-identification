rm(list = ls())
library(ggplot2)
library(dplyr)
library(tidyr)
library(readxl)
library(tibble)
library(cowplot)
library(scales)

plot_font <- "sans"

# ===================== 1. 路径设置【服务器路径】 =====================
base_path <- "/400T/guxiaoyang"
cibersort_dir <- file.path(base_path, "CIBERSORT_ndr_perm1000_result_inverted")
stat_dir <- file.path(cibersort_dir, "wilcox_group_statistics")

long_file <- file.path(stat_dir, "NDR_CIBERSORT_long_format_for_plot_inverted.xlsx")
sig_file  <- file.path(stat_dir, "NDR_CIBERSORT_wilcox_significant_raw_p005_inverted.xlsx")

pdf_path <- file.path(stat_dir, "NDR_CIBERSORT_rawP_boxplot_significant_only_A4_compact_Arial_AI_editable_inverted.pdf")
png_path <- file.path(stat_dir, "NDR_CIBERSORT_boxplot_preview.png")

cat("长格式数据：", long_file, "\n")
cat("显著性结果：", sig_file, "\n\n")

# ===================== 2. 读取数据 =====================
res_long <- read_excel(long_file, sheet = 1)
sig_raw <- read_excel(sig_file, sheet = 1)

cat("长格式数据维度：", nrow(res_long), "行 ×", ncol(res_long), "列\n")
cat("显著结果数量：", nrow(sig_raw), "\n\n")

# ===================== 3. 分组英文名映射 =====================
group_map <- c(
  "健康人" = "Healthy",
  "眼镜蛇" = "Naja atra",
  "五步蛇" = "Deinagkistrodon acutus",
  "银环蛇" = "Bungarus multicinctus",
  "烙铁头" = "Protobothrops mucrosquamatus",
  "未知" = "Unknown",
  "竹叶青" = "Trimeresurus stejnegeri"
)

group_order <- c(
  "Healthy",
  "Naja atra",
  "Deinagkistrodon acutus",
  "Bungarus multicinctus",
  "Protobothrops mucrosquamatus",
  "Unknown",
  "Trimeresurus stejnegeri"
)

# ===================== 4. 细胞类型顺序（原始22个） =====================
cell_order_full <- c(
  "B cells naive", "B cells memory", "Plasma cells",
  "T cells CD8", "T cells CD4 naive", "T cells CD4 memory resting",
  "T cells CD4 memory activated", "T cells follicular helper",
  "T cells regulatory (Tregs)", "T cells gamma delta",
  "NK cells resting", "NK cells activated", "Monocytes",
  "Macrophages M0", "Macrophages M1", "Macrophages M2",
  "Dendritic cells resting", "Dendritic cells activated",
  "Mast cells resting", "Mast cells activated",
  "Eosinophils", "Neutrophils"
)

# ===================== 5. 整理长格式数据 =====================
res_long <- res_long %>%
  mutate(
    group = as.character(group),
    group_en = group_map[group],
    group_en = factor(group_en, levels = group_order),
    cell.type = gsub("\\.", " ", cell.type),
    cell.type = factor(cell.type, levels = cell_order_full),
    value = as.numeric(value)
  )

res_long_full <- res_long
cat("完整数据行数：", nrow(res_long_full), "\n")

# ===================== 只保留有显著性的细胞类型 =====================
sig_cells_raw <- unique(sig_raw$cell.type)
sig_cells <- gsub("\\.", " ", sig_cells_raw)
sig_cells <- sig_cells[sig_cells %in% cell_order_full]

cat("有显著性的细胞类型：", length(sig_cells), "个\n")
cat(paste(sig_cells, collapse = ", "), "\n\n")

res_long <- res_long %>% filter(cell.type %in% sig_cells)
cell_order <- cell_order_full[cell_order_full %in% sig_cells]
res_long <- res_long %>% mutate(cell.type = factor(as.character(cell.type), levels = cell_order))

bad_values <- res_long %>% filter(is.na(value) | is.infinite(value))
if (nrow(bad_values) > 0) {
  cat("⚠️ 检测到 NA/Inf 值，数量：", nrow(bad_values), "\n")
} else {
  cat("✅ 没有 NA/Inf 值。\n")
}

cat("过滤后数据行数：", nrow(res_long), "\n")
cat("当前最大细胞比例 value = ", max(res_long$value, na.rm = TRUE), "\n\n")

# ===================== 手动计算 dodge x 位置 =====================
dodge_width <- 0.8
n_groups <- length(group_order)
group_index_map <- setNames(1:n_groups, group_order)

res_long <- res_long %>%
  mutate(
    cell_index = as.numeric(cell.type),
    group_idx = group_index_map[as.character(group_en)],
    x_pos = cell_index + (group_idx - (n_groups + 1) / 2) * (dodge_width / n_groups)
  )

tsj_data <- res_long %>% filter(group_en == "Trimeresurus stejnegeri")
box_data <- res_long %>% filter(group_en != "Trimeresurus stejnegeri")

cat("竹叶青数据行数：", nrow(tsj_data), "\n")
cat("其他组数据行数：", nrow(box_data), "\n\n")

# ===================== 6. 配色和图例标签 =====================
group_colors <- c(
  "Healthy" = "#B8E0B8",
  "Naja atra" = "#3FA487",
  "Deinagkistrodon acutus" = "#F2C94C",
  "Bungarus multicinctus" = "#D4E157",
  "Protobothrops mucrosquamatus" = "#8BC34A",
  "Unknown" = "#3BA3D0",
  "Trimeresurus stejnegeri" = "#7B8E99"
)
legend_labels <- c(
  expression(bold("Healthy")),
  expression(bolditalic("Naja atra")),
  expression(bolditalic("Deinagkistrodon acutus")),
  expression(bolditalic("Bungarus multicinctus")),
  expression(bolditalic("Protobothrops mucrosquamatus")),
  expression(bold("Unknown")),
  expression(bolditalic("Trimeresurus stejnegeri"))
)

# ===================== 7. 自动生成星号位置 =====================
sig_marks <- sig_raw %>%
  mutate(
    cell.type = gsub("\\.", " ", cell.type),
    cell.type = factor(cell.type, levels = cell_order),
    venom_group = as.character(venom_group),
    group_en = group_map[venom_group],
    group_en = factor(group_en, levels = group_order),
    cell_index = as.numeric(cell.type),
    group_index = as.numeric(group_en),
    x_pos = cell_index + (group_index - (n_groups + 1) / 2) * (dodge_width / n_groups),
    signif = as.character(signif)
  ) %>%
  filter(!is.na(cell_index), !is.na(group_index))

y_info <- res_long %>%
  group_by(cell.type, group_en) %>%
  summarise(
    y_max = {
      bstats <- boxplot.stats(value)$stats
      if (length(bstats) >= 5) as.numeric(bstats[5]) else max(value, na.rm = TRUE)
    },
    .groups = "drop"
  ) %>%
  mutate(y_max = ifelse(is.infinite(y_max) | is.na(y_max), 0, y_max))

star_base_offset <- 0.022
star_step <- 0.015

sig_marks <- sig_marks %>%
  left_join(y_info, by = c("cell.type", "group_en")) %>%
  group_by(cell.type) %>%
  arrange(group_index, .by_group = TRUE) %>%
  mutate(
    mark_order = row_number(),
    y_pos = y_max + star_base_offset + star_step * (mark_order - 1)
  ) %>%
  ungroup()

cat("\n用于画星号的显著结果数量：", nrow(sig_marks), "\n")

# ===================== 8. 自动设置 Y 轴范围 =====================
data_max <- max(y_info$y_max, na.rm = TRUE)
star_max <- ifelse(nrow(sig_marks) > 0, max(sig_marks$y_pos, na.rm = TRUE), 0)

y_lower <- -0.025
y_range_needed <- max(data_max, star_max, na.rm = TRUE)

if (y_range_needed <= 0.12) {
  step <- 0.03
  y_upper_plot <- ceiling(y_range_needed / step) * step + 0.01
} else if (y_range_needed <= 0.30) {
  step <- 0.05
  y_upper_plot <- ceiling(y_range_needed / step) * step
} else {
  step <- 0.1
  y_upper_plot <- ceiling(y_range_needed / step) * step
}

y_breaks <- seq(0, y_upper_plot, by = step)

cat("\nY轴自动范围：", y_lower, "到", y_upper_plot, "\n")

# ===================== 9. 主图 =====================
cell_breaks <- 1:length(cell_order)
cell_labels <- cell_order

p_main <- ggplot() +
  geom_boxplot(
    data = box_data,
    aes(x = x_pos, y = value, fill = group_en,
        group = interaction(cell.type, group_en)),
    outlier.shape = NA, color = "black", linewidth = 0.2,
    alpha = 0.8, width = dodge_width / n_groups * 0.95
  ) +
  geom_point(
    data = tsj_data,
    aes(x = x_pos, y = value, fill = group_en),
    shape = 21, size = 1.0, stroke = 0.15,
    color = "black", show.legend = FALSE
  ) +
  geom_text(
    data = sig_marks,
    aes(x = x_pos, y = y_pos, label = signif),
    inherit.aes = FALSE, size = 2.8, color = "black",
    fontface = "bold", family = plot_font
  ) +
  theme_bw(base_family = plot_font) +
  theme(
    plot.margin = margin(t = 1, r = 0.3, b = 1, l = 0.3, unit = "mm"),
    legend.position = "none",
    axis.text.x = element_text(angle = 0, vjust = 1, hjust = 0.5,
                               size = 5.2, face = "bold", color = "black", family = plot_font),
    axis.text.y = element_text(size = 6, face = "bold",
                               color = "black", family = plot_font),
    axis.title.x = element_text(size = 7, face = "bold",
                                color = "black", family = plot_font),
    axis.title.y = element_text(size = 7, face = "bold",
                                color = "black", family = plot_font),
    axis.line = element_line(color = "black", linewidth = 0.4),
    axis.ticks = element_line(color = "black", linewidth = 0.4),
    plot.title = element_blank(),
    panel.grid = element_blank()
  ) +
  labs(x = "Immune Cell Types", y = "Estimated Proportion") +
  scale_fill_manual(values = group_colors, limits = group_order,
                    breaks = group_order, labels = legend_labels) +
  scale_x_continuous(breaks = cell_breaks, labels = cell_labels,
                     expand = expansion(add = 0.15)) +
  scale_y_continuous(breaks = y_breaks, labels = percent,
                     expand = expansion(mult = c(0, 0.02))) +
  coord_cartesian(ylim = c(y_lower, y_upper_plot), clip = "off")

# ===================== 10. 单独标题 =====================
title_plot <- ggplot() +
  labs(title = "Immune Cell Profile: Healthy and Five Venomous Snake Species (NDR)") +
  theme_void(base_family = plot_font) +
  theme(
    plot.title = element_text(size = 8, face = "bold", hjust = 0.5,
                              color = "black", family = plot_font),
    plot.margin = margin(t = 1, r = 0, b = 0, l = 0, unit = "mm")
  )

# ===================== 11. 图例 =====================
legend_plot <- ggplot(res_long_full, aes(x = cell.type, y = value, fill = group_en)) +
  geom_boxplot() +
  scale_fill_manual(values = group_colors, limits = group_order,
                    breaks = group_order, labels = legend_labels) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE,
                             keywidth = unit(0.22, "cm"), keyheight = unit(0.22, "cm"),
                             label.position = "right", label.hjust = 0, label.vjust = 0.5)) +
  theme_void(base_family = plot_font) +
  theme(
    legend.position = "top",
    legend.title = element_blank(),
    legend.text = element_text(size = 5.5, face = "bold", color = "black",
                               family = plot_font, margin = margin(l = 0.3, unit = "mm")),
    legend.key.size = unit(0.22, "cm"),
    legend.spacing.x = unit(0.04, "cm"),
    legend.key = element_rect(color = NA),
    plot.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "mm")
  )

legend_only <- cowplot::get_legend(legend_plot)

# ===================== 12. 组合 =====================
p <- cowplot::plot_grid(title_plot, legend_only, p_main,
                        ncol = 1, rel_heights = c(0.08, 0.15, 1))

# ===================== 13. 导出 PNG 预览（服务器无显示器，替代 print(p)） =====================
ggsave(png_path, plot = p, width = 18, height = 7.4, units = "cm", dpi = 300)

# ===================== 14. 导出 PDF =====================
ggsave(pdf_path, plot = p, device = cairo_pdf,
       width = 18, height = 7.4, units = "cm", dpi = 300, limitsize = FALSE)

cat("\n✅ 箱线图已导出：\n")
cat("PDF:", pdf_path, "\n")
cat("PNG预览:", png_path, "\n")

# ===================== 15. 检查超出范围的数据 =====================
check_outside <- res_long %>%
  filter(value < y_lower | value > y_upper_plot | is.na(value))

cat("\n超出当前Y轴范围或NA的数据数量：", nrow(check_outside), "\n")
if (nrow(check_outside) > 0) print(check_outside)

cat("\n非 RStudio 环境，跳过脚本自保存\n")