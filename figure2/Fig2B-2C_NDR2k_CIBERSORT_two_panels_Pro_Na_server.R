rm(list = ls())
library(ggplot2)
library(dplyr)
library(tidyr)
library(readxl)
library(tibble)
library(scales)
library(cowplot)
library(patchwork)

# ===================== 字体设置 =====================
plot_font <- "sans"

# ===================== 路径设置【服务器路径】 =====================
base_path <- "/400T/guxiaoyang"
cibersort_dir <- file.path(base_path, "CIBERSORT_ndr2k_perm1000_result_inverted")
stat_dir <- file.path(cibersort_dir, "wilcox_group_statistics_inverted")

long_file <- file.path(stat_dir, "NDR2k_CIBERSORT_long_format_for_plot_inverted.xlsx")
sig_file  <- file.path(stat_dir, "NDR2k_CIBERSORT_wilcox_significant_raw_p005_inverted.xlsx")

pdf_path <- file.path(stat_dir, "NDR2k_CIBERSORT_two_panels_Lt_Na_2or3stars_all_groups_inverted.pdf")
png_path <- file.path(stat_dir, "NDR2k_CIBERSORT_two_panels_Lt_Na_preview.png")
mean_result_path <- file.path(stat_dir, "NDR2k_CIBERSORT_cell_mean_significant_only_for_plot_inverted.csv")

cat("长格式数据：", long_file, "\n")
cat("显著性结果：", sig_file, "\n\n")

# ===================== 读取数据 =====================
res_long <- read_excel(long_file, sheet = 1)
sig_raw  <- read_excel(sig_file, sheet = 1)

# ===================== 分组名称映射 =====================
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

cell_order_full <- c(
  "B cells naive","B cells memory","Plasma cells","T cells CD8","T cells CD4 naive",
  "T cells CD4 memory resting","T cells CD4 memory activated","T cells follicular helper",
  "T cells regulatory (Tregs)","T cells gamma delta","NK cells resting","NK cells activated",
  "Monocytes","Macrophages M0","Macrophages M1","Macrophages M2","Dendritic cells resting",
  "Dendritic cells activated","Mast cells resting","Mast cells activated","Eosinophils","Neutrophils"
)

# ===================== 整理数据 =====================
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

sig_raw <- sig_raw %>%
  mutate(
    cell.type = gsub("\\.", " ", cell.type),
    cell.type = factor(cell.type, levels = cell_order_full),
    venom_group = as.character(venom_group),
    group_en = group_map[venom_group],
    group_en = factor(group_en, levels = group_order),
    signif = as.character(signif)
  ) %>%
  filter(!is.na(cell.type), !is.na(group_en), !is.na(signif), signif != "")

# ===================== 只保留有极显著性的细胞类型 =====================
sig_cells_raw <- unique(sig_raw$cell.type[sig_raw$signif %in% c("**", "***")])
sig_cells <- gsub("\\.", " ", sig_cells_raw)
sig_cells <- sig_cells[sig_cells %in% cell_order_full]

cat("有显著性（** 或 ***）的细胞类型：", length(sig_cells), "个\n")
cat(paste(sig_cells, collapse = ", "), "\n\n")

res_long <- res_long %>%
  filter(cell.type %in% sig_cells)

cell_order <- cell_order_full[cell_order_full %in% sig_cells]

res_long <- res_long %>%
  mutate(cell.type = factor(as.character(cell.type), levels = cell_order))

sig_raw <- sig_raw %>%
  filter(cell.type %in% sig_cells) %>%
  mutate(cell.type = factor(as.character(cell.type), levels = cell_order))

# ===================== 手动计算 dodge x 位置 =====================
dodge_width <- 0.85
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

# ===================== 计算星号位置 =====================
star_base_offset <- 0.025
star_step <- 0.018

sig_marks <- sig_raw %>%
  mutate(
    cell_index = as.numeric(cell.type),
    group_index = as.numeric(group_en),
    x_pos = cell_index + (group_index - (n_groups + 1) / 2) * (dodge_width / n_groups)
  )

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

sig_marks <- sig_marks %>%
  left_join(y_info, by = c("cell.type", "group_en")) %>%
  group_by(cell.type) %>%
  arrange(group_index, .by_group = TRUE) %>%
  mutate(
    mark_order = row_number(),
    y_pos = y_max + star_base_offset + star_step * (mark_order - 1)
  ) %>%
  ungroup()

# ===================== Y 轴自动扩展 =====================
data_max <- y_info %>%
  pull(y_max) %>%
  max(na.rm = TRUE)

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
cat("Y轴刻度步长：", step, "\n")
cat("Y轴刻度：", paste(round(y_breaks, 3), collapse = ", "), "\n\n")

# ===================== 各组均值 =====================
mean_result <- res_long %>%
  group_by(cell.type, group_en) %>%
  summarise(mean_value = mean(value, na.rm = TRUE), .groups = "drop")
write.csv(mean_result, mean_result_path, row.names = FALSE)

# ===================== 两张子图设置 =====================
target_panel1 <- "Protobothrops mucrosquamatus"  # 烙铁头
target_panel2 <- "Naja atra"                     # 眼镜蛇

prepare_panel_data <- function(target_venom) {
  sig_cells_venom <- sig_raw %>%
    filter(as.character(group_en) == target_venom, signif %in% c("**", "***")) %>%
    pull(cell.type) %>%
    as.character() %>%
    unique()
  
  sig_cells_venom <- cell_order[cell_order %in% sig_cells_venom]
  
  cat(target_venom, "显著细胞类型：", length(sig_cells_venom), "个\n")
  cat(paste(sig_cells_venom, collapse = ", "), "\n\n")
  
  plot_data <- res_long %>%
    filter(as.character(cell.type) %in% sig_cells_venom) %>%
    mutate(
      cell.type = factor(as.character(cell.type), levels = sig_cells_venom)
    )
  
  sig_data <- sig_raw %>%
    filter(
      as.character(group_en) == target_venom,
      as.character(cell.type) %in% sig_cells_venom
    ) %>%
    mutate(
      cell.type = factor(as.character(cell.type), levels = sig_cells_venom)
    )
  
  if (nrow(sig_data) > 0) {
    y_info <- plot_data %>%
      group_by(cell.type, group_en) %>%
      summarise(
        y_max = {
          bstats <- boxplot.stats(value)$stats
          if (length(bstats) >= 5) as.numeric(bstats[5]) else max(value, na.rm = TRUE)
        },
        .groups = "drop"
      ) %>%
      mutate(y_max = ifelse(is.infinite(y_max) | is.na(y_max), 0, y_max))
    
    sig_data <- sig_data %>%
      mutate(
        cell_index = as.numeric(cell.type),
        group_index = as.numeric(group_en),
        x_pos = cell_index + (group_index - (n_groups + 1) / 2) * (dodge_width / n_groups)
      ) %>%
      left_join(y_info, by = c("cell.type", "group_en")) %>%
      group_by(cell.type) %>%
      arrange(group_index, .by_group = TRUE) %>%
      mutate(
        mark_order = row_number(),
        y_pos = y_max + star_base_offset + star_step * (mark_order - 1)
      ) %>%
      ungroup()
  }
  
  tsj_panel <- plot_data %>% filter(group_en == "Trimeresurus stejnegeri")
  box_panel <- plot_data %>% filter(group_en != "Trimeresurus stejnegeri")
  
  data_max <- plot_data %>%
    group_by(cell.type, group_en) %>%
    summarise(
      cell_max = {
        bstats <- boxplot.stats(value)$stats
        if (length(bstats) >= 5) as.numeric(bstats[5]) else max(value, na.rm = TRUE)
      },
      .groups = "drop"
    ) %>%
    pull(cell_max) %>%
    max(na.rm = TRUE)
  
  star_max <- ifelse(nrow(sig_data) > 0, max(sig_data$y_pos, na.rm = TRUE), 0)
  y_upper <- max(data_max, star_max, na.rm = TRUE) + 0.03
  
  return(list(
    plot_data = plot_data,
    box_data = box_panel,
    tsj_data = tsj_panel,
    sig_data = sig_data,
    y_upper = y_upper,
    n_cells = length(sig_cells_venom)
  ))
}

panel1_data <- prepare_panel_data(target_panel1)
panel2_data <- prepare_panel_data(target_panel2)

# ===================== Y轴统一 =====================
global_y_upper <- max(panel1_data$y_upper, panel2_data$y_upper, na.rm = TRUE)

if (global_y_upper <= 0.12) {
  step <- 0.03
  global_y_upper <- ceiling(global_y_upper / step) * step + 0.01
} else if (global_y_upper <= 0.30) {
  step <- 0.05
  global_y_upper <- ceiling(global_y_upper / step) * step
} else {
  step <- 0.1
  global_y_upper <- ceiling(global_y_upper / step) * step
}

y_lower <- -0.025
y_breaks <- seq(0, global_y_upper, by = step)

cat("\n统一Y轴上限：", global_y_upper, "\n")

# ===================== 单张子图绘图函数 =====================
make_panel_plot <- function(panel_data) {
  box_panel <- panel_data$box_data
  tsj_panel <- panel_data$tsj_data
  sig_data <- panel_data$sig_data
  
  box_panel <- box_panel %>%
    mutate(
      cell_index = as.numeric(cell.type),
      group_idx = group_index_map[as.character(group_en)],
      x_pos = cell_index + (group_idx - (n_groups + 1) / 2) * (dodge_width / n_groups)
    )
  
  tsj_panel <- tsj_panel %>%
    mutate(
      cell_index = as.numeric(cell.type),
      group_idx = group_index_map[as.character(group_en)],
      x_pos = cell_index + (group_idx - (n_groups + 1) / 2) * (dodge_width / n_groups)
    )
  
  p <- ggplot() +
    geom_boxplot(
      data = box_panel,
      aes(x = x_pos, y = value, fill = group_en, group = interaction(cell.type, group_en)),
      outlier.shape = NA,
      color = "black",
      linewidth = 0.2,
      alpha = 0.8,
      width = 0.12,
      position = position_identity()
    )
  
  if (nrow(tsj_panel) > 0) {
    p <- p + geom_point(
      data = tsj_panel,
      aes(x = x_pos, y = value, fill = group_en),
      shape = 21,
      size = 0.8,
      stroke = 0.2,
      color = "black",
      show.legend = FALSE
    )
  }
  
  p <- p +
    geom_text(
      data = sig_data,
      aes(x = x_pos, y = y_pos, label = signif),
      inherit.aes = FALSE,
      size = 2.8,
      color = "black",
      fontface = "bold",
      family = plot_font
    ) +
    theme_bw(base_family = plot_font) +
    theme(
      panel.grid = element_blank(),
      plot.margin = margin(t = 2, r = 2, b = 2, l = 2, unit = "mm"),
      legend.position = "none",
      axis.text.x = element_text(
        angle = 45,
        vjust = 1,
        hjust = 1,
        size = 7,
        face = "bold",
        color = "black",
        family = plot_font
      ),
      axis.text.y = element_text(
        size = 7,
        face = "bold",
        color = "black",
        family = plot_font
      ),
      axis.title.x = element_text(
        size = 9,
        face = "bold",
        color = "black",
        family = plot_font
      ),
      axis.title.y = element_text(
        size = 9,
        face = "bold",
        color = "black",
        family = plot_font
      ),
      axis.line = element_line(color = "black", linewidth = 0.4),
      axis.ticks = element_line(color = "black", linewidth = 0.4)
    ) +
    labs(
      x = "Immune Cell Types",
      y = "Estimated proportion"
    ) +
    scale_fill_manual(
      values = group_colors,
      limits = group_order,
      breaks = group_order,
      labels = legend_labels,
      drop = FALSE
    ) +
    scale_x_continuous(
      breaks = 1:max(as.numeric(box_panel$cell.type)),
      labels = levels(box_panel$cell.type),
      expand = expansion(add = 0.25)
    ) +
    scale_y_continuous(
      breaks = y_breaks,
      labels = percent,
      expand = expansion(mult = c(0, 0.02))
    ) +
    coord_cartesian(
      ylim = c(y_lower, global_y_upper),
      clip = "off"
    )
  
  return(p)
}

# ===================== 两张子图 =====================
p1 <- make_panel_plot(panel1_data)
p2 <- make_panel_plot(panel2_data)

# ===================== 标题行 =====================
title_theme <- theme_void(base_family = plot_font) +
  theme(
    plot.margin = margin(t = 0, r = 2, b = 0, l = 2, unit = "mm"),
    plot.title = element_text(
      size = 9.5,
      face = "bold",
      hjust = 0.5,
      color = "black",
      family = plot_font
    )
  )

t1 <- ggplot() +
  labs(
    title = expression(
      bold("Healthy and ") * bolditalic("Protobothrops mucrosquamatus") * bold(" (TSS2K)")
    )
  ) +
  title_theme

t2 <- ggplot() +
  labs(
    title = expression(
      bold("Healthy and ") * bolditalic("Naja atra") * bold(" (TSS2K)")
    )
  ) +
  title_theme

title_row <- t1 + t2 +
  plot_layout(
    ncol = 2,
    widths = c(panel1_data$n_cells, panel2_data$n_cells)
  )

# ===================== 总图例（共享，用完整数据）=====================
legend_plot <- ggplot(res_long_full, aes(x = cell.type, y = value, fill = group_en)) +
  geom_boxplot() +
  scale_fill_manual(
    values = group_colors,
    limits = group_order,
    breaks = group_order,
    labels = legend_labels,
    drop = FALSE
  ) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_void(base_family = plot_font) +
  theme(
    legend.position = "top",
    legend.title = element_blank(),
    legend.text = element_text(
      size = 7,
      face = "bold",
      color = "black",
      family = plot_font
    ),
    legend.key.size = unit(0.28, "cm"),
    legend.spacing.x = unit(0.15, "cm"),
    plot.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "mm")
  )

legend_only <- cowplot::get_legend(legend_plot)

# ===================== 两张箱线图行 =====================
p_panels <- p1 + p2 +
  plot_layout(
    ncol = 2,
    widths = c(panel1_data$n_cells, panel2_data$n_cells)
  )

# ===================== 最终拼图 =====================
p_combined <- cowplot::plot_grid(
  title_row,
  legend_only,
  p_panels,
  ncol = 1,
  rel_heights = c(0.10, 0.14, 1)
)

# ===================== 导出 PNG 预览（替代 print，服务器无显示器） =====================
ggsave(png_path, plot = p_combined, width = 21, height = 9.9, units = "cm", dpi = 300)

# ===================== 导出 PDF =====================
ggsave(
  pdf_path,
  plot = p_combined,
  device = cairo_pdf,
  family = plot_font,
  width = 21,
  height = 9.9,
  units = "cm",
  dpi = 600,
  limitsize = FALSE
)

cat("\n✅ NDR2k 二联箱线图（烙铁头+眼镜蛇，隐藏离散值+横轴倾斜+按箱体高度计算）已完成！\n")
cat("PDF 文件：", pdf_path, "\n")
cat("PNG 预览：", png_path, "\n")
cat("均值结果：", mean_result_path, "\n")

cat("\n非 RStudio 环境，跳过脚本自保存\n")