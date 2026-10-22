rm(list = ls())
library(ggplot2)
library(dplyr)
library(tidyr)
library(readxl)
library(tibble)
library(patchwork)
library(cowplot)
library(scales)

# ===================== 字体设置 =====================
plot_font <- "sans"

# ===================== 路径设置【服务器路径】 =====================
base_path <- "/400T/guxiaoyang"
cibersort_dir <- file.path(base_path, "CIBERSORT_ndr_perm1000_result_inverted")
stat_dir <- file.path(cibersort_dir, "wilcox_group_statistics")

long_file <- file.path(stat_dir, "NDR_CIBERSORT_long_format_for_plot_inverted.xlsx")
sig_file  <- file.path(stat_dir, "NDR_CIBERSORT_wilcox_significant_raw_p005_inverted.xlsx")

pdf_combined_path <- file.path(
  stat_dir,
  "NDR_CIBERSORT_three_panels_Naja_Deinagkistrodon_Protobothrops_significant_only_inverted.pdf"
)
png_combined_path <- file.path(
  stat_dir,
  "NDR_CIBERSORT_three_panels_preview.png"
)

mean_result_path <- file.path(
  stat_dir,
  "NDR_CIBERSORT_cell_mean_for_split_panels_significant_only_inverted.csv"
)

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
  "B cells naive", "B cells memory", "Plasma cells", "T cells CD8", "T cells CD4 naive",
  "T cells CD4 memory resting", "T cells CD4 memory activated", "T cells follicular helper",
  "T cells regulatory (Tregs)", "T cells gamma delta", "NK cells resting", "NK cells activated",
  "Monocytes", "Macrophages M0", "Macrophages M1", "Macrophages M2", "Dendritic cells resting",
  "Dendritic cells activated", "Mast cells resting", "Mast cells activated", "Eosinophils", "Neutrophils"
)

# ===================== 数据整理 =====================
res_long <- res_long %>%
  mutate(
    group = as.character(group),
    group_en = group_map[group],
    group_en = factor(group_en, levels = group_order),
    cell.type = gsub("\\.", " ", cell.type),
    cell.type = factor(cell.type, levels = cell_order_full),
    value = as.numeric(value)
  ) %>%
  filter(!is.na(group_en), !is.na(cell.type), !is.na(value))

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

# ===================== 均值结果导出 =====================
mean_result <- res_long %>%
  group_by(cell.type, group_en) %>%
  summarise(mean_value = mean(value, na.rm = TRUE), .groups = "drop")
write.csv(mean_result, mean_result_path, row.names = FALSE)

# =========================================================
# 三个目标子图设置
# =========================================================
target_left   <- "Naja atra"   # 【修改】左图：Naja atra vs Healthy（原来是 Unknown）
target_middle <- "Deinagkistrodon acutus"
target_right  <- "Protobothrops mucrosquamatus"

count_sig_cells <- function(target_venom) {
  sig_cells <- sig_raw %>%
    filter(as.character(group_en) == target_venom) %>%
    pull(cell.type) %>% as.character() %>% unique()
  return(length(sig_cells))
}

n_sig_left   <- count_sig_cells(target_left)
n_sig_middle <- count_sig_cells(target_middle)
n_sig_right  <- count_sig_cells(target_right)

total_sig <- n_sig_left + n_sig_middle + n_sig_right
n_left   <- max(n_sig_left,   round(22 * n_sig_left   / total_sig))
n_middle <- max(n_sig_middle, round(22 * n_sig_middle / total_sig))
n_right  <- max(n_sig_right,  round(22 * n_sig_right  / total_sig))

while ((n_left + n_middle + n_right) > 22) {
  if (n_left >= n_middle && n_left >= n_right) { n_left <- n_left - 1
  } else if (n_middle >= n_right) { n_middle <- n_middle - 1
  } else { n_right <- n_right - 1 }
}
while ((n_left + n_middle + n_right) < 22) {
  if (n_left >= n_middle && n_left >= n_right) { n_left <- n_left + 1
  } else if (n_middle >= n_right) { n_middle <- n_middle + 1
  } else { n_right <- n_right + 1 }
}

select_cells_for_panel <- function(target_venom, n_show) {
  sig_cells <- sig_raw %>%
    filter(as.character(group_en) == target_venom) %>%
    pull(cell.type) %>% as.character() %>% unique()
  sig_cells <- cell_order_full[cell_order_full %in% sig_cells]
  selected_cells <- sig_cells[1:min(n_show, length(sig_cells))]
  selected_cells <- cell_order_full[cell_order_full %in% selected_cells]
  return(selected_cells)
}

cells_left   <- select_cells_for_panel(target_left,   n_left)
cells_middle <- select_cells_for_panel(target_middle, n_middle)
cells_right  <- select_cells_for_panel(target_right,  n_right)

cat("左面板细胞数：", length(cells_left), " | 中面板：", length(cells_middle), " | 右面板：", length(cells_right), "\n\n")

# =========================================================
# 准备每张子图数据
# =========================================================
prepare_panel_data <- function(selected_cells, target_venom) {
  dodge_width <- 1.0
  n_groups <- length(group_order)
  
  plot_data <- res_long %>%
    filter(as.character(cell.type) %in% selected_cells) %>%
    mutate(
      group_en = factor(as.character(group_en), levels = group_order),
      cell.type = factor(as.character(cell.type), levels = selected_cells)
    )
  
  group_index_map <- setNames(1:n_groups, group_order)
  
  plot_data <- plot_data %>%
    mutate(
      cell_index = as.numeric(cell.type),
      group_idx = group_index_map[as.character(group_en)],
      x_pos = cell_index + (group_idx - (n_groups + 1) / 2) * (dodge_width / n_groups)
    )
  
  tsj_data <- plot_data %>% filter(group_en == "Trimeresurus stejnegeri")
  box_data <- plot_data %>% filter(group_en != "Trimeresurus stejnegeri")
  
  sig_data <- sig_raw %>%
    filter(
      as.character(group_en) == target_venom,
      as.character(cell.type) %in% selected_cells
    ) %>%
    mutate(
      group_en = factor(as.character(group_en), levels = group_order),
      cell.type = factor(as.character(cell.type), levels = selected_cells)
    )
  
  y_info <- plot_data %>%
    group_by(cell.type, group_en) %>%
    summarise(
      whisker_max = {
        v <- na.omit(value)
        if(length(v) == 0) { 0 } else {
          q3 <- quantile(v, 0.75); iq <- IQR(v)
          min(max(v), q3 + 1.5 * iq)
        }
      },
      .groups = "drop"
    )
  
  cell_roofs <- y_info %>%
    group_by(cell.type) %>%
    summarise(cell_max_w = max(whisker_max, na.rm = TRUE), .groups = "drop")
  
  panel_max_w <- max(cell_roofs$cell_max_w, na.rm = TRUE)
  if (is.infinite(panel_max_w) || panel_max_w == 0) panel_max_w <- 0.01
  
  if (nrow(sig_data) > 0) {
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
        y_pos = whisker_max + panel_max_w * 0.05 + panel_max_w * 0.04 * (mark_order - 1)
      ) %>%
      ungroup()
  }
  
  star_max <- ifelse(nrow(sig_data) > 0, max(sig_data$y_pos, na.rm = TRUE), 0)
  y_upper <- max(panel_max_w, star_max) + panel_max_w * 0.05
  y_lower <- -y_upper * 0.03
  
  return(list(
    plot_data = plot_data, box_data = box_data, tsj_data = tsj_data,
    sig_data = sig_data, y_upper = y_upper, y_lower = y_lower
  ))
}

left_data   <- prepare_panel_data(cells_left,   target_left)
middle_data <- prepare_panel_data(cells_middle, target_middle)
right_data  <- prepare_panel_data(cells_right,  target_right)

# =========================================================
# 画单张子图函数
# =========================================================
make_panel_plot <- function(plot_data, box_data, tsj_data, sig_data, n_cells, y_lower, y_upper) {
  if (y_upper <= 0.015) { step <- 0.005
  } else if (y_upper <= 0.04) { step <- 0.01
  } else if (y_upper <= 0.08) { step <- 0.02
  } else if (y_upper <= 0.15) { step <- 0.03
  } else if (y_upper <= 0.30) { step <- 0.05
  } else { step <- 0.1 }
  
  y_upper_adj <- ceiling(y_upper / step) * step
  if(y_upper_adj == 0) y_upper_adj <- step
  y_breaks <- seq(0, y_upper_adj, by = step)
  
  # 星号压顶：只压不抬
  if (nrow(sig_data) > 0) {
    y_cap <- y_upper_adj * 0.90
    sig_data <- sig_data %>% mutate(y_pos = ifelse(y_pos > y_cap, y_cap, y_pos))
  }
  
  x_label_size <- 5.5
  dodge_width <- 1.0
  n_groups <- length(group_order)
  
  ggplot() +
    geom_boxplot(
      data = box_data,
      aes(x = x_pos, y = value, fill = group_en, group = interaction(cell.type, group_en)),
      outlier.shape = NA, color = "black", linewidth = 0.2, alpha = 0.8,
      width = dodge_width / n_groups * 0.95
    ) +
    geom_point(
      data = tsj_data,
      aes(x = x_pos, y = value, fill = group_en),
      shape = 21, size = 0.8, stroke = 0.15, color = "black"
    ) +
    geom_text(
      data = sig_data,
      aes(x = x_pos, y = y_pos, label = signif),
      inherit.aes = FALSE, size = 2.4, color = "black", fontface = "bold", family = plot_font
    ) +
    theme_bw(base_family = plot_font) +
    theme(
      panel.grid = element_blank(),
      plot.margin = margin(t = 1, r = 0.3, b = 1, l = 0.3, unit = "mm"),
      legend.position = "none",
      axis.text.x = element_text(angle = 0, vjust = 1, hjust = 0.5,
                                 size = x_label_size, face = "bold", color = "black", family = plot_font),
      axis.text.y = element_text(size = 6.5, face = "bold", color = "black", family = plot_font),
      axis.title.x = element_text(size = 8, face = "bold", color = "black", family = plot_font),
      axis.title.y = element_text(size = 8, face = "bold", color = "black", family = plot_font),
      axis.line = element_line(color = "black", linewidth = 0.4),
      axis.ticks = element_line(color = "black", linewidth = 0.4)
    ) +
    labs(x = "Immune Cell Types", y = "Estimated proportion") +
    scale_fill_manual(values = group_colors, limits = group_order,
                      breaks = group_order, labels = legend_labels, drop = FALSE) +
    scale_x_continuous(breaks = 1:length(unique(plot_data$cell.type)),
                       labels = unique(plot_data$cell.type), expand = expansion(add = 0.15)) +
    scale_y_continuous(breaks = y_breaks,
                       labels = function(x) paste0(x * 100, "%"), expand = c(0, 0)) +
    coord_cartesian(ylim = c(y_lower, y_upper_adj), clip = "off")
}

# =========================================================
# 绘制三张子图
# =========================================================
p_left <- make_panel_plot(left_data$plot_data, left_data$box_data, left_data$tsj_data,
                          left_data$sig_data, length(cells_left), left_data$y_lower, left_data$y_upper)

p_middle <- make_panel_plot(middle_data$plot_data, middle_data$box_data, middle_data$tsj_data,
                            middle_data$sig_data, length(cells_middle), middle_data$y_lower, middle_data$y_upper)

# 右图手动截断纵轴（可按需调整 0.12）
custom_right_y_upper <- 0.12
custom_right_y_lower <- -custom_right_y_upper * 0.03

p_right <- make_panel_plot(right_data$plot_data, right_data$box_data, right_data$tsj_data,
                           right_data$sig_data, length(cells_right), custom_right_y_lower, custom_right_y_upper)

# =========================================================
# 三个子图标题
# =========================================================
title_theme <- theme_void(base_family = plot_font) +
  theme(
    plot.margin = margin(t = 0, r = 0.5, b = 0, l = 0.5, unit = "mm"),
    plot.title = element_text(size = 7, face = "bold", hjust = 0.5,
                              color = "black", family = plot_font, lineheight = 0.90)
  )

# 【修改】左图标题：Naja atra vs H（拉丁名斜体）
title_left <- ggplot() +
  labs(title = expression(
    bold("Healthy and ") * bolditalic("Naja atra") * bold(" (NDR)")
  )) + title_theme

title_middle <- ggplot() +
  labs(title = expression(
    bold("Healthy and ") * bolditalic("Deinagkistrodon acutus") * bold(" (NDR)")
  )) + title_theme

title_right <- ggplot() +
  labs(title = expression(
    bold("Healthy and ") * bolditalic("Protobothrops mucrosquamatus") * bold(" (NDR)")
  )) + title_theme

title_row <- title_left + title_middle + title_right +
  plot_layout(ncol = 3, widths = c(n_left, n_middle, n_right))

# =========================================================
# 统一图例
# =========================================================
legend_plot <- ggplot(res_long, aes(x = cell.type, y = value, fill = group_en)) +
  geom_boxplot() +
  scale_fill_manual(values = group_colors, limits = group_order,
                    breaks = group_order, labels = legend_labels, drop = FALSE) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE,
                             keywidth = unit(0.18, "cm"), keyheight = unit(0.18, "cm"))) +
  theme_void(base_family = plot_font) +
  theme(
    legend.position = "top", legend.title = element_blank(),
    legend.text = element_text(size = 4.5, face = "bold", color = "black",
                               family = plot_font, margin = margin(l = 0.3, unit = "mm")),
    legend.key.size = unit(0.18, "cm"),
    legend.spacing.x = unit(0.04, "cm"),
    legend.spacing.y = unit(0.02, "cm"),
    plot.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "mm")
  )

legend_only <- cowplot::get_legend(legend_plot)

# =========================================================
# 子图行 + 组合
# =========================================================
panels_row <- p_left + p_middle + p_right +
  plot_layout(ncol = 3, widths = c(n_left, n_middle, n_right))

combined_plot <- cowplot::plot_grid(
  title_row, legend_only, panels_row,
  ncol = 1, rel_heights = c(0.06, 0.24, 0.70)
)

# ===================== 导出 PNG 预览（替代 print，服务器无显示器） =====================
ggsave(png_combined_path, plot = combined_plot,
       width = 21, height = 7.4, units = "cm", dpi = 300)

# ===================== 导出 PDF =====================
ggsave(
  pdf_combined_path,
  plot = combined_plot,
  device = cairo_pdf,
  family = plot_font,
  width = 21, height = 7.4, units = "cm",
  dpi = 600, limitsize = FALSE
)

cat("\n✅ 三张子图合一（左图已改为 Naja atra vs Healthy）已完成！\n")
cat("PDF 文件：", pdf_combined_path, "\n")
cat("PNG 预览：", png_combined_path, "\n")
cat("均值结果：", mean_result_path, "\n")

cat("\n非 RStudio 环境，跳过脚本自保存\n")