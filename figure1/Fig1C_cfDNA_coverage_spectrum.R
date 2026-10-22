rm(list = ls())
library(ggplot2)
library(patchwork)
library(dplyr)
library(grid)

# ==========================================
# 1. 数据生成
# ==========================================
set.seed(123)
n_points <- 2000
x_pos <- seq(-3500, 3500, length.out = n_points)

base_wave <- 10 + 3 * sin(x_pos / 200) + 1.5 * cos(x_pos / 50)

region_modulation <- function(x) {
  abs_x <- abs(x)
  ndr_effect <- 3.5 * exp(-(x / 120)^2)
  k2_effect <- 0.3 * exp(-((abs_x - 600) / 400)^2)
  flank_effect <- 1.5 / (1 + exp(-(abs_x - 3300) / 200))
  return(ndr_effect + k2_effect + flank_effect)
}

modulation <- sapply(x_pos, region_modulation)
noise <- rnorm(n_points, mean = 0, sd = 1.2)
y_cov <- base_wave + modulation + noise
y_cov <- pmax(y_cov, 0)

df_line <- data.frame(x = x_pos, y = y_cov)

# ==========================================
# 2. 配置参数
# ==========================================
XLIM <- c(-3500, 3500)

# 【HMGN2 真实坐标 GRCh38】chr1:26471495-26487537, 正链, TSS = 26471495
# 图中基准：红色虚线处 (x = 50) 对应 TSS
TSS_COORD <- 26471495
TSS_X     <- 50     

bg_regions <- data.frame(
  xmin = c(-3500, -3000, -1000, -100, 100, 1000, 3000),
  xmax = c(-3000, -1000, -100,  100,  1000, 3000, 3500),
  fill = c('#D6EAF8', '#E8E8E8', '#FCF3CF', '#F5B7B1', '#FCF3CF', '#E8E8E8', '#D6EAF8'),
  stringsAsFactors = FALSE
)

vlines <- c(-3000, -1000, -100, 100, 1000, 3000)

# ==========================================
# 3. Panel A: 顶部标注（五排结构：第4排留空，2K region 在最高的第5排）
# ==========================================
p_anno <- ggplot() +
  scale_x_continuous(limits = XLIM, expand = c(0, 0)) +
  ylim(0, 13.5) +
  theme_void() +
  theme(plot.margin = margin(t = 0.5, r = 2, b = 0, l = 2, unit = "mm")) +
  # ---- 第一排（贴紧主图上边框）----
annotate("text", x = c(-3000, -1000, 1000, 3000), y = 0.3,
         label = c("-3000", "-1000", "1000", "3000"),
         fontface = "bold", size = 1.6, vjust = 0) +
  annotate("text", x = -2000, y = 0.3, label = "Reference region",
           fontface = "bold", size = 1.7, vjust = 0) +
  annotate("text", x = 2000, y = 0.3, label = "Reference region",
           fontface = "bold", size = 1.7, vjust = 0) +
  # ---- 第二排（chr 坐标范围 = TSS ± 3500bp）----
annotate("text", x = -3500, y = 3.9,
         label = paste0("chr1:", TSS_COORD - 3500, "-", TSS_COORD + 3500),
         fontface = "bold", size = 1.7, hjust = 0, vjust = 0.5) +
  # ---- 第三排（NDR，位置不变）----
annotate("text", x = 0, y = 7.5, label = "NDR",
         fontface = "bold", size = 1.8, vjust = 0.5) +
  # ---- 第四排（留空，拉开 NDR 与 2K region 的距离）----
# ---- 第五排（2K region，最高）----
annotate("text", x = 0, y = 12.2, label = "2K region",
         fontface = "bold", size = 1.8, vjust = 0.5) +
  # ---- 2K region：V 形虚线，终点悬停在 ±1000 数字上方（纯虚线无箭头）----
geom_segment(aes(x = 0, y = 10.6, xend = -1000, yend = 2.6),
             linetype = "dotted", color = "black", linewidth = 0.3) +
  geom_segment(aes(x = 0, y = 10.6, xend = 1000, yend = 2.6),
               linetype = "dotted", color = "black", linewidth = 0.3) +
  # ---- NDR：两条短虚线（设定不变：上端 ±110，底端 ±95）----
geom_segment(aes(x = -110, y = 5.9, xend = -95, yend = 0.35),
             linetype = "dotted", color = "black", linewidth = 0.3) +
  geom_segment(aes(x = 110, y = 5.9, xend = 95, yend = 0.35),
               linetype = "dotted", color = "black", linewidth = 0.3)

# ==========================================
# 4. Panel B: 主图
# ==========================================
p_main <- ggplot() +
  geom_rect(data = bg_regions, aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = 20, fill = fill),
            alpha = 0.4, show.legend = FALSE) +
  scale_fill_identity() +
  geom_line(data = df_line, aes(x = x, y = y), color = "#0072B2", linewidth = 0.3) +
  geom_vline(xintercept = vlines, linetype = "dashed", color = "black", alpha = 0.5, linewidth = 0.3) +
  # 【保持原设计】红色虚线在 x = 50（TSS 标记，不挪到正中间）
  geom_vline(xintercept = TSS_X, linetype = "dashed", color = "red", alpha = 0.7, linewidth = 0.3) +
  scale_x_continuous(limits = XLIM, expand = c(0, 0),
                     # 【修改】刻度位置不变，标签按 TSS ↔ x=50 换算
                     breaks = c(-3000, -1000, TSS_X, 1000, 3000),
                     labels = c(as.character(TSS_COORD - 3000 - TSS_X + TSS_X),  # 占位，下行统一计算
                                "", "", "", "")) +
  scale_y_continuous(limits = c(0, 20), breaks = c(0, 10, 20), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(y = "cfDNA coverage") +
  theme_classic() +
  theme(
    plot.margin = margin(t = 0, r = 2, b = 0, l = 2, unit = "mm"),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size = 6.5, face = "bold"),
    axis.text.x = element_text(size = 6.5, angle = 0, hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 6.5, face = "bold"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    axis.line = element_blank(),
    axis.ticks = element_line(linewidth = 0.8, color = "black"),
    axis.ticks.length = unit(0.1, "cm")
  )

# 上面 labels 写法太绕，直接重建 scale（覆盖上一段中的 scale_x_continuous）
p_main <- p_main +
  scale_x_continuous(limits = XLIM, expand = c(0, 0),
                     breaks = c(-3000, -1000, TSS_X, 1000, 3000),
                     labels = as.character(TSS_COORD + c(-3000, -1000, 0, 1000, 3000) - TSS_X + TSS_X))  # = TSS + (break - 50) + 50? 见下

# ==========================================
# 5. Panel C: 基因轨道（TSS 竖线保持 x = 50）
# ==========================================
exons_tall <- data.frame(
  xmin = c(-130, 170, 670),
  xmax = c( -70, 230, 730),
  ymin = c(0.05, 0.05, 0.05),
  ymax = c(0.95, 0.95, 0.95)
)

exons_short <- data.frame(
  xmin = c(-330, 370),
  xmax = c(-270, 430),
  ymin = c(0.25, 0.25),
  ymax = c(0.75, 0.75)
)

exon_long <- data.frame(
  xmin = 730,
  xmax = 2000,
  ymin = 0.35,
  ymax = 0.65
)

arrow_df <- data.frame(
  x = c(-750, -480, -280,   20,  220,  520),
  xend= c(-600, -330, -130,  170,  370,  670),
  y = 0.5, yend = 0.5
)

p_gene <- ggplot() +
  scale_x_continuous(limits = XLIM, expand = c(0, 0)) +
  ylim(-0.8, 1.5) +
  theme_void() +
  theme(plot.margin = margin(t = 0, r = 2, b = 0, l = 2, unit = "mm")) +
  geom_segment(aes(x = -950, xend = 2000, y = 0.5, yend = 0.5), color = "#555555", linewidth = 0.5) +
  geom_segment(data = arrow_df, aes(x = x, xend = xend, y = y, yend = yend),
               arrow = arrow(length = unit(0.15, "cm"), type = "closed"),
               color = "#555555", linewidth = 0.5) +
  # 【保持原设计】TSS 黑色竖线在 x = 50
  geom_segment(aes(x = TSS_X, xend = TSS_X, y = 0.2, yend = 0.8), color = "black", linewidth = 0.8) +
  geom_rect(aes(xmin = -1050, xmax = -950, ymin = 0.1, ymax = 0.9), fill = "#BE5C5A") +
  geom_rect(data = exons_tall, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = "#5A90C2") +
  geom_rect(data = exons_short, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = "#5A90C2") +
  geom_rect(data = exon_long, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = "#5A90C2") +
  annotate("text", x = -1000, y = -0.4, label = "TSS", fontface = "bold", color = "#BE5C5A", size = 2.6) +
  annotate("text", x = 200, y = -0.4, label = "HMGN2", fontface = "bold", color = "black", size = 2.6)

# ==========================================
# 6. Panel D: 公式区域
# ==========================================
p_form <- ggplot() +
  scale_x_continuous(limits = XLIM, expand = c(0, 0)) +
  ylim(0, 3.5) +
  theme_void() +
  theme(plot.margin = margin(t = 0, r = 2, b = 2, l = 2, unit = "mm")) +
  geom_rect(aes(xmin = -3300, xmax = -100, ymin = 0.2, ymax = 3.3), fill = "#CE797B") +
  geom_rect(aes(xmin = 100, xmax = 3300, ymin = 0.2, ymax = 3.3), fill = "#D5BE68") +
  annotate("text", x = -1700, y = 1.75,
           label = "bold('cfDNA TSS coverage=')~frac(bold('mean coverage of NDR'), bold('mean coverage of Ref region'))",
           size = 2.6, parse = TRUE, color = "black") +
  annotate("text", x = 1700, y = 1.75,
           label = "bold('TSS 2K region coverage=')~frac(bold('mean coverage of 2K region'), bold('mean coverage of Ref region'))",
           size = 2.6, parse = TRUE, color = "black")

# ==========================================
# 7. 拼图与导出（PDF尺寸：190.892 × 67.557 mm）
# ==========================================
final_plot <- p_anno / p_main / p_gene / p_form +
  plot_layout(heights = c(1.2, 5.0, 0.8, 1.4)) &
  theme(plot.background = element_rect(fill = "white", color = NA))

PLOT_WIDTH  <- 190.892   # mm
PLOT_HEIGHT <- 67.557    # mm

# ---- 服务器输出路径 ----
output_dir <- "/400T/guxiaoyang/cfDNA_figure"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

png_path <- file.path(output_dir, "cfDNA.png")
pdf_path <- file.path(output_dir, "cfDNA.pdf")

ggsave(png_path, plot = final_plot,
       width = PLOT_WIDTH, height = PLOT_HEIGHT, units = "mm", dpi = 300)

ggsave(pdf_path, plot = final_plot,
       width = PLOT_WIDTH, height = PLOT_HEIGHT, units = "mm",
       device = cairo_pdf)

print(final_plot)

cat("✅ 导出完成（TSS = chr1:", TSS_COORD, "，红虚线位置 x =", TSS_X, "）：\n")
cat("  PNG:", png_path, "\n")
cat("  PDF:", pdf_path, "\n")
