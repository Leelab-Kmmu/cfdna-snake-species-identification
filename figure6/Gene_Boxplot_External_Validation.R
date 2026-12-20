rm(list = ls())
library(ggplot2)
library(dplyr, warn.conflicts = FALSE)
library(stringr)
library(patchwork, lib.loc="/400T/guxiaoyang/Rpackages")
library(ggtext)
library(grid)
setwd("/400T/guxiaoyang")

# ===================== 颜色配置：固定蓝红 =====================
panel_colors <- c("#3498DB", "#E74C3C")

STRIP_CM <- 0.45   # 标题条带高度（每排图上方一条）

# ===================== 读取基因数据（完全未修改） =====================
read_gene_csv <- function(filename) {
  filepath <- file.path("/400T/guxiaoyang", filename)
  if (!file.exists(filepath)) {
    warning("file not found: ", filepath)
    return(NULL)
  }
  df <- read.csv(filepath, check.names = FALSE, stringsAsFactors = FALSE)
  rownames(df) <- df$Gene
  return(df)
}

get_gene_vals <- function(df, gene) {
  if (is.null(df) || !(gene %in% rownames(df))) return(NULL)
  vals <- as.numeric(df[gene, colnames(df) != "Gene"])
  return(vals[!is.na(vals)])
}

get_sig_label <- function(pval) {
  if (pval < 0.001) return("***")
  else if (pval < 0.01) return("**")
  else if (pval < 0.05) return("*")
  else return("ns")
}

# ===================== 面板宽度统一（修复第二排被长图例压窄的问题） =====================
# 原因：第二排每张图自带底部图例，"Protobothrops mucrosquamatus" 名字太长，
# 图例挤占单元格宽度，面板被压窄；第一排是 collect 共享图例所以不受影响。
# 修复：只锁定面板宽度为 3.8cm，图例完整保留（ggplot 原生箱线图图例），
# 两者互不干扰——锁的是 panel 列宽，图例在面板下方，不参与宽度分配。
fix_panel_width <- function(p, w = 3.8) {
  g <- ggplotGrob(p)
  pi <- g$layout[g$layout$name == "panel", ]
  g$widths[pi$l] <- unit(w, "cm")
  g
}

# ===================== 核心画图函数（标题/legend 对齐已修复） =====================
draw_gene_boxplot <- function(plot_df, title_text, left_lab, right_lab) {
  plot_df$Group <- factor(plot_df$Group, levels = c(left_lab, right_lab))
  plot_df$Snake_Species <- factor(plot_df$Snake_Species,
                                  levels = c("Naja atra", "Deinagkistrodon acutus", "Protobothrops mucrosquamatus"))
  
  box_id <- as.numeric(plot_df$Group) * 10 + as.numeric(plot_df$Snake_Species)
  plot_df$Box <- factor(box_id, levels = sort(unique(box_id)))
  box_colors <- setNames(c(panel_colors[1], panel_colors[2],
                           panel_colors[1], panel_colors[2]),
                         levels(plot_df$Box))
  
  sp_left <- as.character(unique(plot_df$Snake_Species[plot_df$Group == left_lab]))
  legend_breaks <- levels(plot_df$Box)[1:2]
  legend_labels <- as.expression(lapply(sp_left, function(s) bquote(bolditalic(.(s)))))   # 斜体加粗(plotmath)
  
  left_data <- plot_df %>% filter(Group == left_lab)
  test_left <- wilcox.test(Value ~ Snake_Species, data = left_data, exact = FALSE)
  sig_left <- get_sig_label(test_left$p.value)
  
  right_data <- plot_df %>% filter(Group == right_lab)
  test_right <- wilcox.test(Value ~ Snake_Species, data = right_data, exact = FALSE)
  sig_right <- get_sig_label(test_right$p.value)
  
  max_y <- max(plot_df$Value, na.rm = TRUE)
  y_min <- min(plot_df$Value, na.rm = TRUE)
  y_range <- max_y - y_min
  
  star_y <- max_y + y_range * 0.08
  if (star_y <= max_y || is.na(star_y)) {
    star_y <- max_y + y_range * 0.10
  }
  if (star_y == 0) star_y <- 0.5
  
  dodge_offset <- 0.20
  bracket_height <- y_range * 0.05
  bracket_bottom <- star_y
  bracket_top <- star_y + bracket_height
  star_text_y <- bracket_top + bracket_height * 0.3
  
  p <- ggplot(plot_df, aes(x = Group, y = Value, fill = Box)) +
    geom_boxplot(width = 0.6, alpha = 0.85, outlier.size = 0.5,
                 position = position_dodge(0.8)) +
    geom_jitter(size = 0.4, alpha = 0.35, position = position_dodge(0.8)) +
    
    scale_fill_manual(
      values   = box_colors,
      breaks   = legend_breaks,
      labels   = legend_labels,
      name     = "Snake"
    ) +
    
    scale_x_discrete(
      labels = function(x) {
        str_replace_all(x, c(
          "Naja" = "***Naja***",
          "Deina" = "***Deina***",
          "Proto" = "***Proto***"
        ))
      }
    ) +
    
    annotate("segment", x = 1 - dodge_offset, xend = 1 - dodge_offset,
             y = bracket_bottom, yend = bracket_top,
             color = "black", linewidth = 0.4) +
    annotate("segment", x = 1 + dodge_offset, xend = 1 + dodge_offset,
             y = bracket_bottom, yend = bracket_top,
             color = "black", linewidth = 0.4) +
    annotate("segment", x = 1 - dodge_offset, xend = 1 + dodge_offset,
             y = bracket_top, yend = bracket_top,
             color = "black", linewidth = 0.4) +
    annotate("text", x = 1, y = star_text_y, label = sig_left,
             size = ifelse(sig_left == "ns", 2.5, 4),
             fontface = ifelse(sig_left == "ns", "plain", "bold"),
             vjust = 0.2, color = "black") +
    
    annotate("segment", x = 2 - dodge_offset, xend = 2 - dodge_offset,
             y = bracket_bottom, yend = bracket_top,
             color = "black", linewidth = 0.4) +
    annotate("segment", x = 2 + dodge_offset, xend = 2 + dodge_offset,
             y = bracket_bottom, yend = bracket_top,
             color = "black", linewidth = 0.4) +
    annotate("segment", x = 2 - dodge_offset, xend = 2 + dodge_offset,
             y = bracket_top, yend = bracket_top,
             color = "black", linewidth = 0.4) +
    annotate("text", x = 2, y = star_text_y, label = sig_right,
             size = ifelse(sig_right == "ns", 2.5, 4),
             fontface = ifelse(sig_right == "ns", "plain", "bold"),
             vjust = 0.2, color = "black") +
    
    labs(title = title_text, x = "", y = "Gene Expression Level") +
    theme_bw(base_size = 7) +
    theme(
      # 【修改】lineheight=1 压平混合span（斜体基因名+正体后缀）的行高
      plot.title = element_markdown(hjust = 0.5, size = 8, face = "bold",
                                    margin = margin(b=2), lineheight = 1),
      axis.text.x = element_markdown(angle = 0, hjust = 0.5, vjust = 1, size = 5, lineheight = 1.3,
                                     face = "bold", color = "black"),
      axis.text.y = element_text(size = 5.5, face = "bold", color = "black"),
      axis.title.y = element_text(size = 6.5, face = "bold", color = "black"),
      panel.grid = element_blank(),
      panel.border = element_rect(color="black", fill=NA, linewidth=0.4),
      # legend 对齐修复：title 与 label 统一 element_text 渲染
      legend.position = "bottom",
      legend.title      = element_text(size = 5, face = "bold", vjust = 0.5, margin = margin(r = 3)),
      legend.text       = element_text(size = 5, vjust = 0.5, margin = margin(l = 0)),
      legend.key.size   = unit(0.25, "cm"),
      legend.margin     = margin(0, 0, 0, 0),
      legend.box.margin = margin(0, 0, 0, 0),
      legend.spacing.x  = unit(0.08, "cm"),
      plot.margin = margin(5, 5, 18, 5, "pt"),
      axis.ticks = element_line(linewidth=0.25)
    ) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.30))) +
    expand_limits(y = star_text_y * 1.10) +
    guides(fill = guide_legend(
      title.position = "left",
      title.hjust    = 0,
      title.vjust    = 0.5,
      label.position = "right",
      label.vjust    = 0.5
    ))
  
  cat("  [stats] left p =", signif(test_left$p.value,3), "→", sig_left,
      " | right p =", signif(test_right$p.value,3), "→", sig_right, "\n")
  
  return(p)
}

# ===================== 3个基因配置（顺序：SPDYE12 → MBD3L5 → KLRC2） =====================
plot_configs <- list(
  list(gene="SPDYE12", seq="TSS2K", unk="眼镜蛇", kn="五步蛇",
       unk_en="Naja atra", kn_en="Deinagkistrodon acutus",
       file_unk="NDR2K未知预测眼镜蛇基因.csv",
       file_kn_A="NDR2K眼镜蛇已知基因.csv",
       file_kn_B="NDR2K五步蛇已知基因.csv"),
  list(gene="MBD3L5", seq="TSS2K", unk="眼镜蛇", kn="烙铁头",
       unk_en="Naja atra", kn_en="Protobothrops mucrosquamatus",
       file_unk="NDR2K未知预测眼镜蛇基因.csv",
       file_kn_A="NDR2K眼镜蛇已知基因.csv",
       file_kn_B="NDR2K烙铁头已知基因.csv"),
  list(gene="KLRC2", seq="NDR", unk="眼镜蛇", kn="烙铁头",
       unk_en="Naja atra", kn_en="Protobothrops mucrosquamatus",
       file_unk="NDR未知预测眼镜蛇.csv",
       file_kn_A="NDR眼镜蛇已知基因.csv",
       file_kn_B="NDR烙铁头已知基因.csv")
)

sp_abbr_map <- c(
  "Naja atra"                    = "Naja",
  "Deinagkistrodon acutus"       = "Deina",
  "Protobothrops mucrosquamatus" = "Proto"
)

# ===================== 两行布局 =====================
row_map <- c(
  "Naja atra|Deinagkistrodon acutus" = 1,
  "Naja atra|Protobothrops mucrosquamatus" = 2,
  "Deinagkistrodon acutus|Protobothrops mucrosquamatus" = 2
)

row_plots <- list(list(), list())

for (cfg in plot_configs) {
  cat("\n>> plotting:", cfg$gene, "|", cfg$seq, "\n")
  
  df_unk <- read_gene_csv(cfg$file_unk)
  df_kn_A <- read_gene_csv(cfg$file_kn_A)
  df_kn_B <- read_gene_csv(cfg$file_kn_B)
  
  v_unk  <- get_gene_vals(df_unk,  cfg$gene)
  v_kn_A <- get_gene_vals(df_kn_A, cfg$gene)
  v_kn_B <- get_gene_vals(df_kn_B, cfg$gene)
  
  if (is.null(v_unk) || is.null(v_kn_A) || is.null(v_kn_B)) {
    cat("  [skip] data missing (check gene", cfg$gene, "in", cfg$file_unk, ")\n")
    next
  }
  
  left_lab  <- paste0("Pred.",  sp_abbr_map[[cfg$unk_en]], "<br>vs<br>True.", sp_abbr_map[[cfg$kn_en]])
  right_lab <- paste0("True.",  sp_abbr_map[[cfg$unk_en]], "<br>vs<br>True.", sp_abbr_map[[cfg$kn_en]])
  
  plot_df <- data.frame(
    Group = factor(c(rep(left_lab,length(v_unk)),rep(left_lab,length(v_kn_B)),
                     rep(right_lab,length(v_kn_A)),rep(right_lab,length(v_kn_B))),
                   levels=c(left_lab, right_lab)),
    Snake_Species = factor(c(rep(cfg$unk_en,length(v_unk)),rep(cfg$kn_en,length(v_kn_B)),
                             rep(cfg$unk_en,length(v_kn_A)),rep(cfg$kn_en,length(v_kn_B))),
                           levels=c(cfg$unk_en, cfg$kn_en)),
    Value = c(v_unk, v_kn_B, v_kn_A, v_kn_B)
  )
  
  # 【修改】标题：基因名斜体、(NDR)/(TSS2K)正体
  p <- draw_gene_boxplot(plot_df, paste0("*", cfg$gene, "* (**", cfg$seq, "**)"), left_lab, right_lab)
  
  r <- row_map[[paste(cfg$unk_en, cfg$kn_en, sep = "|")]]
  row_plots[[r]][[length(row_plots[[r]]) + 1]] <- p
  
  cat("  [done] -> row", r, "\n")
}

# ===================== 组合与绘制 =====================
plot_list <- unlist(row_plots, recursive = FALSE)

if (length(plot_list) == 0) {
  cat("\n[ERROR] no plots to export!\n")
} else {
  n_per_row <- sapply(row_plots, length)
  n_max     <- max(n_per_row)
  n_plot_rows <- sum(n_per_row > 0)
  
  cat("\n>> combining: plot rows =", n_plot_rows, ", per row =", paste(n_per_row, collapse="/"), "\n")
  
  save_dir <- "/400T/guxiaoyang/Gene_Boxplot_External_Validation"
  dir.create(save_dir, recursive=TRUE, showWarnings=FALSE)
  
  subplot_width  <- 5.25
  subplot_height <- 9.0
  
  # 第2排图例样式（沿用原 4 基因版的紧凑图例主题）
  legend2_theme <- theme(
    legend.text       = element_text(size = 4.6, vjust = 0.5, margin = margin(l = 0)),
    legend.title      = element_text(size = 4.6, face = "bold", vjust = 0.5, margin = margin(r = 3)),
    legend.key.size   = unit(0.2, "cm"),
    legend.spacing.x  = unit(0.06, "cm"),
    legend.margin     = margin(0, 0, 0, 0),
    legend.box.margin = margin(0, 0, 0, 0)
  )
  
  # 第1排：单图 + 占位（图例保留在图内底部，面板宽度已锁 3.8cm）
  row1 <- wrap_plots(list(wrap_elements(fix_panel_width(row_plots[[1]][[1]])), plot_spacer()))
  
  # 第2排：两图，各自保留原生图例（格式与 4 基因版一致），面板宽度锁定
  row2 <- wrap_plots(lapply(row_plots[[2]], function(p) wrap_elements(fix_panel_width(p & legend2_theme))))
  
  content_w <- n_max * subplot_width
  content_h <- n_plot_rows * (subplot_height + STRIP_CM)
  npc_per_cm <- 1 / content_h
  heading_gp <- gpar(fontsize = 12, fontface = "bold")
  
  draw_final <- function() {
    grid.newpage()
    pushViewport(viewport(x = 0.5, y = 0.5,
                          width  = unit(content_w, "cm"),
                          height = unit(content_h, "cm")))
    
    grid.text("Gene Expression Boxplot",
              x = 0.5, y = 1 - (STRIP_CM / 2) * npc_per_cm,
              gp = heading_gp)
    pushViewport(viewport(x = 0.5,
                          y = 1 - (STRIP_CM + subplot_height / 2) * npc_per_cm,
                          width  = 1,
                          height = subplot_height * npc_per_cm))
    grid.draw(patchworkGrob(row1))
    popViewport()
    
    if (length(row_plots[[2]]) >= 1) {
      y_head2 <- (subplot_height + STRIP_CM / 2) * npc_per_cm
      y_plots <- (subplot_height / 2) * npc_per_cm
      SHIFT_CM <- 0.4
      for (j in seq_along(row_plots[[2]])) {
        dir <- if (j == 1) -1 else 1
        x_c <- (j - 0.5) / n_max + dir * (SHIFT_CM / content_w)
        grid.text("Gene Expression Boxplot", x = x_c, y = y_head2, gp = heading_gp)
      }
      pushViewport(viewport(x = 0.5, y = y_plots,
                            width  = 1,
                            height = subplot_height * npc_per_cm,
                            clip   = "off"))
      grid.draw(patchworkGrob(row2))
      popViewport()
    }
    
    popViewport()
  }
  
  cat("\n>> rendering plot...\n")
  draw_final()
  
  cairo_pdf(
    filename = file.path(save_dir, "Gene_Boxplot_3Genes.pdf"),
    width    = 21.0 / 2.54,
    height   = 29.7 / 2.54
  )
  draw_final()
  dev.off()
  
  cat("\n[DONE]\n")
  cat("each plot:", subplot_width, "x", subplot_height,
      "cm (locked) | content:", content_w, "x", content_h,
      "cm | PDF:", file.path(save_dir, "Gene_Boxplot_3Genes.pdf"), "\n")
}