rm(list = ls())
graphics.off()

# ===================== 1. 加载必要包 =====================
pkgs <- c("ggplot2", "dplyr", "stringr", "patchwork", "ggtext", "grid")

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}

library(ggplot2)
library(dplyr, warn.conflicts = FALSE)
library(stringr)
library(patchwork)
library(ggtext)
library(grid)

# ===================== 2. 核心映射表（修复重复键冲突） =====================
indicator_abbr_map <- list(
  "肌红蛋白(电化学发光法）" = "MYO", "间接胆红素" = "IBIL", "钾(HR)" = "K", "钠(HR)" = "Na",
  "血小板(HR)" = "PLT", "肌钙蛋白I（电化学发光法）" = "cTnI", "肌酸激酶同工酶" = "CK-MB",
  "纤维蛋白原(HR)" = "FIB", "管型（低倍视野）" = "CAST-M", "直接胆红素" = "DBIL",
  "总胆红素" = "TBIL", "年龄" = "Age", "尿酸(HR)" = "UA", "丙氨酸氨基转移酶(HR)" = "ALT",
  "上皮细胞" = "EC", "电导率" = "Cond.", "氯(HR)" = "CL", "CK—MB占比" = "ck_mb/ck",
  "磷酸肌酸激酶(HR)" = "CK", "隐血(HR)" = "BLD", "酸碱度(HR)" = "PH", "谷丙比谷草" = "AST/ALT",
  "血红蛋白(HR)" = "HGB", "血小板压积" = "PCT", "血小板分布宽度" = "PDW", "葡萄糖(HR)" = "GLU",
  "胆碱酯酶" = "CHE", "肌酐" = "CREA", "结晶" = "X'TAL", "细菌" = "BACT",
  "红细胞平均体积(HR)" = "MCV", "红细胞压积(HR)" = "HCT", "红细胞分布宽度SD" = "RDW-SD",
  "红细胞分布宽度CV" = "RDW-CV", "红细胞(HR)" = "RBC", "红细胞" = "RBC(UF)", "粘液丝" = "MUCUS",
  "类酵母细胞" = "YLC", "管型" = "CAST", "碳酸氢盐(总)" = "HCO3", "直胆/总胆" = "DBIL/TBIL",
  "白蛋白(HR)" = "ALB", "白细胞(HR)" = "WBC", "白细胞" = "WBC(UF)", "白球比" = "A/G",
  "病理管型" = "P.CAST", "球蛋白" = "GLB", "淋巴细胞比率" = "LYMPH%", "淋巴细胞数" = "LYMPH#",
  "活化部分凝血活酶时间(HR)" = "APTT", "比重(HR)" = "SG", "总钙(HR)" = "TCa", "总蛋白(HR)" = "TP",
  "平均血红蛋白量" = "MCH", "平均血红蛋白浓度" = "MCHC", "平均血小板体积" = "MPV",
  "尿蛋白(HR)" = "PRO", "尿素(HR)" = "UREA", "小圆上皮细胞" = "SRC", "天门冬氨酸氨基转移酶(HR)" = "AST",
  "大型血小板比率" = "P-LCR", "嗜酸性粒细胞比率" = "EO%", "嗜酸性粒细胞数" = "EO#",
  "嗜碱性粒细胞比率" = "BASO%", "嗜碱性粒细胞数" = "BASO#", "单核细胞比率" = "MONO%",
  "单核细胞数" = "MONO#", "凝血酶时间" = "TT", "凝血酶原百分率" = "PT-%", "凝血酶原时间(HR)" = "PT",
  "中性细胞比率" = "NEUT%", "中性细胞数" = "NEUT#", "α-羟丁酸脱氢酶(HR)" = "HBDH",
  "WBC(高倍视野)" = "WBC-M", "RBC(高倍视野)" = "RBC-M", "PT国际标准化比值" = "INR",
  "EC(高倍视野)" = "EC-M", "C-反应蛋白" = "CRP"
)

get_abbr <- function(cn_name) {
  if (cn_name %in% names(indicator_abbr_map)) {
    return(indicator_abbr_map[[cn_name]])
  }
  return(cn_name)
}

# ===================== 3. 拉丁名斜体工具 =====================
italicize_latin <- function(x) {
  x <- str_replace_all(x, fixed("Naja atra"), "<i>Naja atra</i>")
  x <- str_replace_all(x, fixed("Deinagkistrodon acutus"), "<i>Deinagkistrodon acutus</i>")
  x <- str_replace_all(x, fixed("Protobothrops mucrosquamatus"), "<i>Protobothrops mucrosquamatus</i>")
  return(x)
}

snake_legend_labels <- c(
  "Naja" = "<i>Naja atra</i>",
  "Deina" = "<i>Deinagkistrodon acutus</i>",
  "Proto" = "<i>Protobothrops mucrosquamatus</i>"
)

# ===================== 4. 数据处理函数（核心修复：尿蛋白半定量转换） =====================
standardize_colnames <- function(colnames) {
  colnames %>% str_trim()
}

convert_numeric_cols <- function(df) {
  snake_cols <- grep("蛇种|Species|预测|中毒", colnames(df), value = TRUE, ignore.case = TRUE)
  name_cols <- grep("姓名|住院号|Name|ID", colnames(df), value = TRUE, ignore.case = TRUE)
  non_numeric_cols <- unique(c(name_cols, snake_cols, "Group", "Group_Label"))
  
  numeric_cols <- setdiff(colnames(df), non_numeric_cols)
  
  df[numeric_cols] <- lapply(numeric_cols, function(x) {
    vals <- as.character(df[[x]])
    vals <- str_trim(vals)
    
    # --------------------------
    # 单独处理尿蛋白(HR)半定量结果
    # --------------------------
    if (x == "尿蛋白(HR)") {
      vals <- str_replace_all(vals, "^-$|^阴性$|^未见$", "0")
      vals <- str_replace_all(vals, "^±$|^[+]-$|^微量$|^少许$", "0.5")
      vals <- str_replace_all(vals, "^[+]$|^[+]1$", "1")
      vals <- str_replace_all(vals, "^[+]2$|^[+][+]$", "2")
      vals <- str_replace_all(vals, "^[+]3$|^[+][+][+]$", "3")
      vals <- str_replace_all(vals, "^[+]4$|^[+][+][+][+]$", "4")
    }
    
    # 通用数值转换规则
    vals <- str_replace_all(vals, "^>180[.]00$", "180")
    vals <- str_replace_all(vals, "^>150[.]00$", "150")
    vals <- str_replace_all(vals, "^>180$", "180")
    vals <- str_replace_all(vals, "^<21$", "10")
    vals <- str_replace_all(vals, "^<0[.]50$", "0.25")
    
    # 无法测量值转NA
    vals <- str_replace_all(
      vals,
      "^无法测出$|^无法检出$|^无法计算$|^空白$|^$",
      NA_character_
    )
    
    suppressWarnings(as.numeric(vals))
  })
  
  return(df)
}

load_data_actual <- function(group_name, data_type, indicator_type) {
  # 每个组合的提取结果 CSV 所在文件夹（与 extract 脚本输出目录对应）
  group_dir_map <- c(
    "Pred_Naja_atra_vs_Deinagkistrodon_acutus" =
      "/400T/guxiaoyang/PredNaja_vs_Deina_Indicator_Validation",
    "Pred_Naja_atra_vs_Protobothrops_mucrosquamatus" =
      "/400T/guxiaoyang/PredNaja_vs_Proto_Indicator_Validation",
    "Pred_Deinagkistrodon_acutus_vs_Protobothrops_mucrosquamatus" =
      "/400T/guxiaoyang/PredDeina_vs_Proto_Indicator_Validation"
  )
  base_dir <- unname(group_dir_map[group_name])
  
  file_name <- sprintf("%s_%s_%s血检指标.csv", group_name, data_type, indicator_type)
  file_path <- file.path(base_dir, file_name)
  
  cat("\n📁 尝试读取:", file_path, "\n")
  
  if (!file.exists(file_path)) {
    warning(sprintf("File not found: %s", file_path))
    return(NULL)
  }
  
  df <- tryCatch(
    read.csv(file_path, fileEncoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE),
    error = function(e) read.csv(file_path, fileEncoding = "GBK", stringsAsFactors = FALSE, check.names = FALSE)
  )
  
  cat("原始列数:", ncol(df), "原始行数:", nrow(df), "\n")
  
  colnames(df) <- standardize_colnames(colnames(df))
  df <- convert_numeric_cols(df)
  
  pred_col <- grep("预测", colnames(df), value = TRUE)[1]
  true_col <- grep("中毒", colnames(df), value = TRUE)[1]
  
  if (data_type == "未知组") {
    if (is.na(pred_col)) {
      warning("找不到预测蛇种列！")
      return(NULL)
    }
    df$Snake_Species_CN <- str_trim(as.character(df[[pred_col]]))
    cat("✅ 未知组蛇种:", paste(unique(df$Snake_Species_CN), collapse = ", "), "\n")
  } else {
    if (is.na(true_col)) {
      warning("找不到中毒蛇种列！")
      return(NULL)
    }
    df$Snake_Species_CN <- str_trim(as.character(df[[true_col]]))
    cat("✅ 已知组蛇种:", paste(unique(df$Snake_Species_CN), collapse = ", "), "\n")
  }
  
  return(df)
}

# ===================== 5. 绘图函数（方括号优化+子图指标简称标题字号=4） =====================
draw_single_plot <- function(
    df_left,
    df_right,
    col_name,
    plot_title,
    snake_mapping,
    snake_colors,
    legend_labels,
    left_label,
    right_label
) {
  
  # 修复列检查逻辑：任意一侧缺少列即跳过
  if (!col_name %in% colnames(df_left)) {
    cat("  ❌ 跳过:", get_abbr(plot_title), "| 左侧缺少列:", col_name, "\n")
    return(list(plot = NULL, status = "missing_col", col_name = col_name))
  }
  
  if (!col_name %in% colnames(df_right)) {
    cat("  ❌ 跳过:", get_abbr(plot_title), "| 右侧缺少列:", col_name, "\n")
    return(list(plot = NULL, status = "missing_col", col_name = col_name))
  }
  
  df_left$Group <- left_label
  df_right$Group <- right_label
  
  plot_df <- bind_rows(df_left, df_right) %>%
    mutate(
      Snake_Species = recode(Snake_Species_CN, !!!snake_mapping, .default = NA_character_)
    ) %>%
    filter(!is.na(Snake_Species)) %>%
    select(Group, Snake_Species, Value = all_of(col_name)) %>%
    filter(!is.na(Value))
  
  if (nrow(plot_df) == 0) {
    cat("  ⚠️ 跳过:", get_abbr(plot_title), "| 无有效数值\n")
    return(list(plot = NULL, status = "no_data", col_name = col_name))
  }
  
  plot_df$Group <- factor(plot_df$Group, levels = c(left_label, right_label))
  plot_df$Snake_Species <- factor(plot_df$Snake_Species, levels = names(snake_colors))
  
  # Wilcoxon秩和检验
  get_star_label <- function(group_data, group_name) {
    snake_levels <- unique(as.character(group_data$Snake_Species))
    
    if (length(snake_levels) < 2) {
      cat("      [", group_name, "] 仅1种蛇，跳过检验\n")
      return("")
    }
    
    vals1 <- group_data$Value[group_data$Snake_Species == snake_levels[1]] %>% na.omit()
    vals2 <- group_data$Value[group_data$Snake_Species == snake_levels[2]] %>% na.omit()
    
    cat("      [", group_name, "] ", snake_levels[1], "n=", length(vals1),
        " | ", snake_levels[2], "n=", length(vals2), "\n")
    
    if (length(vals1) < 3 || length(vals2) < 3) {
      cat("      [", group_name, "] 样本数<3，跳过检验\n")
      return("")
    }
    
    p_val <- tryCatch(
      wilcox.test(vals1, vals2, exact = FALSE)$p.value,
      error = function(e) {
        cat("      [", group_name, "] 检验错误:", e$message, "\n")
        return(NA)
      }
    )
    
    cat("      [", group_name, "] p=", format(p_val, digits = 4), "\n")
    
    if (is.na(p_val)) return("")
    if (p_val < 0.001) return("***")
    if (p_val < 0.01) return("**")
    if (p_val < 0.05) return("*")
    return("ns")
  }
  
  left_star <- get_star_label(plot_df %>% filter(Group == left_label), "左组")
  right_star <- get_star_label(plot_df %>% filter(Group == right_label), "右组")
  
  # ==========================================================
  # 计算坐标：统一所有血检指标子图中的方括号视觉比例
  # ==========================================================
  y_max <- max(plot_df$Value, na.rm = TRUE)
  y_min <- min(plot_df$Value, na.rm = TRUE)
  y_range <- y_max - y_min
  
  # 极端情况下避免纵坐标范围为 0，保证方括号仍可正常显示
  if (is.na(y_range) || is.infinite(y_range) || y_range <= 0) {
    y_range <- max(abs(y_max), 1)
  }
  
  # 方括号横向宽度
  bracket_half_width <- 0.22
  
  # 下面三个参数全部按每张子图的纵坐标范围比例设置，
  # 从而保证不同血检指标子图中的竖线长度、间距和顶部留白视觉一致
  bracket_gap    <- y_range * 0.10
  bracket_height <- y_range * 0.045
  star_gap       <- y_range * 0.025
  
  bracket_bottom <- y_max + bracket_gap
  bracket_top    <- bracket_bottom + bracket_height
  star_y         <- bracket_top + star_gap
  
  # ==========================================================
  # 统一显著性标注几何位置（关键：所有子图完全一致）：
  # 1) 无论本图是 ns 还是星号，顶部留白永远按最大字号（4号星号）预留，
  #    保证每张方括号+标注的相对位置一模一样
  # 2) 文字统一用 vjust = 0.2（基线对齐），ns 与星号视觉同高
  # ==========================================================
  left_size  <- ifelse(left_star == "ns", 2.5, 4)
  right_size <- ifelse(right_star == "ns", 2.5, 4)
  
  # 星号字形在字框上半部、ns 在下半部，用不同 vjust 让两者墨迹底部对齐：
  # ns 用 0.2，星号用 0.5 往下压
  left_vjust  <- ifelse(left_star == "ns", 0.2, 0.5)
  right_vjust <- ifelse(right_star == "ns", 0.2, 0.5)
  
  # 显式控制纵坐标上下边界，避免不同指标的默认 expand 导致视觉比例不一致
  y_lower <- y_min - y_range * 0.05
  y_upper <- star_y + y_range * 0.12
  
  cat("    [", get_abbr(plot_title), "] y_max=", round(y_max, 2),
      " | 星号y=", round(star_y, 2),
      " | 左=", left_star, " | 右=", right_star, "\n")
  
  # 绘图
  p <- ggplot(plot_df, aes(x = Group, y = Value, fill = Snake_Species)) +
    geom_boxplot(
      width = 0.65,
      alpha = 0.85,
      outlier.size = 0.5,
      position = position_dodge(width = 0.8)
    ) +
    # 散点与箱线图完美对齐
    geom_point(
      aes(group = Snake_Species),
      size = 0.4,
      alpha = 0.35,
      position = position_jitterdodge(
        jitter.width = 0.1,
        dodge.width = 0.8
      )
    ) +
    
    # 左组显著性方括号
    annotate("segment", x = 1 - bracket_half_width, xend = 1 - bracket_half_width,
             y = bracket_bottom, yend = bracket_top, color = "black", size = 0.3) +
    annotate("segment", x = 1 + bracket_half_width, xend = 1 + bracket_half_width,
             y = bracket_bottom, yend = bracket_top, color = "black", size = 0.3) +
    annotate("segment", x = 1 - bracket_half_width, xend = 1 + bracket_half_width,
             y = bracket_top, yend = bracket_top, color = "black", size = 0.3) +
    annotate("text", x = 1, y = star_y, label = left_star,
             size = left_size,
             fontface = "bold", vjust = left_vjust, color = "black") +
    
    # 右组显著性方括号
    annotate("segment", x = 2 - bracket_half_width, xend = 2 - bracket_half_width,
             y = bracket_bottom, yend = bracket_top, color = "black", size = 0.3) +
    annotate("segment", x = 2 + bracket_half_width, xend = 2 + bracket_half_width,
             y = bracket_bottom, yend = bracket_top, color = "black", size = 0.3) +
    annotate("segment", x = 2 - bracket_half_width, xend = 2 + bracket_half_width,
             y = bracket_top, yend = bracket_top, color = "black", size = 0.3) +
    annotate("text", x = 2, y = star_y, label = right_star,
             size = right_size,
             fontface = "bold", vjust = right_vjust, color = "black") +
    
    scale_fill_manual(
      values = snake_colors,
      breaks = names(snake_colors),
      labels = legend_labels[names(snake_colors)],
      drop = FALSE
    ) +
    labs(
      title = get_abbr(plot_title),
      x = "",
      y = "Value",
      fill = "Snake Species"
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0))) +
    coord_cartesian(
      ylim = c(y_lower, y_upper),
      clip = "off"
    ) +
    theme_bw(base_size = 7) +
    theme(
      # ======================================
      # 核心修改1：子图血检指标英文简称标题字号 = 4
      # ======================================
      plot.title = element_text(hjust = 0.5, size = 8, face = "bold", margin = margin(b = 1)),
      axis.text.x = element_markdown(angle = 0, hjust = 0.5, size = 4.5, lineheight = 0.8, face = "bold"),
      axis.text.y = element_text(size = 5.5, face = "bold"),
      axis.title.y = element_text(size = 5.5, face = "bold"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(color = "black", fill = NA, size = 0.4),
      legend.position = "bottom",
      legend.title = element_text(size = 5.5, face = "bold"),
      legend.text = element_markdown(size = 5),
      legend.key.size = unit(0.25, "cm"),
      legend.margin = margin(t = 0, b = 0, unit = "pt"),
      plot.margin = margin(10, 1, 1, 1, unit = "pt"),
      axis.ticks = element_line(size = 0.25)
    )
  
  return(list(plot = p, status = "ok", col_name = col_name))
}

# ===================== 6. 导出函数（PDF兼容+详细汇总） =====================
export_A4_paginated <- function(
    plot_results,
    group_code,
    type_code,
    save_dir
) {
  
  plot_list <- lapply(plot_results, function(x) x$plot)
  plot_list <- plot_list[!sapply(plot_list, is.null)]
  
  missing_cols <- sapply(plot_results, function(x) {
    if (x$status == "missing_col") return(x$col_name) else return(NA_character_)
  })
  missing_cols <- missing_cols[!is.na(missing_cols)]
  
  no_data_cols <- sapply(plot_results, function(x) {
    if (x$status == "no_data") return(x$col_name) else return(NA_character_)
  })
  no_data_cols <- no_data_cols[!is.na(no_data_cols)]
  
  cat("\n📊 ", group_code, " | ", type_code, "\n", sep = "")
  cat("  ✅ 成功绘制:", length(plot_list), "个\n")
  cat("  ❌ 缺少列名:", length(missing_cols), "个\n")
  cat("  ⚠️ 无有效数据:", length(no_data_cols), "个\n")
  
  if (length(missing_cols) > 0) {
    cat("     缺少列:", paste(missing_cols, collapse = "；"), "\n")
  }
  if (length(no_data_cols) > 0) {
    cat("     无数据列:", paste(no_data_cols, collapse = "；"), "\n")
  }
  
  if (length(plot_list) == 0) {
    cat("❌ 当前分类无图可绘\n")
    return(list(
      success = FALSE,
      plotted = 0,
      missing = missing_cols,
      no_data = no_data_cols
    ))
  }
  
  n_col <- 5
  per_page <- 35
  total_pages <- ceiling(length(plot_list) / per_page)
  
  for (page in seq_len(total_pages)) {
    start <- (page - 1) * per_page + 1
    end <- min(page * per_page, length(plot_list))
    page_plots <- plot_list[start:end]
    n_row <- ceiling(length(page_plots) / n_col)
    
    # A4高度自动缩放
    real_height_cm <- 29.7 * n_row / 6
    
    # 总标题（拉丁名斜体）
    title_text <- str_replace_all(group_code, "_", " ")
    title_text <- paste0(title_text, "<br>", type_code)
    title_text <- italicize_latin(title_text)
    
    # ======================================
    # 核心修改2：
    # 页面大标题样式放进 plot_annotation(theme = ...)
    # "&" 后面只保留 legend.position，
    # 避免把子图标题字号覆盖成 12
    # ======================================
    combined <- wrap_plots(page_plots, ncol = n_col, nrow = n_row) +
      plot_layout(guides = "collect") +
      plot_annotation(
        title = title_text,
        theme = theme(
          plot.title = element_markdown(hjust = 0.5, size = 12, face = "bold", lineheight = 1.1)
        )
      ) &
      theme(
        legend.position = "bottom"
      )
    
    # 导出PDF（兼容AI编辑）
    output_file <- file.path(
      save_dir,
      paste0(group_code, "_", type_code, "_Page_", page, ".pdf")
    )
    
    pdf(
      file = output_file,
      width = 21 / 2.54,
      height = real_height_cm / 2.54,
      family = "Helvetica",
      useDingbats = FALSE
    )
    print(combined)
    dev.off()
    
    cat("  ✅ 已导出:", output_file, "\n")
  }
  
  return(list(
    success = TRUE,
    plotted = length(plot_list),
    missing = missing_cols,
    no_data = no_data_cols
  ))
}

# ===================== 7. 简化配置生成函数 =====================
make_indicator_group <- function(
    file_type,
    type_code,
    indicators
) {
  
  return(
    list(
      file_type = file_type,
      type_code = type_code,
      indicators = indicators
    )
  )
}

# =========================================================
# 8. 分组配置（✅ 100%使用你提供的正确指标列表）
# =========================================================
plot_configs <- list(
  
  # =======================================================
  # 组合 1
  # Pred.Naja atra vs Deinagkistrodon acutus
  # 一致性：17 | 相似性：33
  # =======================================================
  list(
    group_code = "Pred_Naja_atra_vs_Deinagkistrodon_acutus",
    
    left_label = "Pred.<i>Naja</i><br>vs<br>True.<i>Deina</i>",
    right_label = "True.<i>Naja</i><br>vs<br>True.<i>Deina</i>",
    
    pred_sp = "Pred. Naja atra",
    true_sp1 = "Naja atra",
    true_sp2 = "Deinagkistrodon acutus",
    
    snake_map = c(
      "Pred. Naja atra" = "Naja",
      "Naja atra" = "Naja",
      "Deinagkistrodon acutus" = "Deina"
    ),
    
    snake_color = c(
      "Naja" = "#3498DB",
      "Deina" = "#E74C3C"
    ),
    
    legend_label = c(
      "Naja" = "<i>Naja atra</i>",
      "Deina" = "<i>Deinagkistrodon acutus</i>"
    ),
    
    indicator_groups = list(
      
      make_indicator_group(
        file_type = "一致性",
        type_code = "Consistent",
        indicators = c(
          "C-反应蛋白",
          "PT国际标准化比值",
          "丙氨酸氨基转移酶(HR)",
          "凝血酶原时间(HR)",
          "凝血酶原百分率",
          "凝血酶时间",
          "嗜碱性粒细胞数",
          "嗜酸性粒细胞数",
          "嗜酸性粒细胞比率",
          "小圆上皮细胞",
          "总胆红素",
          "病理管型",
          "磷酸肌酸激酶(HR)",
          "管型",
          "管型（低倍视野）",
          "纤维蛋白原(HR)",
          "肌红蛋白(电化学发光法）",
          "间接胆红素"
        )
      ),
      
      make_indicator_group(
        file_type = "相似性",
        type_code = "Similar",
        indicators = c(
          "α-羟丁酸脱氢酶(HR)",
          "中性细胞比率",
          "单核细胞数",
          "尿素(HR)",
          "尿酸(HR)",
          "平均血小板体积",
          "平均血红蛋白浓度",
          "平均血红蛋白量",
          "总蛋白(HR)",
          "总钙(HR)",
          "比重(HR)",
          "氯(HR)",
          "活化部分凝血活酶时间(HR)",
          "白细胞(HR)",
          "白蛋白(HR)",
          "碳酸氢盐(总)",
          "红细胞(HR)",
          "红细胞分布宽度CV",
          "红细胞分布宽度SD",
          "红细胞压积(HR)",
          "红细胞平均体积(HR)",
          "肌酐",
          "胆碱酯酶",
          "葡萄糖(HR)",
          "血小板分布宽度",
          "血小板压积",
          "血红蛋白(HR)",
          "酸碱度(HR)",
          "钠(HR)",
          "钾(HR)"
        )
      )
    )
  ),
  
  # =======================================================
  # 组合 2
  # Pred.Naja atra vs Protobothrops mucrosquamatus
  # 一致性：23 | 相似性：32
  # =======================================================
  list(
    group_code = "Pred_Naja_atra_vs_Protobothrops_mucrosquamatus",
    
    left_label = "Pred.<i>Naja</i><br>vs<br>True.<i>Proto</i>",
    right_label = "True.<i>Naja</i><br>vs<br>True.<i>Proto</i>",
    
    pred_sp = "Pred. Naja atra",
    true_sp1 = "Naja atra",
    true_sp2 = "Protobothrops mucrosquamatus",
    
    snake_map = c(
      "Pred. Naja atra" = "Naja",
      "Naja atra" = "Naja",
      "Protobothrops mucrosquamatus" = "Proto"
    ),
    
    snake_color = c(
      "Naja" = "#3498DB",
      "Proto" = "#E74C3C"
    ),
    
    legend_label = c(
      "Naja" = "<i>Naja atra</i>",
      "Proto" = "<i>Protobothrops mucrosquamatus</i>"
    ),
    
    indicator_groups = list(
      
      make_indicator_group(
        file_type = "一致性",
        type_code = "Consistent",
        indicators = c(
          "C-反应蛋白",
          "EC(高倍视野)",
          "WBC(高倍视野)",
          "上皮细胞",
          "丙氨酸氨基转移酶(HR)",
          "中性细胞数",
          "单核细胞数",
          "嗜碱性粒细胞数",
          "嗜酸性粒细胞比率",
          "小圆上皮细胞",
          "年龄",
          "总胆红素",
          "淋巴细胞比率",
          "电导率",
          "白细胞",
          "白细胞(HR)",
          "直胆/总胆",
          "管型",
          "管型（低倍视野）",
          "纤维蛋白原(HR)",
          "结晶",
          "肌红蛋白(电化学发光法）",
          "胆碱酯酶",
          "间接胆红素"
        )
      ),
      
      make_indicator_group(
        file_type = "相似性",
        type_code = "Similar",
        indicators = c(
          "PT国际标准化比值",
          "α-羟丁酸脱氢酶(HR)",
          "凝血酶原时间(HR)",
          "凝血酶原百分率",
          "凝血酶时间",
          "大型血小板比率",
          "尿素(HR)",
          "平均血小板体积",
          "平均血红蛋白浓度",
          "平均血红蛋白量",
          "总蛋白(HR)",
          "总钙(HR)",
          "比重(HR)",
          "氯(HR)",
          "活化部分凝血活酶时间(HR)",
          "球蛋白",
          "白球比",
          "白蛋白(HR)",
          "碳酸氢盐(总)",
          "红细胞分布宽度CV",
          "红细胞分布宽度SD",
          "红细胞压积(HR)",
          "红细胞平均体积(HR)",
          "肌酐",
          "葡萄糖(HR)",
          "血小板(HR)",
          "血小板分布宽度",
          "血小板压积",
          "血红蛋白(HR)",
          "酸碱度(HR)",
          "钠(HR)",
          "钾(HR)"
        )
      )
    )
  ),
  
  # =======================================================
  # 组合 3
  # Pred.Deinagkistrodon acutus vs Protobothrops mucrosquamatus
  # 一致性：31 | 相似性：28
  # =======================================================
  list(
    group_code = "Pred_Deinagkistrodon_acutus_vs_Protobothrops_mucrosquamatus",
    
    left_label = "Pred.<i>Deina</i><br>vs<br>True.<i>Proto</i>",
    right_label = "True.<i>Deina</i><br>vs<br>True.<i>Proto</i>",
    
    pred_sp = "Pred. Deinagkistrodon acutus",
    true_sp1 = "Deinagkistrodon acutus",
    true_sp2 = "Protobothrops mucrosquamatus",
    
    snake_map = c(
      "Pred. Deinagkistrodon acutus" = "Deina",
      "Deinagkistrodon acutus" = "Deina",
      "Protobothrops mucrosquamatus" = "Proto"
    ),
    
    snake_color = c(
      "Deina" = "#3498DB",
      "Proto" = "#E74C3C"
    ),
    
    legend_label = c(
      "Deina" = "<i>Deinagkistrodon acutus</i>",
      "Proto" = "<i>Protobothrops mucrosquamatus</i>"
    ),
    
    indicator_groups = list(
      
      make_indicator_group(
        file_type = "一致性",
        type_code = "Consistent",
        indicators = c(
          "C-反应蛋白",
          "EC(高倍视野)",
          "PT国际标准化比值",
          "RBC(高倍视野)",
          "WBC(高倍视野)",
          "上皮细胞",
          "丙氨酸氨基转移酶(HR)",
          "中性细胞数",
          "凝血酶原时间(HR)",
          "凝血酶原百分率",
          "凝血酶时间",
          "单核细胞数",
          "嗜碱性粒细胞数",
          "嗜酸性粒细胞数",
          "嗜酸性粒细胞比率",
          "小圆上皮细胞",
          "尿酸(HR)",
          "总胆红素",
          "淋巴细胞比率",
          "电导率",
          "病理管型",
          "白细胞",
          "白细胞(HR)",
          "磷酸肌酸激酶(HR)",
          "红细胞",
          "结晶",
          "肌红蛋白(电化学发光法）",
          "肌钙蛋白I（电化学发光法）",
          "胆碱酯酶",
          "谷丙比谷草",
          "间接胆红素"
        )
      ),
      
      make_indicator_group(
        file_type = "相似性",
        type_code = "Similar",
        indicators = c(
          "α-羟丁酸脱氢酶(HR)",
          "单核细胞比率",
          "嗜碱性粒细胞比率",
          "大型血小板比率",
          "尿素(HR)",
          "平均血小板体积",
          "平均血红蛋白浓度",
          "平均血红蛋白量",
          "总蛋白(HR)",
          "总钙(HR)",
          "比重(HR)",
          "氯(HR)",
          "活化部分凝血活酶时间(HR)",
          "球蛋白",
          "白球比",
          "白蛋白(HR)",
          "直胆/总胆",
          "碳酸氢盐(总)",
          "红细胞分布宽度CV",
          "红细胞分布宽度SD",
          "红细胞平均体积(HR)",
          "葡萄糖(HR)",
          "血小板(HR)",
          "血小板分布宽度",
          "酸碱度(HR)",
          "钠(HR)",
          "钾(HR)"
        )
      )
    )
  )
)

# =========================================================
# 9. 全局汇总报告
# =========================================================
all_missing_report <- list()

# =========================================================
# 10. 单个验证组合执行函数
# =========================================================
run_plot <- function(cfg) {
  
  cat("\n")
  cat("============================================================\n")
  cat("正在处理：", cfg$group_code, "\n")
  cat("============================================================\n")
  
  save_dir <- file.path(
    "/400T/guxiaoyang/Boxplot_Indicators",
    cfg$group_code
  )
  dir.create(
    save_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  for (indicator_cfg in cfg$indicator_groups) {
    
    current_file_type <- indicator_cfg$file_type
    current_type_code <- indicator_cfg$type_code
    current_indicators <- indicator_cfg$indicators
    
    cat("\n")
    cat("------------------------------------------------------------\n")
    cat("当前分类：", current_file_type, "\n")
    cat("预期指标数量：", length(current_indicators), "\n")
    cat("------------------------------------------------------------\n")
    
    df_unknown <- load_data_actual(
      group_name = cfg$group_code,
      data_type = "未知组",
      indicator_type = current_file_type
    )
    
    df_known <- load_data_actual(
      group_name = cfg$group_code,
      data_type = "已知组",
      indicator_type = current_file_type
    )
    
    if (
      is.null(df_unknown) ||
      is.null(df_known)
    ) {
      cat(
        "❌ 当前分类缺少输入文件或蛇种列，已跳过：",
        current_file_type,
        "\n"
      )
      
      all_missing_report[[
        paste0(
          cfg$group_code,
          "_",
          current_type_code
        )
      ]] <<- list(
        group = cfg$group_code,
        type = current_type_code,
        total = length(current_indicators),
        plotted = 0,
        missing = "输入文件不存在或蛇种列缺失",
        no_data = character(0)
      )
      
      next
    }
    
    # -----------------------------------------------------
    # 左侧外部验证：
    # Predicted unknown 第一蛇种 vs True 第二蛇种
    # -----------------------------------------------------
    df_left <- bind_rows(
      df_unknown %>%
        filter(
          Snake_Species_CN == cfg$pred_sp
        ),
      
      df_known %>%
        filter(
          Snake_Species_CN == cfg$true_sp2
        )
    )
    
    # -----------------------------------------------------
    # 右侧参照比较：
    # True 第一蛇种 vs True 第二蛇种
    # -----------------------------------------------------
    df_right <- df_known %>%
      filter(
        Snake_Species_CN %in%
          c(
            cfg$true_sp1,
            cfg$true_sp2
          )
      )
    
    cat(
      "左侧外部验证数据行数：",
      nrow(df_left),
      "| 右侧已知参照数据行数：",
      nrow(df_right),
      "\n"
    )
    
    plot_results <- lapply(
      current_indicators,
      function(indicator_name) {
        
        draw_single_plot(
          df_left = df_left,
          df_right = df_right,
          col_name = indicator_name,
          plot_title = indicator_name,
          snake_mapping = cfg$snake_map,
          snake_colors = cfg$snake_color,
          legend_labels = cfg$legend_label,
          left_label = cfg$left_label,
          right_label = cfg$right_label
        )
      }
    )
    
    export_report <- export_A4_paginated(
      plot_results = plot_results,
      group_code = cfg$group_code,
      type_code = current_type_code,
      save_dir = save_dir
    )
    
    all_missing_report[[
      paste0(
        cfg$group_code,
        "_",
        current_type_code
      )
    ]] <<- list(
      group = cfg$group_code,
      type = current_type_code,
      total = length(current_indicators),
      plotted = export_report$plotted,
      missing = export_report$missing,
      no_data = export_report$no_data
    )
  }
}

# =========================================================
# 11. 执行全部绘图
# =========================================================
suppressWarnings({
  run_plot(plot_configs[[1]])
  run_plot(plot_configs[[2]])
  run_plot(plot_configs[[3]])
})

# =========================================================
# 12. 输出漏掉指标汇总报告（详细到每个指标名称）
# =========================================================
cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║                   漏掉指标汇总报告                           ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n")

for (report_name in names(all_missing_report)) {
  
  r <- all_missing_report[[report_name]]
  
  cat("\n")
  cat(
    "【",
    r$group,
    " | ",
    r$type,
    "】\n",
    sep = ""
  )
  
  cat(
    "总计指标：",
    r$total,
    "| 成功绘制：",
    r$plotted,
    "| 列名不存在：",
    length(r$missing),
    "| 无有效数据：",
    length(r$no_data),
    "\n"
  )
  
  if (length(r$missing) > 0) {
    cat("❌ 列名不存在或输入异常：\n")
    
    for (col in r$missing) {
      cat(
        "   - ",
        col,
        "\n"
      )
    }
  }
  
  if (length(r$no_data) > 0) {
    cat("⚠️ 列存在但没有有效数值：\n")
    
    for (col in r$no_data) {
      cat(
        "   - ",
        col,
        "\n"
      )
    }
  }
}

# =========================================================
# 13. 导出绘图汇总 CSV
# =========================================================
summary_df <- bind_rows(
  lapply(
    all_missing_report,
    function(r) {
      
      data.frame(
        External_Combination = r$group,
        FC_Classification = r$type,
        Expected_Indicator_Count = r$total,
        Successfully_Plotted_Count = r$plotted,
        Missing_Column_Count = length(r$missing),
        No_Valid_Data_Count = length(r$no_data),
        Missing_Column_Names = paste(r$missing, collapse = "; "),
        No_Valid_Data_Names = paste(r$no_data, collapse = "; "),
        stringsAsFactors = FALSE
      )
    }
  )
)

summary_file <- file.path(
  "/400T/guxiaoyang/Boxplot_Indicators",
  "Boxplot绘图汇总报告.csv"
)
write.csv(
  summary_df,
  file = summary_file,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\n")
cat("============================================================\n")
cat("✅ 全部绘图完成！\n")
cat("✅ 已修改：子图血检指标英文简称标题字号统一 = 8\n")
cat("✅ 已修复：页面大标题与子图标题字号不再互相覆盖\n")
cat("✅ 已优化：所有血检指标子图的方括号竖线长度、间距和顶部留白比例统一\n")
cat("✅ 输出文件夹：/400T/guxiaoyang/Boxplot_Indicators\n")
cat("============================================================\n")

# =========================================================
# 14. 保存当前脚本到文件
# =========================================================
script_save_dir <- "/400T/guxiaoyang/Boxplot_Indicators"
dir.create(script_save_dir, recursive = TRUE, showWarnings = FALSE)

if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  script_save_path <- file.path(script_save_dir, "Consistency_Similarity_Boxplots.R")
  writeLines(code, script_save_path, useBytes = TRUE)
  cat("脚本已保存：", script_save_path, "\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}
