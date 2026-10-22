rm(list = ls())
if (!require("ggrepel")) install.packages("ggrepel")
if (!require("gridExtra")) install.packages("gridExtra")
library(readxl)
library(ggplot2)
library(dplyr, warn.conflicts = FALSE)
library(stringr)
library(scales)
library(ggrepel)
library(grid)
library(gridExtra)

# ===================== 1. 核心映射表（与已知组代码完全一致） =====================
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
  "红细胞分布宽度CV" = "RDW-CV", "红细胞(HR)" = "RBC", "红细胞" = "RBC", "粘液丝" = "MUCUS",
  "类酵母细胞" = "YLC", "管型" = "CAST", "碳酸氢盐(总)" = "HCO3", "直胆/总胆" = "DBIL/TBIL",
  "白蛋白(HR)" = "ALB", "白细胞(HR)" = "WBC", "白细胞" = "WBC", "白球比" = "A/G",
  "病理管型" = "P.CAST", "球蛋白" = "GLB", "淋巴细胞比率" = "LYMPH%", "淋巴细胞数" = "LYMPH#",
  "活化部分凝血活酶时间(HR)" = "APTT", "比重(HR)" = "SG", "总钙(HR)" = "TCa", "总蛋白(HR)" = "TP",
  "平均血红蛋白量" = "MCH", "平均血红蛋白浓度" = "MCHC", "平均血小板体积" = "MPV",
  "尿蛋白(HR)" = "PRO", "尿素(HR)" = "UREA", "小圆上皮细胞" = "SRC", "天门冬氨酸氨基转移酶(HR)" = "AST",
  "大型血小板比率" = "P-LCR", "嗜酸性粒细胞比率" = "EO%", "嗜酸性粒细胞数" = "EO#",
  "嗜碱性粒细胞比率" = "BASO%", "嗜碱性粒细胞数" = "BASO#", "单核细胞比率" = "MONO%",
  "单核细胞数" = "MONO#", "凝血酶时间" = "TT", "凝血酶原百分率" = "PT-%", "凝血酶原时间(HR)" = "PT",
  "中性细胞比率" = "NEUT%", "中性细胞数" = "NEUT#", "α-羟丁酸脱氢酶(HR)" = "HBDH",
  "WBC(高倍视野)" = "WBC-M", "RBC(高倍视野)" = "RBC-M", "PT国际标准化比值" = "INR",
  "EC(高倍视野)" = "EC-M", "C-反应蛋白" = "CRP",
  "总胆汁酸" = "TBA"  # 新增：避免中文编码警告
)

# ✅ 修正：完整拉丁学名，与已知组代码完全一致
snake_type_map <- list(
  "眼镜蛇" = "Naja atra",
  "五步蛇" = "Deinagkistrodon acutus",
  "烙铁头" = "Protobothrops mucrosquamatus",
  "银环蛇" = "Bungarus multicinctus",
  "竹叶青" = "Trimeresurus stejnegeri"
)

get_all_abbr <- function(chinese_name) {
  chinese_name_clean <- str_squish(chinese_name)
  abbr <- indicator_abbr_map[[chinese_name_clean]]
  if (!is.null(abbr)) return(abbr)
  return(chinese_name_clean)
}

get_snake_en <- function(chinese_snake) {
  snake_en <- snake_type_map[[chinese_snake]]
  if (!is.null(snake_en)) return(snake_en)
  return(chinese_snake)
}

# Liberation Sans 与 Windows Arial 度量兼容，服务器上粗斜体拼接整齐
plot_font <- "Liberation Sans"

# ===================== 2. 数据读取与预处理 =====================
data_known <- read_excel("/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_删列版.xlsx", col_names = TRUE, col_types = NULL)
known_snake_types_cn <- c("眼镜蛇", "五步蛇", "烙铁头", "银环蛇", "竹叶青")
data_known <- data_known[data_known$中毒蛇种 %in% known_snake_types_cn, ]

data_unknown <- read_excel("/400T/guxiaoyang/删除3名患者后_47未知病人血检项目数据.xlsx", col_names = TRUE, col_types = NULL)
unknown_valid_types <- c("眼镜蛇", "五步蛇")
data_unknown <- data_unknown[data_unknown$预测蛇种 %in% unknown_valid_types, ]

replace_na <- function(df) {
  df <- apply(df, 2, function(x) {
    x[x %in% c("", "无法检出", "无法测出", "无法计算")] <- NA
    return(x)
  })
  as.data.frame(df, stringsAsFactors = FALSE)
}
data_known <- replace_na(data_known)
data_unknown <- replace_na(data_unknown)

numeric_columns <- character()
for (col in colnames(data_known)) {
  if (col %in% c("住院号", "住院次数", "编号", "中毒蛇种", "预测蛇种")) next
  num_data_known <- suppressWarnings(as.numeric(data_known[[col]]))
  if (!(col %in% colnames(data_unknown))) next
  num_data_unknown <- suppressWarnings(as.numeric(data_unknown[[col]]))
  if (sum(!is.na(num_data_known)) > 0 || sum(!is.na(num_data_unknown)) > 0) {
    data_known[[col]] <- num_data_known
    data_unknown[[col]] <- num_data_unknown
    numeric_columns <- c(numeric_columns, col)
  }
}

cat("\n===== 数据读取完成 =====\n")
cat("已知样本数:", nrow(data_known), "| 未知样本数:", nrow(data_unknown), "\n")
cat("共有数值指标数:", length(numeric_columns), "\n")

# ===================== 3. 外部验证：画图顺序不变 =====================
validation_groups <- list(
  list(unknown = "眼镜蛇", known = "烙铁头",   label = "Pred.Naja atra vs Protobothrops mucrosquamatus"),
  list(unknown = "眼镜蛇", known = "五步蛇",   label = "Pred.Naja atra vs Deinagkistrodon acutus"),
  list(unknown = "五步蛇",  known = "烙铁头",   label = "Pred.Deinagkistrodon acutus vs Protobothrops mucrosquamatus")
)

results_df <- data.frame(
  Blood_Indicator_CN = character(),
  Unknown_Type_CN = character(),
  Known_Type_CN = character(),
  Sample_Size_Unknown = integer(),
  Sample_Size_Known = integer(),
  RankSumTest_pValue = numeric(),
  Significance_Level = character(),
  Significance_Mark = character(),
  Mean_Type1 = numeric(),
  Mean_Type2 = numeric(),
  Fold_Change = numeric(),
  log2FC = numeric(),
  neg_log10p = numeric(),
  Direction = character(),
  Direction_Label = character(),
  Conclusion = character(),
  Test_Status = character(),
  stringsAsFactors = FALSE
)

for (col in numeric_columns) {
  for (vg in validation_groups) {
    unk_type <- vg$unknown
    kn_type <- vg$known
    label_en <- vg$label
    
    unk_data <- data_unknown[data_unknown$预测蛇种 == unk_type, ][[col]] %>% na.omit()
    kn_data <- data_known[data_known$中毒蛇种 == kn_type, ][[col]] %>% na.omit()
    
    n_unk <- length(unk_data)
    n_kn <- length(kn_data)
    
    p_val <- NA
    sig_mark <- "NA"
    sig_desc <- "Test failed"
    conclusion <- paste(label_en, "- Test failed")
    test_status <- "Test failed"
    
    mean1 <- NA
    mean2 <- NA
    fc <- NA
    log2fc <- NA
    negp <- NA
    direction <- ""
    direction_label <- ""
    
    # ✅ 修正：样本量阈值统一为≥3
    if (n_unk >= 3 && n_kn >= 3) {
      tryCatch({
        wilcox_result <- wilcox.test(unk_data, kn_data, exact = FALSE)
        p_val <- wilcox_result$p.value
        
        mean1 <- mean(unk_data)
        mean2 <- mean(kn_data)
        fc <- mean2 / mean1
        # ✅ 修正：log2FC计算正确
        log2fc <- log2(fc)
        negp <- -log10(p_val)
        
        # ✅ 修正：箭头换成纯英文，避免编码警告
        if (fc > 1) {
          direction <- "up"
          direction_label <- paste0("Known(", get_snake_en(kn_type), ") > Unknown(", get_snake_en(unk_type), ")")
        } else if (fc < 1) {
          direction <- "down"
          direction_label <- paste0("Known(", get_snake_en(kn_type), ") < Unknown(", get_snake_en(unk_type), ")")
        } else {
          direction <- "equal"
          direction_label <- paste0("Known(", get_snake_en(kn_type), ") = Unknown(", get_snake_en(unk_type), ")")
        }
        
        if (!is.na(p_val)) {
          if (p_val < 0.001) {
            sig_mark <- "***"
            sig_desc <- "p < 0.001 (Extremely significant)"
            conclusion <- paste(label_en, "- Extremely significant difference")
          } else if (p_val < 0.01) { 
            sig_mark <- "**"
            sig_desc <- "p < 0.01 (Highly significant)"
            conclusion <- paste(label_en, "- Highly significant difference")
          } else if (p_val < 0.05) { 
            sig_mark <- "*"
            sig_desc <- "p < 0.05 (Significant)"
            conclusion <- paste(label_en, "- Significant difference")
          } else {
            sig_mark <- "ns"
            sig_desc <- "p >= 0.05 (Not significant)"
            conclusion <- paste(label_en, "- No significant difference")
          }
          test_status <- "Test success"
        }
      }, error = function(e) {
        message(paste("Test Error:", col, "(", label_en, ")", e$message))
      })
    } else {
      test_status <- "Insufficient samples"
      sig_desc <- paste0("Insufficient samples (Unknown:", n_unk, ", Known:", n_kn, ")")
      conclusion <- paste(label_en, "- Insufficient samples")
    }
    
    results_df <- results_df %>% add_row(
      Blood_Indicator_CN = col,
      Unknown_Type_CN = unk_type,
      Known_Type_CN = kn_type,
      Sample_Size_Unknown = n_unk,
      Sample_Size_Known = n_kn,
      RankSumTest_pValue = round(p_val, 6),
      Significance_Level = sig_desc,
      Significance_Mark = sig_mark,
      Mean_Type1 = round(mean1, 4),
      Mean_Type2 = round(mean2, 4),
      Fold_Change = round(fc, 4),
      log2FC = round(log2fc, 4),
      neg_log10p = round(negp, 4),
      Direction = direction,
      Direction_Label = direction_label,
      Conclusion = conclusion,
      Test_Status = test_status
    )
  }
}

# ===================== 4. 导出CSV =====================
csv_dir <- "/400T/guxiaoyang/47BloodTest_Wilcoxon_ExternalValidation"
if (!dir.exists(csv_dir)) dir.create(csv_dir, recursive = TRUE)

write.csv(results_df %>% mutate(Blood_Indicator_Abbr = sapply(Blood_Indicator_CN, get_all_abbr)),
          file.path(csv_dir, "ExternalValidation_Results.csv"), row.names = FALSE)

for (vg in validation_groups) {
  unk_type <- vg$unknown
  kn_type <- vg$known
  
  group_data <- results_df %>% 
    filter(Unknown_Type_CN == unk_type, Known_Type_CN == kn_type) %>%
    mutate(Blood_Indicator_Abbr = sapply(Blood_Indicator_CN, get_all_abbr))
  
  type1_en <- paste0("Pred.", get_snake_en(unk_type))
  type2_en <- get_snake_en(kn_type)
  file_name <- paste0(gsub(" ", "_", type1_en), "_vs_", gsub(" ", "_", type2_en), "_Results.csv")
  
  write.csv(group_data, file.path(csv_dir, file_name), row.names = FALSE)
  cat("✅ 分组CSV已导出:", file_name, "\n")
}

cat("\n===== CSV导出完成 =====\n")

# ===================== 5. 火山图（修改：图例横放在三张图下方） =====================
plot_dir <- "/400T/guxiaoyang/47BloodTest_Volcano_3Level_Combined"
if (!dir.exists(plot_dir)) dir.create(plot_dir, recursive = TRUE)

color_pal <- c(
  "Highly Significant (p < 0.01)" = "#F18867",
  "Significant (p < 0.05)" = "#FDAE61",
  "Not Significant (p >= 0.05)" = "#4A90E2"
)

success_results <- results_df %>% filter(Test_Status == "Test success")

cat("\n===== 检验完成 =====\n")
cat("总检验数:", nrow(results_df), "| 成功数:", nrow(success_results), "\n")

if (nrow(success_results) > 0) {
  plot_list <- list()
  
  # ---------- 统一全局坐标轴（所有图共用，保证等宽） ----------
  all_data <- success_results %>%
    filter(!is.infinite(log2FC), !is.na(neg_log10p), !is.na(log2FC))
  global_max_x <- ceiling(max(abs(all_data$log2FC), na.rm = TRUE) / 5) * 5
  global_max_y <- ceiling(max(all_data$neg_log10p, na.rm = TRUE))
  
  # ========== 极致空间优化参数 ==========
  POINT_SIZE <- 1.6
  LABEL_SIZE <- 2.2
  TITLE_SIZE <- 8
  AXIS_TEXT_SIZE <- 7
  AXIS_TITLE_SIZE <- 8
  BORDER_WIDTH <- 0.4
  PLOT_MARGIN <- unit(c(0.15, 0.15, 0.15, 0.15), "cm")
  
  for (i in 1:length(validation_groups)) {
    vg <- validation_groups[[i]]
    unk_type <- vg$unknown
    kn_type <- vg$known
    
    plot_data <- success_results %>%
      filter(Unknown_Type_CN == unk_type, Known_Type_CN == kn_type) %>%
      filter(!is.infinite(log2FC), !is.na(neg_log10p), !is.na(log2FC))
    
    if (nrow(plot_data) == 0) {
      p <- ggplot() + 
        geom_text(aes(x=0, y=0, label="No Valid Data"), size=LABEL_SIZE, color="gray50") +
        labs(title = vg$label) +
        theme_bw() +
        theme(
          text = element_text(family = plot_font),
          panel.grid = element_blank(),
          panel.border = element_rect(color = "black", linewidth = BORDER_WIDTH),
          plot.title = element_text(hjust = 0.5, size = TITLE_SIZE, face = "bold"),
          axis.text = element_blank(),
          axis.title = element_blank(),
          axis.ticks = element_blank(),
          legend.position = "none",
          plot.margin = PLOT_MARGIN
        )
      plot_list[[i]] <- p
      next
    }
    
    plot_data$Significance_Category <- case_when(
      plot_data$RankSumTest_pValue < 0.01 ~ "Highly Significant (p < 0.01)",
      plot_data$RankSumTest_pValue < 0.05 ~ "Significant (p < 0.05)",
      TRUE ~ "Not Significant (p >= 0.05)"
    )
    
    plot_data$Indicator_Abbr <- sapply(plot_data$Blood_Indicator_CN, get_all_abbr)
    
    type1_species <- get_snake_en(unk_type)
    type2_species <- get_snake_en(kn_type)
    plot_title <- bquote(plain("Pred.") * italic(.(type1_species)) ~ plain("vs") ~ italic(.(type2_species)))
    
    p <- ggplot(plot_data, aes(x = log2FC, y = neg_log10p, 
                               color = Significance_Category, 
                               label = Indicator_Abbr)) +
      geom_point(size = POINT_SIZE, alpha = 0.8) +
      geom_text_repel(
        size = LABEL_SIZE, 
        fontface = "bold", 
        force = 1.0,           
        max.overlaps = Inf,  
        segment.color = "gray50", 
        segment.size = 0.1,
        box.padding = 0.1
      ) +
      scale_color_manual(values = color_pal) +
      scale_x_continuous(limits = c(-global_max_x, global_max_x), breaks = seq(-global_max_x, global_max_x, by = 5)) +
      scale_y_continuous(limits = c(0, global_max_y), breaks = seq(0, global_max_y, by = 0.5)) +
      labs(
        title = plot_title,
        x = "log2(Fold Change)",
        y = "-log10(Wilcoxon p-value)"
      ) +
      theme_bw() +
      theme(
        text = element_text(family = plot_font),
        panel.grid = element_blank(),
        panel.border = element_rect(color = "black", linewidth = BORDER_WIDTH),
        plot.title = element_text(hjust = 0.5, size = TITLE_SIZE, face = "bold", margin = margin(b = 3)),
        axis.text = element_text(size = AXIS_TEXT_SIZE, face = "bold"),
        axis.title = element_text(size = AXIS_TITLE_SIZE, face = "bold", margin = margin(t = 2)),
        axis.ticks = element_line(linewidth = 0.25),
        legend.position = "none",
        plot.margin = PLOT_MARGIN
      )
    
    plot_list[[i]] <- p
  }
  
  # ========== 【关键改动1】 把图例改成横排，放在三张图下方 ==========
  legend_grob <- grobTree(
    textGrob("Significance", x = 0.40, y = 0.5, gp = gpar(fontsize = 7, fontface = "bold", family = plot_font)),
    pointsGrob(x = 0.452, y = 0.5, pch = 19, size = unit(1.5, "mm"), gp = gpar(col = "#F18867")),
    textGrob("p<0.01", x = 0.480, y = 0.5, gp = gpar(fontsize = 5.5, fontface = "bold", family = plot_font)),
    pointsGrob(x = 0.522, y = 0.5, pch = 19, size = unit(1.5, "mm"), gp = gpar(col = "#FDAE61")),
    textGrob("p<0.05", x = 0.550, y = 0.5, gp = gpar(fontsize = 5.5, fontface = "bold", family = plot_font)),
    pointsGrob(x = 0.594, y = 0.5, pch = 19, size = unit(1.5, "mm"), gp = gpar(col = "#4A90E2")),
    textGrob("p≥0.05", x = 0.616, y = 0.5, gp = gpar(fontsize = 5.5, fontface = "bold", family = plot_font))
  )
  
  # ========== 【关键改动2】 调整布局为「上3图 + 下图例」 ==========
  cat("\n===== 服务器模式：跳过RStudio预览，直接导出PDF =====\n")
  
  # ========== 导出最终PDF ==========
  A4_WIDTH_CM <- 21
  A4_HEIGHT_1_3_CM <- 29.7 / 3
  suppressWarnings({
    cairo_pdf(file.path(plot_dir, "Combined_Volcano_Plots_FINAL.pdf"),
              width = A4_WIDTH_CM / 2.54,
              height = A4_HEIGHT_1_3_CM / 2.54,
              family = plot_font)
    
    grid.arrange(
      grobs = c(plot_list, list(legend_grob)),
      layout_matrix = rbind(c(1, 2, 3), c(4, 4, 4)),
      heights = c(9, 1),
      padding = unit(0, "cm")
    )
    dev.off()
  })
  cat("✅ 最终版A4全宽1/3高度组合图已导出: Combined_Volcano_Plots_FINAL.pdf\n")
  
  # ========== 单张图批量导出 ==========
  for (i in 1:length(validation_groups)) {
    vg <- validation_groups[[i]]
    unk_type <- vg$unknown
    kn_type <- vg$known
    type1_en <- paste0("Pred.", get_snake_en(unk_type))
    type2_en <- get_snake_en(kn_type)
    file_name <- paste0(gsub(" ", "_", type1_en), "_vs_", gsub(" ", "_", type2_en), "_Volcano.pdf")
    
    suppressWarnings({
      cairo_pdf(file.path(plot_dir, file_name), width = 10.5/2.54, height = 14/2.54,
                family = plot_font)
      print(plot_list[[i]])
      dev.off()
    })
    cat("✅ 单张火山图已导出:", file_name, "\n")
  }
  
  cat("\n===== 所有火山图导出完成 =====\n")
  cat("输出目录:", plot_dir, "\n")
} else {
  cat("\n❌ 没有成功的检验结果，无法生成火山图\n")
}

cat("\n===== 全部分析完成 =====\n")




