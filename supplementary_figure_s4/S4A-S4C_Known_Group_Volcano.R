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

# ===================== 1. 核心映射表（与外部验证代码100%统一） =====================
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
  "总胆汁酸" = "TBA"
)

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

standardize_combo <- function(snake1, snake2) {
  paste0(snake1, " vs ", snake2)
}

# Liberation Sans 与 Windows Arial 度量兼容，服务器上粗斜体拼接整齐
plot_font <- "Liberation Sans"

# ===================== 2. 数据读取与预处理 =====================
data <- read_excel("/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_删列版.xlsx", col_names = TRUE, col_types = NULL)

known_snake_types_cn <- c("眼镜蛇", "五步蛇", "烙铁头")
filtered_data <- data[data$中毒蛇种 %in% known_snake_types_cn, ]

replace_na <- function(df) {
  df <- apply(df, 2, function(x) {
    x[x %in% c("", "无法检出", "无法测出", "无法计算")] <- NA
    return(x)
  })
  as.data.frame(df, stringsAsFactors = FALSE)
}

filtered_data <- replace_na(filtered_data)

numeric_columns <- character()

for (col in colnames(filtered_data)) {
  if (col %in% c("住院号", "住院次数", "编号")) next
  
  num_data <- suppressWarnings(as.numeric(filtered_data[[col]]))
  
  if (sum(!is.na(num_data)) > 0) {
    filtered_data[[col]] <- num_data
    numeric_columns <- c(numeric_columns, col)
  }
}

cat("\n===== 数据读取完成 =====\n")
cat("已知样本数:", nrow(filtered_data), "\n")
cat("共有数值指标数:", length(numeric_columns), "\n")

# ===================== 3. 两两秩和检验 + FC方向 =====================
results_df <- data.frame(
  Blood_Indicator_CN = character(),
  Snake_Type1_CN = character(),
  Snake_Type2_CN = character(),
  Sample_Size1 = integer(),
  Sample_Size2 = integer(),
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

comparison_order <- list(
  c("眼镜蛇", "烙铁头"),
  c("眼镜蛇", "五步蛇"),
  c("五步蛇", "烙铁头")
)

for (col in numeric_columns) {
  for (comp in comparison_order) {
    type1_cn <- comp[1]
    type2_cn <- comp[2]
    
    type1_en <- get_snake_en(type1_cn)
    type2_en <- get_snake_en(type2_cn)
    
    type1_data <- filtered_data[filtered_data$中毒蛇种 == type1_cn, ][[col]] %>% na.omit()
    type2_data <- filtered_data[filtered_data$中毒蛇种 == type2_cn, ][[col]] %>% na.omit()
    
    valid1 <- length(type1_data)
    valid2 <- length(type2_data)
    
    p_val <- NA
    sig_mark <- "NA"
    sig_desc <- "Test failed"
    conclusion <- paste(type1_en, "vs", type2_en, "- Test failed")
    test_status <- "Test failed"
    
    mean1 <- NA
    mean2 <- NA
    fc <- NA
    log2fc <- NA
    negp <- NA
    direction <- ""
    direction_label <- ""
    
    if (valid1 >= 3 && valid2 >= 3) {
      
      wilcox_result <- tryCatch({
        wilcox.test(type1_data, type2_data, exact = FALSE)
      }, error = function(e) {
        message(paste("Test Error:", col, "(", type1_en, "vs", type2_en, ")", e$message))
        return(NULL)
      })
      
      if (!is.null(wilcox_result)) {
        
        p_val <- wilcox_result$p.value
        
        mean1 <- mean(type1_data)
        mean2 <- mean(type2_data)
        
        if (!is.na(mean1) && mean1 != 0 && !is.na(mean2)) {
          
          fc <- mean2 / mean1
          log2fc <- log2(fc)
          
          if (fc > 1) {
            direction <- "up"
            direction_label <- paste0(type2_en, " > ", type1_en)
          } else if (fc < 1) {
            direction <- "down"
            direction_label <- paste0(type2_en, " < ", type1_en)
          } else {
            direction <- "equal"
            direction_label <- paste0(type2_en, " = ", type1_en)
          }
          
        } else {
          fc <- NA
          log2fc <- NA
          direction <- "equal"
          direction_label <- paste0("FC cannot be calculated (mean1=", round(mean1, 4), ")")
        }
        
        negp <- -log10(p_val)
        
        if (!is.na(p_val)) {
          if (p_val < 0.001) {
            sig_mark <- "***"
            sig_desc <- "p < 0.001 (Extremely significant)"
            conclusion <- paste(type1_en, "vs", type2_en, "- Extremely significant")
          } else if (p_val < 0.01) {
            sig_mark <- "**"
            sig_desc <- "p < 0.01 (Highly significant)"
            conclusion <- paste(type1_en, "vs", type2_en, "- Highly significant")
          } else if (p_val < 0.05) {
            sig_mark <- "*"
            sig_desc <- "p < 0.05 (Significant)"
            conclusion <- paste(type1_en, "vs", type2_en, "- Significant")
          } else {
            sig_mark <- "ns"
            sig_desc <- "p >= 0.05 (Not significant)"
            conclusion <- paste(type1_en, "vs", type2_en, "- No significant difference")
          }
          
          test_status <- "Test success"
        }
        
      } else {
        test_status <- "Test failed"
        sig_desc <- paste("Wilcoxon test failed:", col)
        conclusion <- paste(type1_en, "vs", type2_en, "- Test failed")
      }
      
    } else {
      test_status <- "Insufficient samples"
      sig_desc <- "Insufficient samples (<3)"
      conclusion <- paste(type1_en, "(", valid1, ")", "vs", type2_en, "(", valid2, ")", "- Insufficient samples")
    }
    
    results_df <- results_df %>% add_row(
      Blood_Indicator_CN = col,
      Snake_Type1_CN = type1_cn,
      Snake_Type2_CN = type2_cn,
      Sample_Size1 = valid1,
      Sample_Size2 = valid2,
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
csv_dir <- "/400T/guxiaoyang/Known_BloodTest_Wilcoxon"
if (!dir.exists(csv_dir)) dir.create(csv_dir, recursive = TRUE)

results_df <- results_df %>%
  mutate(
    Snake1_En = sapply(Snake_Type1_CN, get_snake_en),
    Snake2_En = sapply(Snake_Type2_CN, get_snake_en),
    Snake_Combination = mapply(standardize_combo, Snake1_En, Snake2_En),
    Blood_Indicator_Abbr = sapply(Blood_Indicator_CN, get_all_abbr)
  )

write.csv(
  results_df,
  file.path(csv_dir, "Known_Results.csv"),
  row.names = FALSE
)

success_results_all <- results_df %>% filter(Test_Status == "Test success")

if (nrow(success_results_all) > 0) {
  
  unique_combos <- unique(success_results_all$Snake_Combination)
  cat("\n✅ 实际存在的组合:", unique_combos, "\n")
  
  for (combo in unique_combos) {
    group_data <- success_results_all %>% filter(Snake_Combination == combo)
    file_name <- paste0(gsub(" vs ", "_vs_", combo), "_Results.csv")
    
    write.csv(
      group_data,
      file.path(csv_dir, file_name),
      row.names = FALSE
    )
    
    cat("✅ 分组CSV已导出:", file_name, "\n")
  }
}

cat("\n===== CSV导出完成 =====\n")

# ===================== 5. 火山图（三张图横排 + 图例横放正下方） =====================
plot_dir <- "/400T/guxiaoyang/Known_BloodTest_Volcano"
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
  
  target_combos <- c(
    "Naja atra vs Protobothrops mucrosquamatus",
    "Naja atra vs Deinagkistrodon acutus",
    "Deinagkistrodon acutus vs Protobothrops mucrosquamatus"
  )
  
  all_data <- success_results %>%
    filter(!is.infinite(log2FC), !is.na(neg_log10p), !is.na(log2FC))
  global_max_x <- ceiling(max(abs(all_data$log2FC), na.rm = TRUE) / 5) * 5
  global_max_y <- ceiling(max(all_data$neg_log10p, na.rm = TRUE))
  
  plot_list <- list()
  
  POINT_SIZE <- 1.6
  LABEL_SIZE <- 2.2
  TITLE_SIZE <- 8
  AXIS_TEXT_SIZE <- 7
  AXIS_TITLE_SIZE <- 8
  BORDER_WIDTH <- 0.4
  PLOT_MARGIN <- unit(c(0.15, 0.15, 0.15, 0.15), "cm")
  
  for (i in 1:length(target_combos)) {
    combo <- target_combos[i]
    plot_data <- success_results %>%
      filter(Snake_Combination == combo) %>%
      filter(!is.infinite(log2FC), !is.na(neg_log10p), !is.na(log2FC))
    
    if (nrow(plot_data) == 0) {
      p <- ggplot() + 
        geom_text(aes(x=0, y=0, label="No Valid Data"), size=LABEL_SIZE, color="gray50") +
        labs(title = combo) +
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
    
    parts <- strsplit(combo, " vs ")[[1]]
    type1_en <- parts[1]
    type2_en <- parts[2]
    
    plot_title <- bquote(italic(.(type1_en)) ~ plain("vs") ~ italic(.(type2_en)))
    
    p <- ggplot(
      plot_data,
      aes(
        x = log2FC,
        y = neg_log10p,
        color = Significance_Category,
        label = Blood_Indicator_Abbr
      )
    ) +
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
  
  # 横排图例（放在下方）
  legend_grob <- grobTree(
    textGrob("Significance", x = 0.40, y = 0.5, gp = gpar(fontsize = 7, fontface = "bold", family = plot_font)),
    pointsGrob(x = 0.452, y = 0.5, pch = 19, size = unit(1.5, "mm"), gp = gpar(col = "#F18867")),
    textGrob("p<0.01", x = 0.480, y = 0.5, gp = gpar(fontsize = 5.5, fontface = "bold", family = plot_font)),
    pointsGrob(x = 0.522, y = 0.5, pch = 19, size = unit(1.5, "mm"), gp = gpar(col = "#FDAE61")),
    textGrob("p<0.05", x = 0.550, y = 0.5, gp = gpar(fontsize = 5.5, fontface = "bold", family = plot_font)),
    pointsGrob(x = 0.594, y = 0.5, pch = 19, size = unit(1.5, "mm"), gp = gpar(col = "#4A90E2")),
    textGrob("p≥0.05", x = 0.616, y = 0.5, gp = gpar(fontsize = 5.5, fontface = "bold", family = plot_font))
  )
  
  # 服务器模式：跳过RStudio预览，直接导出PDF
  
  # 导出PDF
  A4_WIDTH_CM <- 21
  A4_HEIGHT_1_3_CM <- 29.7 / 3
  suppressWarnings({
    cairo_pdf(file.path(plot_dir, "Combined_Volcano_Final_Fixed.pdf"),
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
  
  # 单张图导出
  for (i in 1:length(target_combos)) {
    combo <- target_combos[i]
    file_name <- paste0(gsub(" vs ", "_vs_", combo), "_Volcano.pdf")
    
    suppressWarnings({
      cairo_pdf(file.path(plot_dir, file_name), width = 10.5/2.54, height = 14/2.54,
                family = plot_font)
      print(plot_list[[i]])
      dev.off()
    })
    cat("✅ 单张火山图已导出:", file_name, "\n")
  }
  
  cat("\n🎉 全部导出完成！\n")
  
} else {
  cat("\n❌ 无成功检验结果，无法生成火山图\n")
}

cat("\n===== 已知组全部分析完成 =====\n")















