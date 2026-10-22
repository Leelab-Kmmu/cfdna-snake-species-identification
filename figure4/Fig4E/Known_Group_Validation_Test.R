rm(list = ls())
gc()

# 显式加载依赖（原代码隐含使用dplyr，避免报错）
library(dplyr)

# ===================== 1. 设置工作目录 =====================
setwd("/400T/guxiaoyang")

# ===================== 2. 核心映射表（已替换为你提供的正确完整拉丁学名） =====================
snake_type_map <- list(
  "眼镜蛇" = "Naja atra",
  "五步蛇" = "Deinagkistrodon acutus",
  "烙铁头" = "Protobothrops mucrosquamatus",
  "银环蛇" = "Bungarus multicinctus",
  "竹叶青" = "Trimeresurus stejnegeri"
)

get_snake_en <- function(chinese_snake) {
  snake_en <- snake_type_map[[chinese_snake]]
  if (!is.null(snake_en)) return(snake_en)
  return(chinese_snake)
}

# ===================== 3. 文件路径列表（完全未修改，与本地文件名一致） =====================
file_list <- list(
  # NDR已知
  ndr_known_cobra     = "NDR眼镜蛇已知基因.csv",
  ndr_known_wubu      = "NDR五步蛇已知基因.csv",
  ndr_known_laotie    = "NDR烙铁头已知基因.csv",
  # NDR2K已知
  ndr2k_known_cobra   = "NDR2K眼镜蛇已知基因.csv",
  ndr2k_known_wubu    = "NDR2K五步蛇已知基因.csv",
  ndr2k_known_laotie  = "NDR2K烙铁头已知基因.csv"
)

# ===================== 4. 6组已知组比较（label和name已替换为正确拉丁学名） =====================
compare_pairs <- list(
  # NDR已知
  list(A = "ndr_known_cobra",  B = "ndr_known_wubu",   
       A_snake = "眼镜蛇", B_snake = "五步蛇",   
       label = "Naja atra vs Deinagkistrodon acutus", 
       name = "NDR已知_Naja.atra_vs_Deinagkistrodon.acutus"),
  list(A = "ndr_known_cobra",  B = "ndr_known_laotie", 
       A_snake = "眼镜蛇", B_snake = "烙铁头",   
       label = "Naja atra vs Protobothrops mucrosquamatus", 
       name = "NDR已知_Naja.atra_vs_Protobothrops.mucrosquamatus"),
  list(A = "ndr_known_wubu",   B = "ndr_known_laotie", 
       A_snake = "五步蛇", B_snake = "烙铁头",   
       label = "Deinagkistrodon acutus vs Protobothrops mucrosquamatus", 
       name = "NDR已知_Deinagkistrodon.acutus_vs_Protobothrops.mucrosquamatus"),
  # NDR2K已知
  list(A = "ndr2k_known_cobra", B = "ndr2k_known_wubu",   
       A_snake = "眼镜蛇", B_snake = "五步蛇",   
       label = "Naja atra vs Deinagkistrodon acutus", 
       name = "NDR2K已知_Naja.atra_vs_Deinagkistrodon.acutus"),
  list(A = "ndr2k_known_cobra", B = "ndr2k_known_laotie", 
       A_snake = "眼镜蛇", B_snake = "烙铁头",   
       label = "Naja atra vs Protobothrops mucrosquamatus", 
       name = "NDR2K已知_Naja.atra_vs_Protobothrops.mucrosquamatus"),
  list(A = "ndr2k_known_wubu",  B = "ndr2k_known_laotie", 
       A_snake = "五步蛇", B_snake = "烙铁头",   
       label = "Deinagkistrodon acutus vs Protobothrops mucrosquamatus", 
       name = "NDR2K已知_Deinagkistrodon.acutus_vs_Protobothrops.mucrosquamatus")
)

# ===================== 5. 读取数据（完全未修改） =====================
data <- list()
for (name in names(file_list)) {
  df <- read.csv(file_list[[name]], check.names = FALSE, stringsAsFactors = FALSE)
  rownames(df) <- df$Gene
  data[[name]] <- df
}

# ===================== 6. 初始化结果表（结构完全未修改） =====================
results_df <- data.frame(
  Gene = character(),
  Snake_Type1 = character(),
  Snake_Type2 = character(),
  Snake_Combination = character(),
  Comparison_Name = character(),
  Sample_Size1 = integer(),
  Sample_Size2 = integer(),
  Mean_Type1 = numeric(),
  Mean_Type2 = numeric(),
  Fold_Change = numeric(),
  log2FC = numeric(),
  Direction = character(),
  Direction_Label = character(),
  RankSumTest_pValue = numeric(),
  Significance_Mark = character(),
  Significance_Level = character(),
  Conclusion = character(),
  Test_Status = character(),
  stringsAsFactors = FALSE
)

# ===================== 7. 两两秩和检验 + FC方向计算（所有输出蛇种名已替换） =====================
for (i in 1:length(compare_pairs)) {
  cp <- compare_pairs[[i]]
  groupA <- data[[cp$A]]
  groupB <- data[[cp$B]]
  
  # 统一转换为正确拉丁学名（仅在此处转换一次，后续全部使用）
  sp1 <- get_snake_en(cp$A_snake)
  sp2 <- get_snake_en(cp$B_snake)
  
  common_genes <- intersect(rownames(groupA), rownames(groupB))
  if (length(common_genes) == 0) {
    cat("\n⚠️", cp$name, "| 无共有基因，跳过\n")
    next
  }
  
  cat("\n正在处理:", cp$name, "| 共有基因:", length(common_genes), "个\n")
  
  for (g in common_genes) {
    type1_data <- as.numeric(groupA[g, colnames(groupA) != "Gene"])
    type2_data <- as.numeric(groupB[g, colnames(groupB) != "Gene"])
    
    n1 <- sum(!is.na(type1_data))
    n2 <- sum(!is.na(type2_data))
    
    mean1 <- NA
    mean2 <- NA
    fc <- NA
    log2fc <- NA
    direction <- ""
    direction_label <- ""
    p_val <- NA
    sig_mark <- "NA"
    sig_desc <- "Test failed"
    conclusion <- paste(cp$label, "- Test failed")
    test_status <- "Test failed"
    
    if (n1 >= 3 && n2 >= 3) {
      tryCatch({
        wilcox_result <- wilcox.test(type1_data, type2_data, exact = FALSE)
        p_val <- wilcox_result$p.value
        
        mean1 <- mean(type1_data, na.rm = TRUE)
        mean2 <- mean(type2_data, na.rm = TRUE)
        
        if (!is.na(mean1) && mean1 != 0 && !is.na(mean2)) {
          fc <- mean2 / mean1
          log2fc <- log2(fc)
          
          if (fc > 1) {
            direction <- "↑"
            direction_label <- paste0("Type2 > Type1 (", sp2, " > ", sp1, ")")
          } else if (fc < 1) {
            direction <- "↓"
            direction_label <- paste0("Type2 < Type1 (", sp2, " < ", sp1, ")")
          } else {
            direction <- "="
            direction_label <- paste0("Type2 = Type1 (", sp2, " = ", sp1, ")")
          }
        } else {
          direction <- "="
          direction_label <- "FC cannot be calculated"
        }
        
        if (!is.na(p_val)) {
          if (p_val < 0.001) {
            sig_mark <- "***"
            sig_desc <- "p < 0.001 (Extremely significant)"
            conclusion <- paste(cp$label, "- Extremely significant difference")
          } else if (p_val < 0.01) {
            sig_mark <- "**"
            sig_desc <- "p < 0.01 (Highly significant)"
            conclusion <- paste(cp$label, "- Highly significant difference")
          } else if (p_val < 0.05) {
            sig_mark <- "*"
            sig_desc <- "p < 0.05 (Significant)"
            conclusion <- paste(cp$label, "- Significant difference")
          } else {
            sig_mark <- "ns"
            sig_desc <- "p >= 0.05 (Not significant)"
            conclusion <- paste(cp$label, "- No significant difference")
          }
          test_status <- "Test success"
        }
      }, error = function(e) {
        cat("\nGene:", g, "(", cp$label, ") Test Error:", e$message, "\n")
      })
    } else {
      test_status <- "Insufficient samples"
      sig_desc <- paste0("Insufficient samples (", sp1, ":", n1, ", ", sp2, ":", n2, ")")
      conclusion <- paste(cp$label, "- Insufficient samples")
    }
    
    results_df <- results_df %>% add_row(
      Gene = g,
      Snake_Type1 = sp1,
      Snake_Type2 = sp2,
      Snake_Combination = cp$label,
      Comparison_Name = cp$name,
      Sample_Size1 = n1,
      Sample_Size2 = n2,
      Mean_Type1 = round(mean1, 4),
      Mean_Type2 = round(mean2, 4),
      Fold_Change = round(fc, 4),
      log2FC = round(log2fc, 4),
      Direction = direction,
      Direction_Label = direction_label,
      RankSumTest_pValue = round(p_val, 6),
      Significance_Mark = sig_mark,
      Significance_Level = sig_desc,
      Conclusion = conclusion,
      Test_Status = test_status
    )
  }
}

# ===================== 8. 导出完整结果CSV（已恢复原文件名） =====================
success_results <- results_df %>% filter(Test_Status == "Test success")

cat("\n===== 检验完成 =====\n")
cat("总检验数:", nrow(results_df), "| 成功数:", nrow(success_results), "\n")

# 保存全部结果
write.csv(results_df, "/400T/guxiaoyang/基因秩和检验_已知组全部结果.csv", row.names = FALSE)
cat("\n✅ 全部结果已保存: 基因秩和检验_已知组全部结果.csv\n")

# ===================== 9. 按分组导出 =====================
for (cp in compare_pairs) {
  pair_results <- results_df %>% 
    filter(Comparison_Name == cp$name, Test_Status == "Test success")
  
  if (nrow(pair_results) == 0) next
  
  # 全部基因
  write.csv(pair_results, 
            paste0("/400T/guxiaoyang/基因秩和检验_", cp$name, "_全部基因.csv"), 
            row.names = FALSE)
  
  # 显著基因
  sig_genes <- pair_results %>% filter(RankSumTest_pValue < 0.05)
  if (nrow(sig_genes) > 0) {
    sig_genes <- sig_genes[order(sig_genes$RankSumTest_pValue), ]
    sig_genes$Sig_Direction_Mark <- paste0(sig_genes$Significance_Mark, sig_genes$Direction)
    
    write.csv(sig_genes, 
              paste0("/400T/guxiaoyang/显著基因_", cp$name, "_P0.05.csv"), 
              row.names = FALSE)
    
    cat("\n📊", cp$name, "| 显著基因:", nrow(sig_genes), "个\n")
    cat("⭐ Top 5 显著基因（含方向标记）:\n")
    print(head(sig_genes[, c("Gene", "log2FC", "Direction", "Sig_Direction_Mark", "RankSumTest_pValue")], 5), row.names = FALSE)
  } else {
    cat("\n⚠️", cp$name, "| 无显著差异基因\n")
  }
}

# ===================== 10. 汇总所有分组显著基因（已恢复原文件名） =====================
all_sig_genes <- results_df %>%
  filter(Test_Status == "Test success", RankSumTest_pValue < 0.05) %>%
  arrange(Comparison_Name, RankSumTest_pValue) %>%
  mutate(Sig_Direction_Mark = paste0(Significance_Mark, Direction))

write.csv(all_sig_genes, "/400T/guxiaoyang/已知显著性结果.csv", row.names = FALSE)
cat("
✅ 所有分组显著基因汇总已保存: 已知显著性结果.csv")
cat("
   共", nrow(all_sig_genes), "个显著基因（P<0.05）
")

# ===================== 11. 汇总统计表（已恢复原文件名） =====================
summary_table <- results_df %>%
  filter(Test_Status == "Test success") %>%
  group_by(Comparison_Name, Snake_Combination) %>%
  summarise(
    总基因数 = n(),
    显著基因数_P0.05 = sum(RankSumTest_pValue < 0.05, na.rm = TRUE),
    方向_上调 = sum(Direction == "↑", na.rm = TRUE),
    方向_下调 = sum(Direction == "↓", na.rm = TRUE),
    .groups = "drop"
  )

write.csv(summary_table, "/400T/guxiaoyang/基因检验_已知组汇总.csv", row.names = FALSE)

cat("\n\n📊 ==================== 6组已知组基因检验汇总 ====================\n")
print(summary_table, row.names = FALSE, n = Inf)
cat("======================================================\n")

cat("\n🎉 全部完成！结果文件列表:\n")
cat("1. 基因秩和检验_已知组全部结果.csv\n")
cat("2. 基因秩和检验_XXX_全部基因.csv（6组，标准拉丁学名文件名）\n")
cat("3. 显著基因_XXX_P0.05.csv（6组，标准拉丁学名文件名）\n")
cat("4. 已知显著性结果.csv\n")
cat("5. 基因检验_已知组汇总.csv\n")