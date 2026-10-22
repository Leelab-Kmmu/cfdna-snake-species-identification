rm(list = ls())
gc()

# 显式加载依赖（原代码隐含使用dplyr，避免报错）
library(dplyr)

# ===================== 1. 设置工作目录 =====================
setwd("/400T/guxiaoyang")

# ===================== 2. 核心映射表（已替换为标准完整拉丁学名） =====================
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

# ===================== 3. 文件路径（完全未修改，与本地文件名一致） =====================
# 已知金标准数据
known_files <- list(
  known_cobra   = "NDR眼镜蛇已知基因.csv",
  known_wubu    = "NDR五步蛇已知基因.csv",
  known_laotie  = "NDR烙铁头已知基因.csv"
)

# 未知待测数据（只保留眼镜蛇和五步蛇，烙铁头n=2弃用）
unknown_files <- list(
  unknown_cobra  = "NDR未知预测眼镜蛇.csv",
  unknown_wubu   = "NDR未知预测五步蛇基因.csv"
)

# NDR2K版本
known_files_2k <- list(
  known_cobra   = "NDR2K眼镜蛇已知基因.csv",
  known_wubu    = "NDR2K五步蛇已知基因.csv",
  known_laotie  = "NDR2K烙铁头已知基因.csv"
)

unknown_files_2k <- list(
  unknown_cobra  = "NDR2K未知预测眼镜蛇基因.csv",
  unknown_wubu   = "NDR2K未知预测五步蛇基因.csv"
)

# ===================== 4. 3组外部验证比较（label和name已替换为标准拉丁学名） =====================
# 热图逻辑：Type1=未知组（前组），Type2=已知组（后组）
# FC = Type2 / Type1 = 已知组 / 未知组
validation_pairs <- list(
  # NDR
  list(unknown = "unknown_cobra", known = "known_wubu", 
       unk_type = "眼镜蛇", kn_type = "五步蛇",
       label = "Pred.Naja atra vs Deinagkistrodon acutus", 
       name = "NDR未知_Naja.atra_vs_已知_Deinagkistrodon.acutus"),
  list(unknown = "unknown_cobra", known = "known_laotie", 
       unk_type = "眼镜蛇", kn_type = "烙铁头",
       label = "Pred.Naja atra vs Protobothrops mucrosquamatus", 
       name = "NDR未知_Naja.atra_vs_已知_Protobothrops.mucrosquamatus"),
  list(unknown = "unknown_wubu", known = "known_laotie", 
       unk_type = "五步蛇", kn_type = "烙铁头",
       label = "Pred.Deinagkistrodon acutus vs Protobothrops mucrosquamatus", 
       name = "NDR未知_Deinagkistrodon.acutus_vs_已知_Protobothrops.mucrosquamatus"),
  # NDR2K
  list(unknown = "unknown_cobra", known = "known_wubu", 
       unk_type = "眼镜蛇", kn_type = "五步蛇",
       label = "Pred.Naja atra vs Deinagkistrodon acutus", 
       name = "NDR2K未知_Naja.atra_vs_已知_Deinagkistrodon.acutus"),
  list(unknown = "unknown_cobra", known = "known_laotie", 
       unk_type = "眼镜蛇", kn_type = "烙铁头",
       label = "Pred.Naja atra vs Protobothrops mucrosquamatus", 
       name = "NDR2K未知_Naja.atra_vs_已知_Protobothrops.mucrosquamatus"),
  list(unknown = "unknown_wubu", known = "known_laotie", 
       unk_type = "五步蛇", kn_type = "烙铁头",
       label = "Pred.Deinagkistrodon acutus vs Protobothrops mucrosquamatus", 
       name = "NDR2K未知_Deinagkistrodon.acutus_vs_已知_Protobothrops.mucrosquamatus")
)

# ===================== 5. 读取数据（完全未修改） =====================
read_gene_data <- function(file_list) {
  data <- list()
  for (name in names(file_list)) {
    df <- read.csv(file_list[[name]], check.names = FALSE, stringsAsFactors = FALSE)
    rownames(df) <- df$Gene
    data[[name]] <- df
  }
  return(data)
}

data_ndr <- read_gene_data(c(known_files, unknown_files))
data_ndr2k <- read_gene_data(c(known_files_2k, unknown_files_2k))

# ===================== 6. 初始化结果表（结构完全未修改） =====================
results_df <- data.frame(
  Gene = character(),
  Unknown_Type = character(),    # 原 Unknown_Type_CN，已改为拉丁学名
  Known_Type = character(),      # 原 Known_Type_CN，已改为拉丁学名
  Sample_Size_Unknown = integer(),
  Sample_Size_Known = integer(),
  Mean_Type1 = numeric(),           # Type1均值（未知组）
  Mean_Type2 = numeric(),           # Type2均值（已知组）
  Fold_Change = numeric(),          # FC = Type2 / Type1 = 已知 / 未知
  log2FC = numeric(),
  Direction = character(),            # "↑"=Type2>Type1(已知>未知), "↓"=Type2<Type1(已知<未知)
  Direction_Label = character(),
  RankSumTest_pValue = numeric(),
  Significance_Mark = character(),
  Significance_Level = character(),
  Snake_Combination = character(),  # 如 "Pred.Naja atra vs Deinagkistrodon acutus"
  Comparison_Name = character(),
  Conclusion = character(),
  Test_Status = character(),
  stringsAsFactors = FALSE
)

# ===================== 7. 外部验证：未知 vs 已知 秩和检验 + FC方向 =====================
# 参考热图第4节逻辑
process_validation <- function(vp, data_list, prefix) {
  group_unknown <- data_list[[vp$unknown]]
  group_known <- data_list[[vp$known]]
  
  # 统一转换为标准拉丁学名
  sp_unk <- get_snake_en(vp$unk_type)
  sp_kn <- get_snake_en(vp$kn_type)
  
  common_genes <- intersect(rownames(group_unknown), rownames(group_known))
  if (length(common_genes) == 0) return(NULL)
  
  cat("\n正在处理:", vp$name, "| 共有基因:", length(common_genes), "个\n")
  
  for (g in common_genes) {
    unk_data <- as.numeric(group_unknown[g, colnames(group_unknown) != "Gene"])
    kn_data <- as.numeric(group_known[g, colnames(group_known) != "Gene"])
    
    n_unk <- sum(!is.na(unk_data))
    n_kn <- sum(!is.na(kn_data))
    
    # 初始化（参考热图修改1-2）
    mean1 <- NA
    mean2 <- NA
    fc <- NA
    log2fc <- NA
    direction <- ""
    direction_label <- ""
    p_val <- NA
    sig_mark <- "NA"
    sig_desc <- "Test failed"
    conclusion <- paste(vp$label, "- Test failed")
    test_status <- "Test failed"
    
    # 样本量检查：未知组>=3，已知组>=3（参考热图逻辑）
    if (n_unk >= 3 && n_kn >= 3) {
      tryCatch({
        wilcox_result <- wilcox.test(unk_data, kn_data, exact = FALSE)
        p_val <- wilcox_result$p.value
        
        # 【核心】FC = Type2 / Type1 = 已知组 / 未知组（参考热图修改3）
        mean1 <- mean(unk_data, na.rm = TRUE)   # Type1 = 未知组（分母）
        mean2 <- mean(kn_data, na.rm = TRUE)    # Type2 = 已知组（分子）
        
        if (!is.na(mean1) && mean1 != 0 && !is.na(mean2)) {
          fc <- mean2 / mean1
          log2fc <- log2(fc)
          
          if (fc > 1) {
            direction <- "↑"
            direction_label <- paste0("Known(", sp_kn, ") > Unknown(", sp_unk, ")")
          } else if (fc < 1) {
            direction <- "↓"
            direction_label <- paste0("Known(", sp_kn, ") < Unknown(", sp_unk, ")")
          } else {
            direction <- "="
            direction_label <- paste0("Known(", sp_kn, ") = Unknown(", sp_unk, ")")
          }
        } else {
          direction <- "="
          direction_label <- "FC cannot be calculated"
        }
        
        # 显著性判断（参考热图）
        if (!is.na(p_val)) {
          if (p_val < 0.001) {
            sig_mark <- "***"
            sig_desc <- "p < 0.001 (Extremely significant)"
            conclusion <- paste(vp$label, "- Extremely significant difference")
          } else if (p_val < 0.01) {
            sig_mark <- "**"
            sig_desc <- "p < 0.01 (Highly significant)"
            conclusion <- paste(vp$label, "- Highly significant difference")
          } else if (p_val < 0.05) {
            sig_mark <- "*"
            sig_desc <- "p < 0.05 (Significant)"
            conclusion <- paste(vp$label, "- Significant difference")
          } else {
            sig_mark <- "ns"
            sig_desc <- "p >= 0.05 (Not significant)"
            conclusion <- paste(vp$label, "- No significant difference")
          }
          test_status <- "Test success"
        }
      }, error = function(e) {
        cat("\nGene:", g, "(", vp$label, ") Test Error:", e$message, "\n")
      })
    } else {
      test_status <- "Insufficient samples"
      sig_desc <- paste0("Insufficient samples (Unknown:", n_unk, ", Known:", n_kn, ")")
      conclusion <- paste(vp$label, "- Insufficient samples")
    }
    
    # 写入结果（所有蛇种名已替换为拉丁学名）
    results_df <<- results_df %>% add_row(
      Gene = g,
      Unknown_Type = sp_unk,
      Known_Type = sp_kn,
      Sample_Size_Unknown = n_unk,
      Sample_Size_Known = n_kn,
      Mean_Type1 = round(mean1, 4),
      Mean_Type2 = round(mean2, 4),
      Fold_Change = round(fc, 4),
      log2FC = round(log2fc, 4),
      Direction = direction,
      Direction_Label = direction_label,
      RankSumTest_pValue = round(p_val, 6),
      Significance_Mark = sig_mark,
      Significance_Level = sig_desc,
      Snake_Combination = vp$label,
      Comparison_Name = vp$name,
      Conclusion = conclusion,
      Test_Status = test_status
    )
  }
}

# 处理NDR
cat("\n========== 处理NDR数据 ==========\n")
for (vp in validation_pairs[1:3]) {
  process_validation(vp, data_ndr, "NDR")
}

# 处理NDR2K
cat("\n========== 处理NDR2K数据 ==========\n")
for (vp in validation_pairs[4:6]) {
  process_validation(vp, data_ndr2k, "NDR2K")
}

# ===================== 8. 导出完整结果CSV =====================
success_results <- results_df %>% filter(Test_Status == "Test success")

cat("\n===== 检验完成 =====\n")
cat("总检验数:", nrow(results_df), "| 成功数:", nrow(success_results), "\n")

# 保存全部结果
write.csv(results_df, "/400T/guxiaoyang/基因秩和检验_未知验证全部结果.csv", row.names = FALSE)
cat("\n✅ 全部结果已保存: 基因秩和检验_未知验证全部结果.csv\n")

# ===================== 9. 按分组导出 =====================
for (vp in validation_pairs) {
  pair_results <- results_df %>% 
    filter(Comparison_Name == vp$name, Test_Status == "Test success")
  
  if (nrow(pair_results) == 0) next
  
  # 全部基因
  write.csv(pair_results, 
            paste0("/400T/guxiaoyang/基因秩和检验_", vp$name, "_全部基因.csv"), 
            row.names = FALSE)
  
  # 显著基因（P<0.05，无FDR校正，参考热图）
  sig_genes <- pair_results %>% filter(RankSumTest_pValue < 0.05)
  if (nrow(sig_genes) > 0) {
    sig_genes <- sig_genes[order(sig_genes$RankSumTest_pValue), ]
    
    # 组合标记：显著性+方向（参考热图修改5 Sig_Direction_Mark）
    sig_genes$Sig_Direction_Mark <- paste0(sig_genes$Significance_Mark, sig_genes$Direction)
    
    write.csv(sig_genes, 
              paste0("/400T/guxiaoyang/显著基因_", vp$name, "_P0.05.csv"), 
              row.names = FALSE)
    
    cat("\n📊", vp$name, "| 显著基因:", nrow(sig_genes), "个\n")
    cat("⭐ Top 5 显著基因（含方向标记）:\n")
    print(head(sig_genes[, c("Gene", "log2FC", "Direction", "Sig_Direction_Mark", "RankSumTest_pValue")], 5), row.names = FALSE)
  } else {
    cat("\n⚠️", vp$name, "| 无显著差异基因\n")
  }
}

# ===================== 10. 汇总所有分组显著基因 =====================
all_sig_genes <- results_df %>%
  filter(Test_Status == "Test success", RankSumTest_pValue < 0.05) %>%
  arrange(Comparison_Name, RankSumTest_pValue) %>%
  mutate(Sig_Direction_Mark = paste0(Significance_Mark, Direction))

write.csv(all_sig_genes, "/400T/guxiaoyang/未知显著性结果.csv", row.names = FALSE)
cat("\n✅ 所有分组显著基因汇总已保存: 未知显著性结果.csv")
cat("\n   共", nrow(all_sig_genes), "个显著基因（P<0.05）\n")

# ===================== 11. 汇总统计表（含基因名） =====================
# 长格式：每行一个显著基因
sig_genes_long <- results_df %>%
  filter(Test_Status == "Test success", RankSumTest_pValue < 0.05) %>%
  select(Gene, Comparison_Name, Snake_Combination, Unknown_Type, Known_Type,
         log2FC, Direction, RankSumTest_pValue, Significance_Mark, Significance_Level) %>%
  arrange(Comparison_Name, RankSumTest_pValue)

write.csv(sig_genes_long, "/400T/guxiaoyang/显著基因_未知验证_全部汇总_长格式.csv", row.names = FALSE)

# 宽格式：每个比较组的Top基因
summary_with_genes <- results_df %>%
  filter(Test_Status == "Test success", RankSumTest_pValue < 0.05) %>%
  group_by(Comparison_Name, Snake_Combination) %>%
  summarise(
    总基因数 = n(),
    显著基因数 = n(),
    方向_已知高 = sum(Direction == "↑", na.rm = TRUE),  # 已知组 > 未知组
    方向_已知低 = sum(Direction == "↓", na.rm = TRUE),  # 已知组 < 未知组
    显著基因列表 = paste(Gene, collapse = ", "),
    Top5基因 = paste(head(Gene[order(RankSumTest_pValue)], 5), collapse = ", "),
    Top5_P值 = paste(head(round(RankSumTest_pValue[order(RankSumTest_pValue)], 6), 5), collapse = ", "),
    .groups = "drop"
  )

write.csv(summary_with_genes, "/400T/guxiaoyang/基因检验_未知验证汇总_含基因名.csv", row.names = FALSE)

cat("\n\n📊 ==================== 6组未知验证基因检验汇总（含基因名） ====================\n")
print(summary_with_genes[, c("Comparison_Name", "显著基因数", "方向_已知高", "方向_已知低", "Top5基因")], 
      row.names = FALSE, n = Inf, width = Inf)
cat("======================================================\n")

cat("\n🎉 全部完成！结果文件列表:\n")
cat("1. 基因秩和检验_未知验证全部结果.csv\n")
cat("2. 基因秩和检验_XXX_全部基因.csv（6组，标准拉丁学名文件名）\n")
cat("3. 显著基因_XXX_P0.05.csv（6组，标准拉丁学名文件名）\n")
cat("4. 未知显著性结果.csv（★ 所有分组显著基因汇总）\n")
cat("5. 显著基因_未知验证_全部汇总_长格式.csv\n")
cat("6. 基因检验_未知验证汇总_含基因名.csv\n")











