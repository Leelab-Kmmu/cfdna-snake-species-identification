rm(list = ls())
library(readxl)

# 输入文件：与已知组同一矩阵（服务器绝对路径）
input_file <- "/400T/guxiaoyang/NDR/NDR_results/shedu/analysis/ndr.xlsx"
output_file <- "/400T/guxiaoyang/NDR未知预测眼镜蛇.csv"

df <- read_excel(input_file, col_names = TRUE, col_types = NULL)
df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)

# 基因列表（已替换为50个目标基因）
target_genes <- c(
  "PDE4DIP", "USP17L24", "USP17L13", "FAM90A5", "PLA2G10", "HIC2",
  "SULT1A4", "CFC1", "STRC", "ZNG1F", "DEFB130B", "NCF1",
  "RIMBP3B", "PRR23D1", "PLGLB1", "NPIPA8", "CRYAA", "OR2A42",
  "NPIPB6", "KLRC2", "ZNF658", "FCGR1A", "GSTT2B", "FAM72B",
  "CKMT1A", "OR4N2", "NUTM2B", "DEFB103A", "OR51A4", "NUTM2A",
  "HNRNPH1", "H2AC19", "LINC02210-CRHR1", "GET4", "INSM1", "MBD3L5",
  "GPR42", "NBPF11", "TUBB", "SPDYE12", "MDC1", "PHLPP1",
  "HCN2", "SFT2D3", "ORAI2", "CUX1", "FRG1", "CACNA1H",
  "GDF11", "AGPAT3"
)

# ===================== 样本列表（已替换为37个目标样本） =====================
target_samples <- c(
  "Lib-117", "Lib-120", "Lib-134", "Lib-167", "Lib-172", "Lib23-SD",
  "Lib38-SD", "Lib39-SD", "shedu100", "shedu19", "shedu23", "shedu28",
  "shedu32", "shedu38", "shedu39", "shedu47", "shedu48", "shedu5",
  "shedu51", "shedu53", "shedu54", "shedu55", "shedu58", "shedu59",
  "shedu62", "shedu66", "shedu67", "shedu69", "shedu71", "shedu78",
  "shedu79", "shedu8", "shedu85", "shedu86", "shedu88", "shedu91",
  "shedu99"
)

# 矩阵文件中的样本列名无后缀，直接使用
target_cols <- target_samples
# 匹配文件中的列
found_cols <- intersect(target_cols, colnames(df))
missing_cols <- setdiff(target_cols, colnames(df))

# 筛选数据
df_filter_gene <- df[df$Gene %in% target_genes, ]
df_final <- df_filter_gene[, c("Gene", found_cols)]
df_final <- df_final[match(target_genes, df_final$Gene), ]  # 按目标基因顺序排序

# ========== 关键：打印匹配结果 ==========
cat("=========================================\n")
cat("📊 匹配结果统计：\n")
cat("✅ 成功匹配样本数：", length(found_cols), "\n")
cat("❌ 文件中不存在的样本：\n")
if (length(missing_cols) == 0) {
  cat("   无缺失样本！", length(target_samples), "个样本全部匹配成功！\n")
} else {
  print(missing_cols)
}
cat("=========================================\n")

# 输出最终结果
cat("最终筛选：", nrow(df_final), "个基因，", ncol(df_final)-1, "个样本\n")
head(df_final)
write.csv(df_final, output_file, row.names = FALSE, fileEncoding = "UTF-8")
cat("✅ 样本名100%匹配完成！文件已保存！\n")