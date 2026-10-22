rm(list = ls())
library(readxl)

# 输入文件：与已知组同一矩阵（服务器绝对路径）
input_file <- "/400T/guxiaoyang/NDR/NDR_results/shedu/analysis/ndr.xlsx"
output_file <- "/400T/guxiaoyang/NDR未知预测五步蛇基因.csv"

df <- read_excel(input_file, col_names = TRUE, col_types = NULL)
df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)

# ===================== 基因列表（已替换） =====================
target_genes <- c(
  "USP17L24", "PDE4DIP", "USP17L13", "FAM90A5", "HIC2", "PLGLB1",
  "CRYAA", "NPIPB6", "SULT1A4", "PLA2G10", "NPIPA8", "STRC",
  "PRR23D1", "NCF1", "FCGR1A", "FAM72B", "GSTT2B", "CFC1",
  "ZNG1F", "OR2A42", "CKMT1A", "DEFB130B", "RIMBP3B", "KLRC2",
  "OR4N2", "ZNF658", "MBD3L5", "SPDYE12", "NUTM2B", "DEFB103A",
  "NBPF11", "LINC02210-CRHR1", "GPR42", "SAMD4B", "NUTM2A", "INSM1",
  "CDC42EP2", "KIFC2", "OR4F4", "HBM", "TUBB", "OR51A4",
  "MDC1", "CLPTM1", "H2AC19", "MEF2A", "EPS15", "PHF13",
  "HINT2", "GPR89A"
)

# ===================== 样本（已替换为28个五步蛇样本） =====================
target_samples <- c(
  "Lib-100", "Lib-119", "Lib-164", "Lib2-SD", "Lib32-SD", "Lib41-SD",
  "Lib5-SD", "shedu103", "shedu104", "shedu15", "shedu2", "shedu33",
  "shedu41", "shedu42", "shedu44", "shedu45", "shedu49", "shedu50",
  "shedu56", "shedu60", "shedu63", "shedu64", "shedu72", "shedu74",
  "shedu90", "shedu92", "shedu95", "shedu98"
)

# ===================== 筛选 =====================
target_cols <- c("Gene", target_samples)
df_filter_gene <- df[df$Gene %in% target_genes, ]
exist_cols <- intersect(target_cols, colnames(df_filter_gene))
missing_cols <- setdiff(target_cols, colnames(df_filter_gene))
df_final <- df_filter_gene[, exist_cols]
df_final <- df_final[match(target_genes, df_final$Gene), ]

# ===================== 输出 =====================
cat("=========================================\n")
cat("成功匹配样本数：", length(exist_cols) - 1, " / ", length(target_samples), "\n")
if (length(missing_cols) > 0) {
  cat("缺失样本列：\n")
  print(missing_cols)
}
cat("=========================================\n")
cat("筛选完成 ✔ 基因：", nrow(df_final), " 个 | 样本：", ncol(df_final)-1, " 个\n")
head(df_final)

write.csv(df_final, output_file, row.names = FALSE, fileEncoding = "UTF-8")
cat("✅ 文件已保存：", output_file, "\n")