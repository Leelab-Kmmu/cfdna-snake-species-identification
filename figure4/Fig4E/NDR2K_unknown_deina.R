rm(list = ls())
library(readxl)

# ===================== 1. 输入文件（2K 矩阵，服务器绝对路径） =====================
input_file <- "/400T/guxiaoyang/NDR_2k/NDR_2k_results/shedu/ndr2k.xlsx"
output_file <- "/400T/guxiaoyang/NDR2K未知预测五步蛇基因.csv"

# ===================== 2. 读取数据（保留原始列名） =====================
df <- read_excel(input_file, col_names = TRUE, col_types = NULL)
df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)

# ===================== 基因列表（已替换） =====================
target_genes <- c(
  "USP17L24", "PDE4DIP", "USP17L13", "FAM90A5", "PLGLB1", "HIC2",
  "CRYAA", "NPIPB6", "SULT1A4", "STRC", "CKMT1A", "PLA2G10",
  "OR2A42", "NCF1", "PRR23D1", "NPIPA8", "CFC1", "GSTT2B",
  "FAM72B", "ZNG1F", "RIMBP3B", "DEFB130B", "FCGR1A", "KLRC2",
  "OR4N2", "ZNF658", "SPDYE12", "MBD3L5", "NUTM2B", "NUTM2A",
  "SAMD4B", "MDC1", "TUBB", "INSM1", "LINC02210-CRHR1", "OR4F4",
  "GET4", "H2AC19", "DEFB103A", "PRPSAP2", "GOLGA8J", "FAM90A26",
  "OR51A4", "NBPF11", "GPR89B", "CD8B", "TAF11L10", "KIFC2",
  "GNA13", "MEF2A"
)

# ===================== 4. 筛选基因 =====================
df_filter_gene <- df[df$Gene %in% target_genes, ]

# ===================== 5. 样本列表（33个病人级五步蛇样本） =====================
target_samples <- c(
  "Lib-100", "Lib-117", "Lib-119", "Lib-120", "Lib-164", "Lib2-SD",
  "Lib41-SD", "shedu100", "shedu103", "shedu104", "shedu15", "shedu2",
  "shedu33", "shedu41", "shedu42", "shedu45", "shedu47", "shedu49",
  "shedu50", "shedu51", "shedu56", "shedu6", "shedu60", "shedu63",
  "shedu64", "shedu72", "shedu74", "shedu86", "shedu90", "shedu91",
  "shedu92", "shedu95", "shedu98"
)

# ===================== 6. 筛选样本（矩阵列名无后缀） =====================
target_cols <- c("Gene", target_samples)
exist_cols <- intersect(target_cols, colnames(df_filter_gene))
missing_cols <- setdiff(target_cols, colnames(df_filter_gene))
df_final <- df_filter_gene[, exist_cols]

# ===================== 7. 按基因顺序排序 =====================
df_final <- df_final[match(target_genes, df_final$Gene), ]

# ===================== 8. 输出结果 =====================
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