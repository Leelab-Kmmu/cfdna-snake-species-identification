rm(list = ls())
library(readxl)

# ===================== 1. 输入文件（2K 矩阵，服务器绝对路径） =====================
input_file <- "/400T/guxiaoyang/NDR_2k/NDR_2k_results/shedu/ndr2k.xlsx"
output_file <- "/400T/guxiaoyang/NDR2K烙铁头已知基因.csv"

# ===================== 2. 读取数据（保留原始列名） =====================
df <- read_excel(input_file, col_names = TRUE, col_types = NULL)
df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)

# ===================== 基因列表（已替换） =====================
target_genes <- c(
  "USP17L24", "FAM90A5", "HIC2", "PDE4DIP", "STRC", "DEFB130B",
  "USP17L13", "CRYAA", "OR2A42", "CFC1", "NPIPB6", "GSTT2B",
  "NPIPA8", "PLGLB1", "OR4N2", "ZNG1F", "SULT1A4", "ZNF658",
  "PLA2G10", "NCF1", "PRR23D1", "FAM72B", "FCGR1A", "CKMT1A",
  "KLRC2", "NUTM2B", "TUBB", "LINC02210-CRHR1", "TAF11L10", "MDC1",
  "GPR42", "H2AC19", "RIMBP3B", "DEFB103A", "OR4F4", "NUTM2A",
  "SPDYE12", "MBD3L5", "MOSPD3", "GNA13", "ORAI2", "FRAT2",
  "SYCE2", "EPS15", "ALYREF", "INSM1", "HMGN2", "EEFSEC",
  "AGPAT3", "SKI"
)

# ===================== 4. 筛选出目标基因对应的行 =====================
df_filter_gene <- df[df$Gene %in% target_genes, ]

# ===================== 5. 目标样本（12个烙铁头样本） =====================
target_samples <- c(
  "Lib-162", "Lib-173", "Lib-174",
  "shedu14", "shedu20", "shedu21", "shedu24", "shedu27", "shedu68",
  "shedu76", "shedu89", "shedu96"
)

# ===================== 6. 筛选（矩阵列名无后缀） =====================
target_cols <- c("Gene", target_samples)
exist_cols <- intersect(target_cols, colnames(df_filter_gene))
missing_cols <- setdiff(target_cols, colnames(df_filter_gene))
df_final <- df_filter_gene[, exist_cols]

# ===================== 7. 按基因顺序重排 =====================
df_final <- df_final[match(target_genes, df_final$Gene), ]

# ===================== 8. 结果统计 =====================
cat("=========================================\n")
cat("成功匹配样本数：", length(exist_cols) - 1, " / ", length(target_samples), "\n")
if (length(missing_cols) > 0) {
  cat("缺失样本列：\n")
  print(missing_cols)
}
cat("=========================================\n")
cat("筛选完成 ✔️ 共筛选到", nrow(df_final), "个目标基因，", ncol(df_final)-1, "个目标样本列\n")
head(df_final)

# ===================== 9. 保存结果 =====================
write.csv(df_final, output_file, row.names = FALSE, fileEncoding = "UTF-8")
cat("结果文件已保存至：", output_file, "\n")