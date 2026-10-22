rm(list = ls())
library(readxl)

# ===================== 1. 输入文件（2K 矩阵，服务器绝对路径） =====================
input_file <- "/400T/guxiaoyang/NDR_2k/NDR_2k_results/shedu/ndr2k.xlsx"
output_file <- "/400T/guxiaoyang/NDR2K五步蛇已知基因.csv"

# ===================== 2. 读取数据（保留原始列名） =====================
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

# ===================== 4. 筛选出目标基因对应的行 =====================
df_filter_gene <- df[df$Gene %in% target_genes, ]

# ===================== 5. 目标样本（27个五步蛇样本） =====================
target_samples <- c(
  "Lib-133", "Lib-135", "Lib-136", "Lib-168", "Lib-175", "Lib26-SD", "Lib36-SD",
  "shedu10", "shedu101", "shedu105", "shedu11", "shedu12", "shedu16", "shedu22",
  "shedu25", "shedu26", "shedu30", "shedu36", "shedu43", "shedu57", "shedu77",
  "shedu81", "shedu82", "shedu83", "shedu84", "shedu93", "shedu97"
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