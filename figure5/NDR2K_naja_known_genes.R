rm(list = ls())
library(readxl)

# ===================== 1. 输入文件（服务器绝对路径） =====================
input_file <- "/400T/guxiaoyang/NDR_2k/NDR_2k_results/shedu/ndr2k.xlsx"
output_file <- "/400T/guxiaoyang/NDR2K眼镜蛇已知基因.csv"

# ===================== 2. 读取数据（保留原始列名） =====================
df <- read_excel(input_file, col_names = TRUE, col_types = NULL)
df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)

# ===================== 基因列表（50个目标基因） =====================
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

# ===================== 4. 筛选出这50个基因的行 =====================
df_filter_gene <- df[df$Gene %in% target_genes, ]

# ===================== 5. 目标样本列 =====================
target_samples <- c(
  "Lib-099", "Lib-111", "Lib-116", "Lib-118",
  "Lib-161", "Lib-163", "Lib-169", "Lib-170", "Lib-171", "Lib1-SD", "Lib3-SD",
  "Lib31-SD", "Lib34-SD", "Lib4-SD", "Lib40-SD", "shedu1", "shedu13", "shedu17",
  "shedu18", "shedu29", "shedu3", "shedu31", "shedu34", "shedu4", "shedu40",
  "shedu46", "shedu52", "shedu6", "shedu61", "shedu65", "shedu7", "shedu70",
  "shedu73", "shedu75", "shedu80", "shedu87", "shedu9"
)

# 矩阵文件中的样本列名无后缀，直接使用
target_cols <- c("Gene", target_samples)

# ===================== 6. 安全筛选列 =====================
exist_cols <- intersect(target_cols, colnames(df_filter_gene))
missing_cols <- setdiff(target_cols, colnames(df_filter_gene))
df_final <- df_filter_gene[, exist_cols]

# ===================== 7. 按你提供的基因顺序重新排序 =====================
df_final <- df_final[match(target_genes, df_final$Gene), ]

# ===================== 8. 查看筛选结果 =====================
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