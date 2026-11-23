rm(list = ls())
library(readxl)

# ===================== 1. 输入文件（2K 矩阵，服务器绝对路径） =====================
input_file <- "/400T/guxiaoyang/NDR_2k/NDR_2k_results/shedu/ndr2k.xlsx"
output_file <- "/400T/guxiaoyang/NDR2K未知预测眼镜蛇基因.csv"

# ===================== 2. 读取数据（保留原始列名） =====================
df <- read_excel(input_file, col_names = TRUE, col_types = NULL)
df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)

# ===================== 基因列表（已替换） =====================
target_genes <- c(
  "PDE4DIP", "USP17L13", "USP17L24", "FAM90A5", "PLA2G10", "SULT1A4",
  "HIC2", "CFC1", "NCF1", "ZNG1F", "STRC", "DEFB130B",
  "RIMBP3B", "PRR23D1", "PLGLB1", "OR2A42", "NPIPB6", "CRYAA",
  "NPIPA8", "KLRC2", "ZNF658", "FCGR1A", "GSTT2B", "CKMT1A",
  "FAM72B", "OR4N2", "NUTM2B", "DEFB103A", "OR51A4", "NUTM2A",
  "HNRNPH1", "LINC02210-CRHR1", "H2AC19", "GET4", "INSM1", "MBD3L5",
  "NBPF11", "SPDYE12", "GPR42", "TUBB", "MDC1", "PHLPP1",
  "ORAI2", "HCN2", "SFT2D3", "CUX1", "MOSPD3", "CIC",
  "FRG1", "CACNA1H"
)

# ===================== 4. 筛选基因 =====================
df_filter_gene <- df[df$Gene %in% target_genes, ]

# ===================== 5. 样本列表（36个眼镜蛇样本） =====================
target_samples <- c(
  "Lib-120", "Lib-134", "Lib-167", "Lib-172", "Lib23-SD", "Lib32-SD",
  "Lib38-SD", "Lib39-SD", "shedu100", "shedu19", "shedu23", "shedu28",
  "shedu32", "shedu38", "shedu39", "shedu47", "shedu48", "shedu51",
  "shedu53", "shedu54", "shedu55", "shedu58", "shedu59", "shedu62",
  "shedu66", "shedu67", "shedu69", "shedu71", "shedu78", "shedu79",
  "shedu8", "shedu85", "shedu86", "shedu88", "shedu91", "shedu99"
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
cat("筛选完成 ✔️ 共筛选到", nrow(df_final), "个目标基因，", ncol(df_final)-1, "个目标样本列\n")
head(df_final)

write.csv(df_final, output_file, row.names = FALSE, fileEncoding = "UTF-8")
cat("结果文件已保存至：", output_file, "\n")