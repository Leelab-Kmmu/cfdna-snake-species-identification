rm(list = ls())
library(readxl)

# ===================== 1. 输入文件（服务器绝对路径，与眼镜蛇/烙铁头版同一矩阵） =====================
input_file <- "/400T/guxiaoyang/NDR/NDR_results/shedu/analysis/ndr.xlsx"
output_file <- "/400T/guxiaoyang/NDR五步蛇已知基因.csv"

# ===================== 2. 读取数据文件（保留原始列名） =====================
df <- read_excel(input_file, col_names = TRUE, col_types = NULL)
df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)

# ===================== 3. 最新基因列表 =====================
target_genes <- c(
  "USP17L24",
  "PDE4DIP",
  "USP17L13",
  "FAM90A5",
  "HIC2",
  "PLGLB1",
  "CRYAA",
  "NPIPB6",
  "SULT1A4",
  "PLA2G10",
  "NPIPA8",
  "STRC",
  "PRR23D1",
  "NCF1",
  "FCGR1A",
  "FAM72B",
  "GSTT2B",
  "CFC1",
  "ZNG1F",
  "OR2A42",
  "CKMT1A",
  "DEFB130B",
  "RIMBP3B",
  "KLRC2",
  "OR4N2",
  "ZNF658",
  "MBD3L5",
  "SPDYE12",
  "NUTM2B",
  "DEFB103A",
  "NBPF11",
  "LINC02210-CRHR1",
  "GPR42",
  "SAMD4B",
  "NUTM2A",
  "INSM1",
  "CDC42EP2",
  "KIFC2",
  "OR4F4",
  "HBM",
  "TUBB",
  "OR51A4",
  "MDC1",
  "CLPTM1",
  "H2AC19",
  "MEF2A",
  "EPS15",
  "PHF13",
  "HINT2",
  "GPR89A"
)

# ===================== 4. 筛选出目标基因对应的行 =====================
df_filter_gene <- df[df$Gene %in% target_genes, ]

# ===================== 5. 五步蛇全部样本 =====================
target_samples <- c(
  "Lib-133", "Lib-135", "Lib-136", "Lib-168", "Lib-175",
  "Lib26-SD", "Lib36-SD", "shedu10", "shedu101", "shedu105",
  "shedu11", "shedu12", "shedu16", "shedu22", "shedu25",
  "shedu26", "shedu30", "shedu36", "shedu43", "shedu57",
  "shedu77", "shedu81", "shedu82", "shedu83", "shedu84",
  "shedu93", "shedu97"
)
# 矩阵文件中的样本列名无后缀，直接使用
target_cols <- c("Gene", target_samples)

# ===================== 6. 安全筛选列 =====================
exist_cols <- intersect(target_cols, colnames(df_filter_gene))
df_final <- df_filter_gene[, exist_cols]

# ===================== 7. 按你提供的基因顺序重新排序 =====================
df_final <- df_final[match(target_genes, df_final$Gene), ]

# ===================== 8. 查看筛选结果统计 =====================
cat("筛选完成 ✔️ 共筛选到", nrow(df_final), "个目标基因，", ncol(df_final)-1, "个五步蛇样本列\n")
head(df_final)

# ===================== 9. 保存结果文件（五步蛇专用） =====================
write.csv(df_final, output_file, row.names = FALSE, fileEncoding = "UTF-8")
cat("结果文件已保存至：", output_file, "\n")