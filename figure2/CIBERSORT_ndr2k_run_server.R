rm(list = ls())
graphics.off()

# =========================================================
# 1. 路径设置【服务器路径】
# =========================================================
base_path <- "/400T/guxiaoyang"
setwd(base_path)

# 原始输入文件：读取预处理后的取倒数矩阵
excel_input <- "297_shedu_tss_ndr_2k_gene_inverted.xlsx"

# 固定输出文件夹（NDR2K 专用目录，与 all_samples 版分开）
out_dir <- file.path(base_path, "CIBERSORT_ndr2k_perm1000_result_inverted")

if (!dir.exists(out_dir)) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  cat("✅ 已创建输出文件夹：", out_dir, "\n\n")
} else {
  cat("⚠️ 输出文件夹已经存在，将覆盖其中的同名旧结果文件：\n")
  cat(out_dir, "\n\n")
}

cat("当前工作目录：", base_path, "\n")
cat("固定输出目录：", out_dir, "\n\n")

# =========================================================
# 2. 加载必要的 R 包（显式指定 CRAN 镜像）
# =========================================================
pkgs <- c("CIBERSORT", "readxl", "writexl", "ggplot2",
          "dplyr", "tidyr", "tibble", "pheatmap")

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
  library(p, character.only = TRUE)
}

# =========================================================
# 3. 检查 CIBERSORT 参数
# =========================================================
cat("当前 cibersort 函数参数：\n")
print(args(cibersort))
cat("\n")

# =========================================================
# 4. 读取 NDR2K 基因矩阵
# =========================================================
input_excel_path <- file.path(base_path, excel_input)

if (!file.exists(input_excel_path)) {
  stop("找不到输入文件：\n", input_excel_path)
}

mat <- read_excel(input_excel_path, sheet = 1)

cat("✅ 原始数据维度：", nrow(mat), "行 ×", ncol(mat), "列\n")
cat("✅ 原始文件只读取，不会被覆盖：", input_excel_path, "\n\n")

# =========================================================
# 5. 固定输出文件路径
# =========================================================
txt_output          <- file.path(out_dir, "matrix_for_cibersort_ndr2k_perm1000_inverted.txt")
output_excel        <- file.path(out_dir, "CIBERSORT_297_ndr2k_result_perm1000_inverted.xlsx")
output_csv          <- file.path(out_dir, "CIBERSORT_297_ndr2k_result_perm1000_inverted.csv")
output_rds          <- file.path(out_dir, "CIBERSORT_297_ndr2k_result_perm1000_inverted.rds")
cell_fraction_excel <- file.path(out_dir, "CIBERSORT_297_ndr2k_cell_fraction_only_perm1000_inverted.xlsx")
cell_fraction_csv   <- file.path(out_dir, "CIBERSORT_297_ndr2k_cell_fraction_only_perm1000_inverted.csv")
run_info_file       <- file.path(out_dir, "CIBERSORT_run_info_perm1000_inverted.xlsx")

# =========================================================
# 6. 删除旧的同名结果文件
# =========================================================
old_files <- c(txt_output, output_excel, output_csv, output_rds,
               cell_fraction_excel, cell_fraction_csv, run_info_file)

existing_old_files <- old_files[file.exists(old_files)]
if (length(existing_old_files) > 0) {
  cat("⚠️ 检测到旧的同名结果文件，将自动覆盖：\n")
  cat(paste0(" - ", existing_old_files), sep = "\n")
  cat("\n\n")
  file.remove(existing_old_files)
}

# =========================================================
# 7. 导出 CIBERSORT 输入 TXT
# =========================================================
write.table(mat, file = txt_output, sep = "\t",
            row.names = FALSE, col.names = TRUE,
            quote = FALSE, na = "")
cat("✅ CIBERSORT 输入 TXT 已保存：", txt_output, "\n\n")

# =========================================================
# 8. 运行 CIBERSORT
# =========================================================
cat("开始运行 CIBERSORT：perm = 1000，QN = TRUE，seed = 42\n\n")

set.seed(42)  # 固定随机种子保证 permutation 可重复

result_ndr2k <- cibersort(
  sig_matrix = LM22,
  mixture_file = txt_output,
  maxSize = 500,
  perm = 1000,
  QN = TRUE
)

cat("✅ CIBERSORT 运行完成！\n")
cat("✅ 结果维度：", nrow(result_ndr2k), "行 ×", ncol(result_ndr2k), "列\n\n")

# =========================================================
# 9. 检查结果列名和 P-value
# =========================================================
cat("结果列名如下：\n")
print(colnames(result_ndr2k))
cat("\n")

if ("P-value" %in% colnames(result_ndr2k)) {
  p_values <- result_ndr2k[, "P-value"]
  cat("P-value 摘要：\n")
  print(summary(p_values))
  if (all(p_values == 9999, na.rm = TRUE)) {
    cat("\n⚠️ P-value 全部为 9999，说明 permutation 没真正计算\n")
  } else {
    cat("\n✅ P-value 已正常计算\n")
  }
} else {
  cat("\n⚠️ 未找到 P-value 列，请检查输出\n")
}

# =========================================================
# 10. 整理完整结果
# =========================================================
result_df <- as.data.frame(result_ndr2k, check.names = FALSE)
if (!is.null(rownames(result_df))) {
  result_df <- tibble::rownames_to_column(result_df, var = "Sample")
}

# =========================================================
# 11. 保存完整结果
# =========================================================
write_xlsx(result_df, path = output_excel)
write.csv(result_df, file = output_csv, row.names = FALSE, quote = FALSE)
saveRDS(result_ndr2k, file = output_rds)

# =========================================================
# 12. 保存仅细胞比例矩阵
# =========================================================
metric_cols <- c("P-value", "Correlation", "RMSE")
cell_fraction <- result_ndr2k[, setdiff(colnames(result_ndr2k), metric_cols), drop = FALSE]
cell_fraction_df <- as.data.frame(cell_fraction, check.names = FALSE)
if (!is.null(rownames(cell_fraction_df))) {
  cell_fraction_df <- tibble::rownames_to_column(cell_fraction_df, var = "Sample")
}

write_xlsx(cell_fraction_df, path = cell_fraction_excel)
write.csv(cell_fraction_df, file = cell_fraction_csv, row.names = FALSE, quote = FALSE)

# =========================================================
# 13. 保存运行信息
# =========================================================
run_info <- data.frame(
  Item = c("base_path", "input_excel", "txt_output", "seed",
           "perm", "QN", "maxSize", "n_samples", "n_columns_result", "output_dir"),
  Value = c(base_path, input_excel_path, txt_output, "42",
            "1000", "TRUE", "500",
            nrow(result_ndr2k), ncol(result_ndr2k), out_dir),
  stringsAsFactors = FALSE
)
write_xlsx(run_info, path = run_info_file)

# =========================================================
# 14. 输出最终文件信息
# =========================================================
cat("\n===== ✅ 全部分析完成 =====\n")
cat("1. 输入矩阵：", txt_output, "\n")
cat("2. 完整结果 Excel：", output_excel, "\n")
cat("3. 完整结果 CSV：", output_csv, "\n")
cat("4. RDS 文件：", output_rds, "\n")
cat("5. 仅细胞比例 Excel：", cell_fraction_excel, "\n")
cat("6. 仅细胞比例 CSV：", cell_fraction_csv, "\n")
cat("7. 输出目录：", out_dir, "\n")
cat("8. 固定随机种子：42\n")
cat("9. perm = 1000\n")
cat("10. QN = TRUE\n")
cat("11. maxSize = 500\n")

# =========================================================
# 15. 保存当前脚本到文件（兼容 RStudio 和普通 R）
# =========================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/CIBERSORT_ndr2k_run_server.R", useBytes = TRUE)
  cat("\n脚本已保存：/400T/guxiaoyang/CIBERSORT_ndr2k_run_server.R\n")
} else {
  cat("\n非 RStudio 环境，跳过脚本自保存（请手动保存为 /400T/guxiaoyang/CIBERSORT_ndr2k_run_server.R）\n")
}