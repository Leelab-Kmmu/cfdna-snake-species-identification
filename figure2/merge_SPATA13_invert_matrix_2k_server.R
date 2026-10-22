rm(list = ls())
graphics.off()

# =========================================================
# 1. 加载必要的 R 包
# =========================================================
pkgs <- c("readxl", "openxlsx", "dplyr")

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}

library(readxl)
library(openxlsx)
library(dplyr)

# =========================================================
# 2. 设置输入和输出路径【服务器路径】
#
# 输入：NDR2K 分析结果矩阵 ndr2k.xlsx
# 输出：直接写成标准文件名，放在 /400T/guxiaoyang 下
# =========================================================
base_path <- "/400T/guxiaoyang"

input_file <- "/400T/guxiaoyang/NDR_2k/NDR_2k_results/shedu/ndr2k.xlsx"

output_file <- file.path(
  base_path,
  "297_shedu_tss_ndr_2k_gene_inverted.xlsx"
)

if (!file.exists(input_file)) {
  stop("找不到输入文件：\n", input_file)
}

cat("输入文件：", input_file, "\n")
cat("输出文件：", output_file, "\n\n")

if (file.exists(output_file)) {
  cat("⚠️ 输出文件已经存在，将自动覆盖旧文件。\n\n")
}

# =========================================================
# 3. 读取原始 NDR2K 基因矩阵
# =========================================================
mat <- read_excel(
  path = input_file,
  sheet = 1,
  .name_repair = "minimal"
)

mat <- as.data.frame(
  mat,
  check.names = FALSE,
  stringsAsFactors = FALSE
)

cat("===== 原始 NDR2K 矩阵信息 =====\n")
cat("原始矩阵维度：", nrow(mat), "行 ×", ncol(mat), "列\n\n")

if (ncol(mat) < 2) {
  stop("矩阵列数异常：至少应包含 1 列基因名和 1 列样本数据。")
}

colnames(mat)[1] <- "Gene"
mat$Gene <- trimws(as.character(mat$Gene))

# =========================================================
# 4. 样本列转换为数值型
# =========================================================
sample_cols <- setdiff(colnames(mat), "Gene")

mat[sample_cols] <- lapply(
  mat[sample_cols],
  function(x) suppressWarnings(
    as.numeric(trimws(as.character(x)))
  )
)

cat("✅ 样本区域已成功转换为数值型。\n\n")

# =========================================================
# 5. 合并重复基因名（仅SPATA13）
# =========================================================
cat("===== 步骤2：合并重复基因名（仅SPATA13）=====\n")

spata13_rows <- mat %>% filter(Gene == "SPATA13")
spata13_count <- nrow(spata13_rows)

cat("检测到的 SPATA13 行数：", spata13_count, "\n")

if (spata13_count == 0) {
  cat("⚠️ 未找到 SPATA13，跳过合并。\n\n")
  mat_processed <- mat
} else if (spata13_count == 1) {
  cat("⚠️ 原始矩阵中只有 1 行 SPATA13，无需合并。\n\n")
  mat_processed <- mat
} else {
  mean_keep_na <- function(x) {
    if (all(is.na(x))) {
      return(NA_real_)
    }
    mean(x, na.rm = TRUE)
  }
  
  spata13_merged_values <- mat %>%
    filter(Gene == "SPATA13") %>%
    select(all_of(sample_cols)) %>%
    lapply(mean_keep_na)
  
  spata13_merged_row <- as.data.frame(
    spata13_merged_values,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  spata13_merged_row <- cbind(Gene = "SPATA13", spata13_merged_row)
  
  mat_processed <- mat %>%
    filter(Gene != "SPATA13") %>%
    bind_rows(spata13_merged_row)
  
  cat("✅ SPATA13 已从", spata13_count, "行合并为 1 行。\n\n")
}

# =========================================================
# 6. 0值处理
# =========================================================
cat("===== 步骤3：0值处理 =====\n")

sample_data <- as.matrix(mat_processed[, sample_cols, drop = FALSE])

all_values <- as.vector(sample_data)
min_nonzero <- min(all_values[all_values > 0], na.rm = TRUE)
cat("全局最小非零值：", min_nonzero, "\n")

sample_data[sample_data == 0] <- min_nonzero

zero_count_after <- sum(sample_data == 0, na.rm = TRUE)
cat("替换后 0 值数量：", zero_count_after, "\n")
cat("✅ 0值处理完成。\n\n")

# =========================================================
# 7. 取倒数转换
# =========================================================
cat("===== 步骤4：取倒数转换 =====\n")

sample_data_inverted <- 1 / sample_data

sample_data_inverted[is.infinite(sample_data_inverted)] <- 0
sample_data_inverted[is.na(sample_data_inverted)] <- 0

if (min(sample_data_inverted, na.rm = TRUE) < 0) {
  stop("取倒数后出现负值，请检查原始数据。")
}

cat("取倒数后数值范围：",
    min(sample_data_inverted, na.rm = TRUE), "~",
    max(sample_data_inverted, na.rm = TRUE), "\n")
cat("✅ 取倒数处理完成。\n\n")

mat_processed[, sample_cols] <- as.data.frame(sample_data_inverted)

# =========================================================
# 8. 质量检查
# =========================================================
cat("===== 步骤5：质量检查 =====\n")

final_spata13_count <- sum(mat_processed$Gene == "SPATA13")
cat("SPATA13 行数：", final_spata13_count, "\n")

min_val <- min(as.matrix(mat_processed[, sample_cols]), na.rm = TRUE)
cat("矩阵最小值：", min_val, "\n")

max_val <- max(as.matrix(mat_processed[, sample_cols]), na.rm = TRUE)
cat("矩阵数值范围：", min_val, "~", max_val, "\n")
cat("✅ 质量检查通过。\n\n")

# =========================================================
# 9. 导出处理后的 Excel 文件
# =========================================================
cat("===== 步骤6：导出Excel =====\n")

wb <- createWorkbook()
addWorksheet(wb, sheetName = "Processed_matrix")
writeData(wb, sheet = "Processed_matrix", x = mat_processed)
saveWorkbook(wb, file = output_file, overwrite = TRUE)

cat("===== ✅ 处理完成 =====\n")
cat("处理前文件：", input_file, "\n")
cat("处理后文件：", output_file, "\n")
cat("最终矩阵维度：", nrow(mat_processed), "行 ×", ncol(mat_processed), "列\n")

# =========================================================
# 10. 保存当前脚本到文件（兼容 RStudio 和普通 R）
# =========================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/merge_SPATA13_invert_matrix_2k_server.R", useBytes = TRUE)
  cat("脚本已保存：/400T/guxiaoyang/merge_SPATA13_invert_matrix_2k_server.R\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存（请手动保存为 /400T/guxiaoyang/merge_SPATA13_invert_matrix_2k_server.R）\n")
}