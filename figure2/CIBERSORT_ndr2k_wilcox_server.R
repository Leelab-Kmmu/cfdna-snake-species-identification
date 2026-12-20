rm(list = ls())
graphics.off()

# ===================== 路径设置【服务器路径】 =====================
base_path <- "/400T/guxiaoyang"
cibersort_dir <- file.path(base_path, "CIBERSORT_ndr2k_perm1000_result_inverted")

# CIBERSORT NDR2K 结果文件（服务器版 CIBERSORT 脚本生成的）
cibersort_file <- file.path(
  cibersort_dir,
  "CIBERSORT_297_ndr2k_result_perm1000_inverted.xlsx"
)

# 分组表文件（需要提前上传到服务器，两列：样本、分类）
group_file <- file.path(
  base_path,
  "CIBERSORT_297_ndr2k_分组表_inverted.xlsx"
)

# 输出目录
stat_dir <- file.path(cibersort_dir, "wilcox_group_statistics_inverted")
dir.create(stat_dir, recursive = TRUE, showWarnings = FALSE)

cat("CIBERSORT结果文件：", cibersort_file, "\n")
cat("分组文件：", group_file, "\n")
cat("统计结果输出目录：", stat_dir, "\n\n")

# ===================== 加载包 =====================
pkgs <- c("readxl", "writexl", "dplyr", "tidyr", "tibble")

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
  library(p, character.only = TRUE)
}

library(readxl)
library(writexl)
library(dplyr)
library(tidyr)
library(tibble)

# ===================== 第一步：读取 CIBERSORT 结果和分组表 =====================
if (!file.exists(cibersort_file)) {
  stop("找不到 CIBERSORT NDR2K 结果文件（是不是 CIBERSORT 还没跑完？）：\n", cibersort_file)
}

if (!file.exists(group_file)) {
  stop("找不到分组表文件，请先用 Xftp 上传到服务器：\n", group_file)
}

ciber <- read_excel(cibersort_file, sheet = 1)
group_info <- read_excel(group_file, sheet = 1)

cat("CIBERSORT结果维度：", nrow(ciber), "行 ×", ncol(ciber), "列\n")
cat("分组表维度：", nrow(group_info), "行 ×", ncol(group_info), "列\n\n")

cat("CIBERSORT列名：\n")
print(colnames(ciber))
cat("\n分组表列名：\n")
print(colnames(group_info))
cat("\n")

# ===================== 第二步：统一分组表列名 =====================
if (!all(c("样本", "分类") %in% colnames(group_info))) {
  stop("分组表必须包含两列：样本 和 分类。请检查你的分组文件列名。")
}

group_info <- group_info %>%
  rename(
    Sample = `样本`,
    sample_type = `分类`
  )

group_info$Sample <- trimws(group_info$Sample)
group_info$sample_type <- trimws(group_info$sample_type)
ciber$Sample <- trimws(ciber$Sample)

# ===================== 第三步：检查样本是否能对上 =====================
missing_in_group <- setdiff(ciber$Sample, group_info$Sample)
extra_in_group <- setdiff(group_info$Sample, ciber$Sample)

if (length(missing_in_group) > 0) {
  missing_file <- file.path(stat_dir, "CIBERSORT中有但分组表缺失的样本_inverted.xlsx")
  write_xlsx(data.frame(Sample = missing_in_group), missing_file)
  cat("⚠️ 有 CIBERSORT 样本在分组表中找不到，已导出：", missing_file, "\n")
}

if (length(extra_in_group) > 0) {
  extra_file <- file.path(stat_dir, "分组表中有但CIBERSORT缺失的样本_inverted.xlsx")
  write_xlsx(data.frame(Sample = extra_in_group), extra_file)
  cat("⚠️ 有分组表样本在 CIBERSORT 结果中找不到，已导出：", extra_file, "\n")
}

if (length(missing_in_group) > 0) {
  stop("存在未分组的 CIBERSORT 样本，请先检查并补充分组表后再运行。")
}

# ===================== 第四步：合并分组信息 =====================
data <- ciber %>%
  left_join(group_info, by = "Sample")

missing_group <- data %>%
  filter(is.na(sample_type) | sample_type == "")

if (nrow(missing_group) > 0) {
  missing_group_file <- file.path(stat_dir, "合并后仍未分组的样本_inverted.xlsx")
  write_xlsx(missing_group, missing_group_file)
  stop(
    "合并后仍有样本没有分组，已导出：\n",
    missing_group_file
  )
}

group_order <- c("健康人", "眼镜蛇", "五步蛇", "烙铁头", "银环蛇", "竹叶青", "未知")
data$sample_type <- factor(data$sample_type, levels = group_order)

cat("✅ 分组统计：\n")
print(table(data$sample_type, useNA = "ifany"))
cat("\n")

classified_file <- file.path(
  stat_dir,
  "CIBERSORT_297_ndr2k_result_perm1000_with_group_inverted.xlsx"
)

write_xlsx(data, classified_file)
cat("✅ 已保存带分组 CIBERSORT 结果：", classified_file, "\n\n")

# ===================== 第五步：提取细胞类型列 =====================
remove_cols <- c("Sample", "sample_type", "P-value", "Correlation", "RMSE")
cell_types <- setdiff(colnames(data), remove_cols)

cat("✅ 检测到细胞类型数量：", length(cell_types), "\n")
print(cell_types)
cat("\n")

# ===================== 第六步：转换成长格式 =====================
res_long <- data %>%
  select(Sample, sample_type, all_of(cell_types)) %>%
  pivot_longer(
    cols = all_of(cell_types),
    names_to = "cell.type",
    values_to = "value"
  ) %>%
  mutate(
    value = as.numeric(value),
    group = sample_type
  )

long_file <- file.path(stat_dir, "NDR2k_CIBERSORT_long_format_for_plot_inverted.xlsx")
write_xlsx(res_long, long_file)

# ===================== 第七步：Wilcoxon 秩和检验 =====================
cat("开始计算 NDR2k Wilcoxon 秩和检验：健康人 vs 各蛇毒组...\n\n")

compare_groups <- c("眼镜蛇", "五步蛇", "烙铁头", "银环蛇", "未知")
compare_groups <- compare_groups[compare_groups %in% unique(as.character(data$sample_type))]

detailed_results <- res_long %>%
  group_by(cell.type) %>%
  group_modify(~ {
    cell_data <- .x
    
    bind_rows(lapply(compare_groups, function(venom) {
      healthy_data <- cell_data %>%
        filter(group == "健康人") %>%
        pull(value)
      
      venom_data <- cell_data %>%
        filter(group == venom) %>%
        pull(value)
      
      healthy_data <- healthy_data[!is.na(healthy_data)]
      venom_data <- venom_data[!is.na(venom_data)]
      
      if (length(healthy_data) < 1 || length(venom_data) < 1) {
        return(data.frame(
          comparison = paste("健康人", "vs", venom),
          venom_group = venom,
          healthy_n = length(healthy_data),
          venom_n = length(venom_data),
          p.value = NA,
          statistic = NA,
          effect_size = NA,
          healthy_mean = mean(healthy_data, na.rm = TRUE),
          venom_mean = mean(venom_data, na.rm = TRUE),
          healthy_median = median(healthy_data, na.rm = TRUE),
          venom_median = median(venom_data, na.rm = TRUE)
        ))
      }
      
      test_res <- wilcox.test(
        healthy_data,
        venom_data,
        exact = FALSE
      )
      
      n1 <- length(healthy_data)
      n2 <- length(venom_data)
      U <- as.numeric(test_res$statistic)
      
      effect_size <- abs(U - (n1 * n2 / 2)) /
        sqrt(n1 * n2 * (n1 + n2 + 1) / 12)
      
      data.frame(
        comparison = paste("健康人", "vs", venom),
        venom_group = venom,
        healthy_n = n1,
        venom_n = n2,
        p.value = test_res$p.value,
        statistic = U,
        effect_size = effect_size,
        healthy_mean = mean(healthy_data, na.rm = TRUE),
        venom_mean = mean(venom_data, na.rm = TRUE),
        healthy_median = median(healthy_data, na.rm = TRUE),
        venom_median = median(venom_data, na.rm = TRUE)
      )
    }))
  }) %>%
  ungroup()

# ===================== 第八步：多重检验校正和显著性标记 =====================
detailed_results <- detailed_results %>%
  group_by(comparison) %>%
  mutate(
    p.adj.BH = p.adjust(p.value, method = "BH")
  ) %>%
  ungroup() %>%
  mutate(
    signif = case_when(
      is.na(p.value) ~ "NA",
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      TRUE ~ "ns"
    ),
    signif.adj = case_when(
      is.na(p.adj.BH) ~ "NA",
      p.adj.BH < 0.001 ~ "***",
      p.adj.BH < 0.01 ~ "**",
      p.adj.BH < 0.05 ~ "*",
      TRUE ~ "ns"
    ),
    direction = case_when(
      venom_median > healthy_median ~ "venom_up",
      venom_median < healthy_median ~ "venom_down",
      TRUE ~ "no_change"
    )
  )

# ===================== 第九步：导出结果 =====================
out_full_xlsx <- file.path(stat_dir, "NDR2k_CIBERSORT_wilcox_all_results_inverted.xlsx")
out_full_csv  <- file.path(stat_dir, "NDR2k_CIBERSORT_wilcox_all_results_inverted.csv")

write_xlsx(detailed_results, out_full_xlsx)
write.csv(detailed_results, out_full_csv, row.names = FALSE, quote = FALSE)

sig_raw <- detailed_results %>%
  filter(!is.na(p.value), p.value < 0.05)

out_sig_raw_xlsx <- file.path(stat_dir, "NDR2k_CIBERSORT_wilcox_significant_raw_p005_inverted.xlsx")
out_sig_raw_csv  <- file.path(stat_dir, "NDR2k_CIBERSORT_wilcox_significant_raw_p005_inverted.csv")

write_xlsx(sig_raw, out_sig_raw_xlsx)
write.csv(sig_raw, out_sig_raw_csv, row.names = FALSE, quote = FALSE)

sig_adj <- detailed_results %>%
  filter(!is.na(p.adj.BH), p.adj.BH < 0.05)

out_sig_adj_xlsx <- file.path(stat_dir, "NDR2k_CIBERSORT_wilcox_significant_BH_padj005_inverted.xlsx")
out_sig_adj_csv  <- file.path(stat_dir, "NDR2k_CIBERSORT_wilcox_significant_BH_padj005_inverted.csv")

write_xlsx(sig_adj, out_sig_adj_xlsx)
write.csv(sig_adj, out_sig_adj_csv, row.names = FALSE, quote = FALSE)

# ===================== 第十步：统计显著结果数量 =====================
cat("\n===== 显著结果数量统计 =====\n")
cat("原始 p.value < 0.05 数量：", nrow(sig_raw), "\n")
cat("BH校正 p.adj.BH < 0.05 数量：", nrow(sig_adj), "\n\n")

cat("原始 p.value < 0.05 各比较数量：\n")
print(table(sig_raw$comparison))

cat("\nBH校正 p.adj.BH < 0.05 各比较数量：\n")
print(table(sig_adj$comparison))

# ===================== 完成提示 =====================
cat("\n===== ✅ NDR2k CIBERSORT 分组秩和检验完成！=====\n")
cat("1. 带分组结果：", classified_file, "\n")
cat("2. 长格式绘图数据：", long_file, "\n")
cat("3. 全部统计结果 Excel：", out_full_xlsx, "\n")
cat("4. 全部统计结果 CSV：", out_full_csv, "\n")
cat("5. 原始 P 显著结果 Excel：", out_sig_raw_xlsx, "\n")
cat("6. 原始 P 显著结果 CSV：", out_sig_raw_csv, "\n")
cat("7. BH校正显著结果 Excel：", out_sig_adj_xlsx, "\n")
cat("8. BH校正显著结果 CSV：", out_sig_adj_csv, "\n")
cat("9. 输出目录：", stat_dir, "\n")

# ===================== 保存当前脚本到文件（兼容 RStudio 和普通 R） =====================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/CIBERSORT_ndr2k_wilcox_server.R", useBytes = TRUE)
  cat("\n脚本已保存：/400T/guxiaoyang/CIBERSORT_ndr2k_wilcox_server.R\n")
} else {
  cat("\n非 RStudio 环境，跳过脚本自保存（请手动保存为 /400T/guxiaoyang/CIBERSORT_ndr2k_wilcox_server.R）\n")
}