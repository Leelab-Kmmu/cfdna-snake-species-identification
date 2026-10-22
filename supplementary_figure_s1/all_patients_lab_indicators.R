rm(list = ls())

# =========================================================
# 1. 加载必要的 R 包
# =========================================================
if (!requireNamespace("readxl", quietly = TRUE)) {
  install.packages("readxl")
}

if (!requireNamespace("dplyr", quietly = TRUE)) {
  install.packages("dplyr")
}

if (!requireNamespace("readr", quietly = TRUE)) {
  install.packages("readr")
}

library(readxl)
library(dplyr)
library(readr)

# =========================================================
# 2. 设置输入和输出路径（服务器路径）
# =========================================================
input_file <- "/400T/guxiaoyang/外三科毒蛇咬伤检验报告.xls"

output_file <- "/400T/guxiaoyang/删除3名患者后_去重血检指标列表.csv"

# 需要从数据中删除的患者姓名
exclude_names <- c("莫文军", "林文庭", "龙顺香")

# 检查输入文件是否存在
if (!file.exists(input_file)) {
  stop("找不到输入文件：", input_file)
}

# 检查输出文件夹是否存在
output_dir <- dirname(output_file)

if (!dir.exists(output_dir)) {
  stop("找不到输出文件夹：", output_dir)
}

# =========================================================
# 3. 读取原始数据
# =========================================================
# 检验结果位于 SQL Results 工作表
raw_data <- read_excel(
  path  = input_file,
  sheet = "SQL Results"
)

cat("原始数据总行数：", nrow(raw_data), "\n")

# =========================================================
# 4. 清理姓名字段中的空格
# =========================================================
# 避免姓名前后存在隐藏空格，导致无法正确删除
raw_data <- raw_data %>%
  mutate(
    姓名 = trimws(as.character(姓名))
  )

# =========================================================
# 5. 删除指定患者之前，统计患者人数
# =========================================================
# 按住院ID号统计独立患者人数
patient_count_before <- raw_data %>%
  filter(!is.na(住院ID号)) %>%
  distinct(住院ID号) %>%
  nrow()

cat("删除指定患者之前的患者人数：", patient_count_before, "\n")

# 检查每个被排除患者是否存在，并统计其检验记录数量
for (nm in exclude_names) {
  n_rows <- sum(raw_data$姓名 == nm, na.rm = TRUE)
  cat("患者【", nm, "】对应的检验记录行数：", n_rows, "\n")
}

# =========================================================
# 6. 删除指定患者的全部数据
# =========================================================
filtered_data <- raw_data %>%
  filter(
    is.na(姓名) | !(姓名 %in% exclude_names)
  )

cat("删除指定患者后的数据总行数：", nrow(filtered_data), "\n")

# =========================================================
# 7. 删除指定患者之后，再次统计患者人数
# =========================================================
patient_count_after <- filtered_data %>%
  filter(!is.na(住院ID号)) %>%
  distinct(住院ID号) %>%
  nrow()

cat("删除指定患者之后的患者人数：", patient_count_after, "\n")

# =========================================================
# 8. 按项目名称和项目代码去重
# =========================================================
unique_tests <- filtered_data %>%
  select(
    检验报告项目名称,
    检验报告项目代码
  ) %>%
  mutate(
    检验报告项目名称 = trimws(as.character(检验报告项目名称)),
    检验报告项目代码 = trimws(as.character(检验报告项目代码))
  ) %>%
  filter(
    !is.na(检验报告项目名称),
    检验报告项目名称 != "",
    !is.na(检验报告项目代码),
    检验报告项目代码 != ""
  ) %>%
  distinct() %>%
  arrange(
    检验报告项目名称,
    检验报告项目代码
  )

# =========================================================
# 9. 显示去重后的指标列表
# =========================================================
cat("删除指定患者后，一共有", nrow(unique_tests), "个不同的检测指标。\n")

# View(unique_tests)  # 仅 RStudio 交互环境可用，命令行运行请注释掉
print(as.data.frame(unique_tests))

# =========================================================
# 10. 导出去重后的指标列表
# =========================================================
# write_excel_csv 默认 UTF-8 带 BOM，Excel 直接打开中文不乱码
# 兼容旧版 R（不需要 R 4.2 的 UTF-8-BOM 支持）
write_excel_csv(unique_tests, output_file)

# =========================================================
# 11. 检查文件是否成功生成
# =========================================================
if (file.exists(output_file)) {
  cat("去重后的检测指标列表已经成功导出至：\n")
  cat(output_file, "\n")
} else {
  stop("文件导出失败，请检查输出路径和文件夹权限。")
}

# =========================================================
# 12. 保存当前脚本到文件
# =========================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/all_patients_lab_indicators.R", useBytes = TRUE)
  cat("脚本已保存：/400T/guxiaoyang/all_patients_lab_indicators.R\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}