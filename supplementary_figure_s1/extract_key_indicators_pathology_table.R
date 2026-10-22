rm(list = ls())

# =========================================================
# 1. 加载必要的 R 包
# =========================================================
pkgs <- c("readxl", "dplyr", "openxlsx")

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

library(readxl)
library(dplyr)
library(openxlsx)

# =========================================================
# 2. 设置输入和输出路径（服务器路径）
# =========================================================
input_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_首次检测_完整268指标.xlsx"

output_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_首次检测_关键指标.xlsx"

if (!file.exists(input_file)) {
  stop("找不到输入文件：", input_file)
}

# =========================================================
# 3. 读取完整的 268 指标宽表
# =========================================================
data_all <- read_excel(
  path = input_file,
  sheet = 1
)

cat("原始表格患者人数：", nrow(data_all), "\n")
cat("原始表格总列数：", ncol(data_all), "\n")

# =========================================================
# 4. 明确设置患者基本信息列
# =========================================================
basic_columns <- c(
  "编号",
  "姓名",
  "住院号",
  "中毒蛇种",
  "年龄",
  "性别",
  "心电图",
  "胸片",
  "住院次数",
  "检测日期"
)

missing_basic_columns <- setdiff(
  basic_columns,
  names(data_all)
)

if (length(missing_basic_columns) > 0) {
  cat("\n缺少以下基本信息列：\n")
  print(missing_basic_columns)
  stop("患者基本信息列不完整，请检查输入文件。")
}

# =========================================================
# 5. 清理列名中的空格、换行和括号格式
# =========================================================
all_columns <- names(data_all)

normalize_name <- function(x) {
  x <- as.character(x)
  
  # 删除换行符、制表符和全部空格
  x <- gsub("[\r\n\t]", "", x)
  x <- gsub("\\s+", "", x)
  
  # 将中文全角括号统一转换为英文半角括号
  x <- gsub("（", "(", x, fixed = TRUE)
  x <- gsub("）", ")", x, fixed = TRUE)
  
  # 删除末尾的英文缩写，例如 [MYO]、[WBC]、[CK-MB]
  x <- sub("\\[[^\\]]+\\]$", "", x)
  
  trimws(x)
}

base_names <- normalize_name(all_columns)

# =========================================================
# 6. 定义有效数据数量函数
# =========================================================
count_valid_values <- function(x) {
  x_chr <- trimws(as.character(x))
  
  sum(
    !is.na(x_chr) &
      x_chr != "" &
      toupper(x_chr) != "NA"
  )
}

# =========================================================
# 7. 设置关键指标及其检索关键词
# =========================================================
indicator_keywords <- list(
  "PT国际标准化比值" = c("PT国际标准化比值"),
  "凝血酶原时间(HR)" = c("凝血酶原时间(HR)"),
  "凝血酶时间" = c("凝血酶时间"),
  "活化部分凝血活酶时间(HR)" = c("活化部分凝血活酶时间(HR)"),
  "白细胞(HR)" = c("白细胞(HR)"),
  "磷酸肌酸激酶(HR)" = c("磷酸肌酸激酶(HR)"),
  "红细胞(HR)" = c("红细胞(HR)"),
  "肌红蛋白" = c("肌红蛋白", "肌红", "MYO"),
  "肌酐" = c("肌酐"),
  "肌酸激酶同工酶" = c("肌酸激酶同工酶"),
  "纤维蛋白原(HR)" = c("纤维蛋白原(HR)"),
  "血红蛋白(HR)" = c("血红蛋白(HR)")
)

# =========================================================
# 8. 匹配关键指标
# =========================================================
selection_log <- data.frame(
  目标指标 = character(0),
  最终选择的列名 = character(0),
  有效数据数量 = integer(0),
  stringsAsFactors = FALSE
)

cat("\n================ 指标匹配结果 ================\n")

for (indicator in names(indicator_keywords)) {
  
  keywords <- indicator_keywords[[indicator]]
  
  # 任意一个关键词匹配成功即可
  # 先统一转为大写，避免 MYO 等英文缩写受大小写影响
  matched_index <- which(
    Reduce(
      `|`,
      lapply(
        keywords,
        function(keyword) {
          grepl(
            toupper(normalize_name(keyword)),
            toupper(base_names),
            fixed = TRUE
          )
        }
      )
    ) &
      !(all_columns %in% basic_columns)
  )
  
  if (length(matched_index) == 0) {
    cat("未找到指标：", indicator, "\n")
    next
  }
  
  matched_names <- all_columns[matched_index]
  
  valid_counts <- sapply(
    matched_names,
    function(col) {
      count_valid_values(data_all[[col]])
    }
  )
  
  # 如果存在多个候选列，选择有效数据数量最多的一列
  best_column <- matched_names[which.max(valid_counts)]
  best_count <- max(valid_counts)
  
  cat(
    "指标：", indicator,
    " --> 选择列：", best_column,
    " 有效数据数量：", best_count,
    "\n"
  )
  
  selection_log <- bind_rows(
    selection_log,
    data.frame(
      目标指标 = indicator,
      最终选择的列名 = best_column,
      有效数据数量 = best_count,
      stringsAsFactors = FALSE
    )
  )
}

# =========================================================
# 9. 检查是否存在重复匹配
# =========================================================
duplicated_columns <- selection_log$最终选择的列名[
  duplicated(selection_log$最终选择的列名)
]

if (length(duplicated_columns) > 0) {
  cat("\n警告：以下原始列被重复选中：\n")
  print(unique(duplicated_columns))
  stop("存在重复匹配，请检查指标关键词。")
}

# =========================================================
# 10. 生成关键指标表格
# =========================================================
key_data <- data_all %>%
  select(
    all_of(basic_columns),
    all_of(selection_log$最终选择的列名)
  )

# 将右侧指标恢复为简洁名称
names(key_data)[
  (length(basic_columns) + 1):ncol(key_data)
] <- selection_log$目标指标

cat("\n最终表格患者人数：", nrow(key_data), "\n")
cat("最终表格基本信息列数量：", length(basic_columns), "\n")
cat("最终表格关键指标列数量：", nrow(selection_log), "\n")
cat("最终表格总列数：", ncol(key_data), "\n")

# =========================================================
# 11. 导出普通 Excel 文件
# =========================================================
write.xlsx(
  x = key_data,
  file = output_file,
  sheetName = "关键血检指标",
  overwrite = TRUE
)

cat("\n关键指标表格已经成功导出至：\n")
cat(output_file, "\n")

# =========================================================
# 12. 保存当前脚本到文件
# =========================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/extract_key_indicators_pathology_table.R", useBytes = TRUE)
  cat("脚本已保存：/400T/guxiaoyang/extract_key_indicators_pathology_table.R\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}