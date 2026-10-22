rm(list = ls())

# =========================================================
# 1. 加载必要包
# =========================================================
if (!requireNamespace("readxl", quietly = TRUE)) install.packages("readxl")
if (!requireNamespace("dplyr", quietly = TRUE)) install.packages("dplyr")
if (!requireNamespace("openxlsx", quietly = TRUE)) install.packages("openxlsx")

library(readxl)
library(dplyr)
library(openxlsx)

# =========================================================
# 2. 输入输出路径（服务器路径）
# =========================================================
input_file <- "/400T/guxiaoyang/外三科毒蛇咬伤检验报告.xls"

unique_tests_file <- "/400T/guxiaoyang/删除3名患者后_去重血检指标列表.csv"

output_file <- "/400T/guxiaoyang/删除3名患者后_每位病人第一次检测的数据.xlsx"

# 需要从数据中删除的患者姓名
exclude_names <- c("莫文军", "林文庭", "龙顺香")

# =========================================================
# 3. 日期转换函数（与主脚本一致，兼容多种日期格式）
# =========================================================
parse_test_datetime <- function(x) {
  
  if (inherits(x, "POSIXt")) {
    return(as.POSIXct(x, tz = "Asia/Shanghai"))
  }
  
  if (inherits(x, "Date")) {
    return(as.POSIXct(x, tz = "Asia/Shanghai"))
  }
  
  x_chr <- trimws(as.character(x))
  
  result <- as.POSIXct(
    rep(NA_real_, length(x_chr)),
    origin = "1970-01-01",
    tz = "Asia/Shanghai"
  )
  
  possible_formats <- c(
    "%Y-%m-%d %H:%M:%S",
    "%Y-%m-%d %H:%M",
    "%Y/%m/%d %H:%M:%S",
    "%Y/%m/%d %H:%M"
  )
  
  for (fmt in possible_formats) {
    
    need_parse <- is.na(result) &
      !is.na(x_chr) &
      x_chr != ""
    
    result[need_parse] <- as.POSIXct(
      x_chr[need_parse],
      format = fmt,
      tz = "Asia/Shanghai"
    )
  }
  
  # 兼容 Excel 数字日期
  excel_serial <- suppressWarnings(as.numeric(x_chr))
  
  need_excel_parse <- is.na(result) &
    !is.na(excel_serial)
  
  result[need_excel_parse] <- as.POSIXct(
    excel_serial[need_excel_parse] * 86400,
    origin = "1899-12-30",
    tz = "Asia/Shanghai"
  )
  
  return(result)
}

# =========================================================
# 4. 读取数据
# =========================================================
blood_data <- read_excel(input_file, sheet = "SQL Results")

unique_tests <- read.csv(
  unique_tests_file,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  fileEncoding = "UTF-8-BOM"
) %>%
  mutate(
    检验报告项目名称 = trimws(as.character(检验报告项目名称)),
    检验报告项目代码 = trimws(as.character(检验报告项目代码))
  )

cat("原始血检记录总行数：", nrow(blood_data), "\n")
cat("去重指标数量：", nrow(unique_tests), "\n")

# =========================================================
# 5. 清理数据、删除指定患者、转换检验日期
# =========================================================
blood_data <- blood_data %>%
  mutate(
    姓名             = trimws(as.character(姓名)),
    检验报告项目名称 = trimws(as.character(检验报告项目名称)),
    检验报告项目代码 = trimws(as.character(检验报告项目代码)),
    检验日期_标准    = parse_test_datetime(检验日期)
  ) %>%
  filter(
    is.na(姓名) | !(姓名 %in% exclude_names)
  )

# 检查是否存在无法识别的检验日期
invalid_date_n <- sum(
  !is.na(blood_data$检验日期) &
    trimws(as.character(blood_data$检验日期)) != "" &
    is.na(blood_data$检验日期_标准)
)

if (invalid_date_n > 0) {
  stop("有 ", invalid_date_n, " 条记录的检验日期无法识别，请检查数据。")
}

cat("删除3名患者后的记录行数：", nrow(blood_data), "\n")

# =========================================================
# 6. 保留去重指标对应记录（按"项目名称+项目代码"匹配）
# =========================================================
filtered_blood <- blood_data %>%
  inner_join(
    unique_tests,
    by = c("检验报告项目名称", "检验报告项目代码")
  )

cat("匹配去重指标后的记录行数：", nrow(filtered_blood), "\n")

# =========================================================
# 7. 按住院ID号 + 指标 + 检验日期升序排列
# =========================================================
filtered_blood <- filtered_blood %>%
  arrange(住院ID号, 检验报告项目代码, 检验日期_标准)

# =========================================================
# 8. 每位患者每个指标只保留第一次检测
# =========================================================
first_tests <- filtered_blood %>%
  group_by(住院ID号, 检验报告项目代码) %>%
  slice(1) %>%
  ungroup()

cat("筛选后的首次检测记录行数：", nrow(first_tests), "\n")

# =========================================================
# 9. 将参考区间值保持字符型
# =========================================================
first_tests <- first_tests %>%
  mutate(参考区间值 = as.character(参考区间值))

# =========================================================
# 10. 导出 Excel 文件，参考区间列强制文本格式
# =========================================================
wb <- createWorkbook()
addWorksheet(wb, "第一次检测数据")

# 写入数据
writeData(wb, sheet = "第一次检测数据", x = first_tests)

# 找到参考区间值列
reference_col <- which(names(first_tests) == "参考区间值")

# 强制设置为文本格式
if (length(reference_col) > 0) {
  text_style <- createStyle(numFmt = "@")
  addStyle(
    wb,
    sheet = "第一次检测数据",
    style = text_style,
    rows = 2:(nrow(first_tests) + 1),
    cols = reference_col,
    gridExpand = TRUE
  )
}

# 保存 Excel 文件
saveWorkbook(wb, file = output_file, overwrdata:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAABIAAAASCAYAAABWzo5XAAAAbElEQVR4Xs2RQQrAMAgEfZgf7W9LAguybljJpR3wEse5JOL3ZObDb4x1loDhHbBOFU6i2Ddnw2KNiXcdAXygJlwE8OFVBHDgKrLgSInN4WMe9iXiqIVsTMjH7z/GhNTEibOxQswcYIWYOR/zAjBJfiXh3jZ6AAAAAElFTkSuQmCCite = TRUE)

cat("每位患者第一次检测的数据已成功导出至：\n", output_file, "\n")

# =========================================================
# 11. 保存当前脚本到文件
# =========================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/first_test_per_patient.R", useBytes = TRUE)
  cat("脚本已保存：/400T/guxiaoyang/first_test_per_patient.R\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}