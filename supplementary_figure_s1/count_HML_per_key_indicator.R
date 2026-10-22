rm(list = ls())

# =========================================================
# 1. 加载必要的 R 包
# =========================================================
pkgs <- c("readxl", "dplyr", "tidyr", "openxlsx")

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}

library(readxl)
library(dplyr)
library(tidyr)
library(openxlsx)

# =========================================================
# 2. 输入和输出路径（服务器路径）
# =========================================================
input_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_首次检测_关键指标.xlsx"

output_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_首次检测_关键指标_High_Median_Low_按蛇种统计.xlsx"

if (!file.exists(input_file)) {
  stop("找不到输入文件：", input_file)
}

# =========================================================
# 3. 读取数据
# =========================================================
data_all <- read_excel(input_file, sheet = 1)

cat("读取文件成功。\n")
cat("患者人数：", nrow(data_all), "\n")
cat("总列数：", ncol(data_all), "\n")

# =========================================================
# 4. 基本信息列
# =========================================================
basic_columns <- c(
  "编号", "姓名", "住院号", "中毒蛇种", "年龄",
  "性别", "心电图", "胸片", "住院次数", "检测日期"
)

missing_basic <- setdiff(basic_columns, names(data_all))

if (length(missing_basic) > 0) {
  cat("\n缺少以下基本信息列：\n")
  print(missing_basic)
  stop("患者基本信息列不完整，请检查输入文件。")
}

# =========================================================
# 5. 各项血检指标正常参考区间
# =========================================================
reference_ranges <- data.frame(
  指标名称 = c(
    "PT国际标准化比值",
    "凝血酶原时间(HR)",
    "凝血酶时间",
    "活化部分凝血活酶时间(HR)",
    "白细胞(HR)",
    "磷酸肌酸激酶(HR)",
    "红细胞(HR)",
    "肌红蛋白",
    "肌酐",
    "肌酸激酶同工酶",
    "纤维蛋白原(HR)",
    "血红蛋白(HR)"
  ),
  
  下限 = c(
    0.7, 9.8, 14, 21.1, 3.97, 38,
    4.09, 21, 59, 0, 2, 131
  ),
  
  上限 = c(
    1.3, 13.5, 21, 36.5, 9.15, 174,
    5.74, 72, 104, 25, 4, 172
  ),
  
  stringsAsFactors = FALSE
)

indicator_columns <- reference_ranges$指标名称

missing_indicators <- setdiff(indicator_columns, names(data_all))

if (length(missing_indicators) > 0) {
  cat("\n缺少以下血检指标：\n")
  print(missing_indicators)
  stop("部分血检指标不存在，请检查输入文件列名。")
}

cat("\n全部关键血检指标均已成功识别。\n")

# =========================================================
# 6. 处理蛇种名称中的空白值
# =========================================================
data_all$中毒蛇种 <- as.character(data_all$中毒蛇种)

data_all$中毒蛇种[
  is.na(data_all$中毒蛇种) |
    trimws(data_all$中毒蛇种) == ""
] <- "未填写蛇种"

# =========================================================
# 7. 清理检测值格式
#
# 只统一格式，不删除 <、>、<=、>= 的含义
# =========================================================
clean_value <- function(x) {
  
  x <- trimws(as.character(x))
  
  x <- gsub("＜", "<", x, fixed = TRUE)
  x <- gsub("＞", ">", x, fixed = TRUE)
  x <- gsub("≤", "<=", x, fixed = TRUE)
  x <- gsub("≥", ">=", x, fixed = TRUE)
  
  x <- gsub("[[:space:]]+", "", x)
  x <- gsub(",", "", x, fixed = TRUE)
  
  missing_text <- c(
    "", "NA", "N/A", "NULL",
    "无法检出", "无法测出", "无法检测", "无法计算",
    "未检测", "未查", "空白", "-", "--", "/"
  )
  
  x[toupper(x) %in% toupper(missing_text)] <- NA_character_
  
  return(x)
}

# =========================================================
# 8. 定义 High、Median、Low 分类函数
# =========================================================
classify_value <- function(x, lower_limit, upper_limit) {
  
  x <- clean_value(x)
  
  # 提取符号：普通数字的符号为空字符串
  operator <- ifelse(
    grepl("^<=", x), "<=",
    ifelse(
      grepl("^>=", x), ">=",
      ifelse(
        grepl("^<", x), "<",
        ifelse(grepl("^>", x), ">", "")
      )
    )
  )
  
  # 删除 <、>、<=、>= 后提取数字
  numeric_value <- suppressWarnings(
    as.numeric(
      sub("^(<=|>=|<|>)", "", x)
    )
  )
  
  result <- rep("Missing", length(x))
  
  # 无法识别但并非缺失的文本
  result[!is.na(x) & is.na(numeric_value)] <- "Uncertain"
  
  # 普通数字
  normal_index <- !is.na(numeric_value) & operator == ""
  
  result[normal_index & numeric_value < lower_limit] <- "Low"
  
  result[
    normal_index &
      numeric_value >= lower_limit &
      numeric_value <= upper_limit
  ] <- "Median"
  
  result[normal_index & numeric_value > upper_limit] <- "High"
  
  # 严格小于，例如 <21
  less_index <- !is.na(numeric_value) & operator == "<"
  
  result[less_index & numeric_value <= lower_limit] <- "Low"
  result[less_index & numeric_value > lower_limit] <- "Uncertain"
  
  # 小于等于，例如 <=0.5
  less_equal_index <- !is.na(numeric_value) & operator == "<="
  
  result[less_equal_index & numeric_value < lower_limit] <- "Low"
  result[less_equal_index & numeric_value >= lower_limit] <- "Uncertain"
  
  # 严格大于，例如 >180
  greater_index <- !is.na(numeric_value) & operator == ">"
  
  result[greater_index & numeric_value >= upper_limit] <- "High"
  result[greater_index & numeric_value < upper_limit] <- "Uncertain"
  
  # 大于等于，例如 >=180
  greater_equal_index <- !is.na(numeric_value) & operator == ">="
  
  result[greater_equal_index & numeric_value > upper_limit] <- "High"
  result[greater_equal_index & numeric_value <= upper_limit] <- "Uncertain"
  
  return(result)
}

# =========================================================
# 9. 生成每位患者的分类结果
# =========================================================
classification_data <- data_all %>%
  select(all_of(basic_columns))

for (i in seq_len(nrow(reference_ranges))) {
  
  indicator <- reference_ranges$指标名称[i]
  
  classification_data[[indicator]] <- classify_value(
    x = data_all[[indicator]],
    lower_limit = reference_ranges$下限[i],
    upper_limit = reference_ranges$上限[i]
  )
}

cat("\n患者分类已经完成。\n")

# =========================================================
# 10. 转换为长表
#
# 每一行表示：
# 一位患者 × 一个血检指标
# =========================================================
patient_list <- bind_rows(
  lapply(
    seq_len(nrow(reference_ranges)),
    function(i) {
      
      indicator <- reference_ranges$指标名称[i]
      
      data.frame(
        编号 = data_all$编号,
        姓名 = data_all$姓名,
        住院号 = data_all$住院号,
        中毒蛇种 = data_all$中毒蛇种,
        指标名称 = indicator,
        正常区间 = paste0(
          reference_ranges$下限[i],
          "–",
          reference_ranges$上限[i]
        ),
        原始检测值 = as.character(data_all[[indicator]]),
        分类 = classification_data[[indicator]],
        stringsAsFactors = FALSE
      )
    }
  )
)

# =========================================================
# 11. 定义统计函数
# =========================================================
summarise_hml <- function(data, group_columns) {
  
  data %>%
    group_by(across(all_of(group_columns))) %>%
    summarise(
      High = sum(分类 == "High", na.rm = TRUE),
      Median = sum(分类 == "Median", na.rm = TRUE),
      Low = sum(分类 == "Low", na.rm = TRUE),
      Missing = sum(分类 == "Missing", na.rm = TRUE),
      Uncertain = sum(分类 == "Uncertain", na.rm = TRUE),
      总患者数 = n(),
      .groups = "drop"
    ) %>%
    mutate(
      分类数量合计 = High + Median + Low + Missing + Uncertain,
      数量检查 = ifelse(
        分类数量合计 == 总患者数,
        "正确",
        "异常"
      )
    )
}

# =========================================================
# 12. 全部患者汇总统计
# =========================================================
summary_all <- summarise_hml(
  patient_list,
  c("指标名称", "正常区间")
) %>%
  mutate(
    指标排序 = match(
      指标名称,
      reference_ranges$指标名称
    )
  ) %>%
  arrange(指标排序) %>%
  select(-指标排序)

cat("\n================ 全部患者统计结果 ================\n")
print(summary_all)

# =========================================================
# 13. 各蛇种患者数量
# =========================================================
species_count <- data_all %>%
  count(
    中毒蛇种,
    name = "患者数量"
  ) %>%
  arrange(desc(患者数量))

cat("\n================ 各蛇种患者数量 ================\n")
print(species_count)

# =========================================================
# 14. 按蛇种统计每一个指标
# =========================================================
species_order_default <- c(
  "眼镜蛇",
  "五步蛇",
  "烙铁头",
  "银环蛇",
  "竹叶青",
  "未知",
  "未填写蛇种"
)

species_order <- c(
  species_order_default,
  setdiff(
    unique(data_all$中毒蛇种),
    species_order_default
  )
)

species_order <- species_order[
  species_order %in% unique(data_all$中毒蛇种)
]

summary_by_species <- summarise_hml(
  patient_list,
  c("中毒蛇种", "指标名称", "正常区间")
) %>%
  mutate(
    中毒蛇种 = factor(
      中毒蛇种,
      levels = species_order
    ),
    
    指标排序 = match(
      指标名称,
      reference_ranges$指标名称
    )
  ) %>%
  arrange(
    中毒蛇种,
    指标排序
  ) %>%
  select(-指标排序)

cat("\n================ 按蛇种分类统计结果 ================\n")
print(summary_by_species)

# =========================================================
# 15. 生成简洁版统计表
# =========================================================
summary_by_species_simple <- summary_by_species %>%
  select(
    中毒蛇种,
    指标名称,
    正常区间,
    High,
    Median,
    Low
  )

# =========================================================
# 16. 生成横向汇总表
#
# 每一个蛇种占一行
# =========================================================
summary_by_species_wide <- summary_by_species_simple %>%
  select(
    中毒蛇种,
    指标名称,
    High,
    Median,
    Low
  ) %>%
  pivot_wider(
    names_from = 指标名称,
    values_from = c(High, Median, Low),
    names_glue = "{指标名称}_{.value}"
  )

# =========================================================
# 17. 提取带有检测上下限符号的结果
# =========================================================
censored_values <- patient_list %>%
  mutate(
    清理后检测值 = clean_value(原始检测值)
  ) %>%
  filter(
    !is.na(清理后检测值),
    grepl("^(<=|>=|<|>)", 清理后检测值)
  ) %>%
  select(-清理后检测值)

cat(
  "\n带有检测上下限符号的结果数量：",
  nrow(censored_values),
  "\n"
)

# =========================================================
# 18. 提取无法明确分类的结果
# =========================================================
uncertain_values <- patient_list %>%
  filter(分类 == "Uncertain")

cat(
  "无法明确分类的结果数量：",
  nrow(uncertain_values),
  "\n"
)

if (nrow(uncertain_values) > 0) {
  cat("\n请人工检查以下无法明确分类的结果：\n")
  print(uncertain_values)
}

# =========================================================
# 19. 准备导出的工作表
# =========================================================
if (nrow(censored_values) == 0) {
  censored_values <- data.frame(
    检查结果 = "未发现带有检测上下限符号的结果。"
  )
}

if (nrow(uncertain_values) == 0) {
  uncertain_values <- data.frame(
    检查结果 = "未发现无法明确分类的结果。"
  )
}

sheet_list <- list(
  "原始关键指标" = data_all,
  "患者分类结果" = classification_data,
  "全部患者分类统计" = summary_all,
  "各蛇种患者数量" = species_count,
  "按蛇种分类数量统计" = summary_by_species,
  "按蛇种简洁统计" = summary_by_species_simple,
  "按蛇种横向汇总" = summary_by_species_wide,
  "分类患者名单" = patient_list,
  "检测上下限结果" = censored_values,
  "无法明确分类结果" = uncertain_values,
  "参考区间" = reference_ranges
)

# =========================================================
# 20. 创建并导出 Excel
# =========================================================
wb <- createWorkbook()

header_style <- createStyle(
  fontName = "Arial",
  fontSize = 11,
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  border = "TopBottomLeftRight"
)

for (sheet_name in names(sheet_list)) {
  
  sheet_data <- sheet_list[[sheet_name]]
  
  addWorksheet(
    wb,
    sheetName = sheet_name
  )
  
  writeData(
    wb,
    sheet = sheet_name,
    x = sheet_data
  )
  
  addStyle(
    wb,
    sheet = sheet_name,
    style = header_style,
    rows = 1,
    cols = seq_len(ncol(sheet_data)),
    gridExpand = TRUE
  )
  
  setColWidths(
    wb,
    sheet = sheet_name,
    cols = seq_len(ncol(sheet_data)),
    widths = "auto"
  )
  
  freezePane(
    wb,
    sheet = sheet_name,
    firstRow = TRUE
  )
}

saveWorkbook(
  wb,
  file = output_file,
  overwrite = TRUE
)

cat("\n=========================================================\n")
cat("High、Median、Low 分类统计已经完成。\n")
cat("已经同时生成全部患者统计和按蛇种分类统计。\n")
cat("结果文件已经成功导出至：\n")
cat(output_file, "\n")
cat("=========================================================\n")

# =========================================================
# 21. 保存当前脚本到文件
# =========================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/count_HML_per_key_indicator.R", useBytes = TRUE)
  cat("脚本已保存：/400T/guxiaoyang/count_HML_per_key_indicator.R\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}