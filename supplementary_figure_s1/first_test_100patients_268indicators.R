rm(list = ls())

# =========================================================
# 1. 加载必要的 R 包
# =========================================================
pkgs <- c("readxl", "dplyr", "tidyr", "openxlsx")

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

library(readxl)
library(dplyr)
library(tidyr)
library(openxlsx)

# =========================================================
# 2. 设置输入和输出路径（服务器路径）
# =========================================================
# 原始血检数据
input_file <- "/400T/guxiaoyang/外三科毒蛇咬伤检验报告.xls"

# 患者基本信息模板（原102人，删除林文庭、龙顺香后实际为100人）
template_file <- "/400T/guxiaoyang/102病人血检项目数据常规.xlsx"

# 删除3名患者后，按照"名称 + 代码"去重得到的 268 个指标
unique_tests_file <- "/400T/guxiaoyang/删除3名患者后_去重血检指标列表.csv"

# 最终输出文件
output_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_首次检测_完整268指标.xlsx"

# 需要从数据中删除的患者姓名
exclude_names <- c("莫文军", "林文庭", "龙顺香")

# =========================================================
# 3. 检查输入文件是否存在
# =========================================================
if (!file.exists(input_file)) {
  stop("找不到原始血检数据：", input_file)
}

if (!file.exists(template_file)) {
  stop("找不到患者基本信息模板：", template_file)
}

if (!file.exists(unique_tests_file)) {
  stop("找不到去重指标列表：", unique_tests_file)
}

# =========================================================
# 4. 定义日期转换函数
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
# 5. 读取原始血检数据
# =========================================================
blood_data <- read_excel(
  path  = input_file,
  sheet = "SQL Results"
)

cat("原始血检记录总行数：", nrow(blood_data), "\n")

# =========================================================
# 6. 读取 268 个去重指标
# =========================================================
unique_tests <- read.csv(
  file             = unique_tests_file,
  stringsAsFactors = FALSE,
  check.names      = FALSE,
  fileEncoding     = "UTF-8-BOM"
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
  distinct(
    检验报告项目名称,
    检验报告项目代码,
    .keep_all = TRUE
  ) %>%
  mutate(
    # 同名但代码不同的指标必须保留为不同列
    指标唯一列名 = paste0(
      检验报告项目名称,
      " [",
      检验报告项目代码,
      "]"
    )
  )

cat("去重指标数量：", nrow(unique_tests), "\n")

if (nrow(unique_tests) != 268) {
  stop("去重指标数量不是 268，请检查去重指标列表。")
}

if (anyDuplicated(unique_tests$指标唯一列名) > 0) {
  stop("组合后的指标列名仍然存在重复，请检查去重指标列表。")
}

# =========================================================
# 7. 清理原始血检数据并删除指定患者
# =========================================================
blood_data <- blood_data %>%
  mutate(
    原始行号         = row_number(),
    住院ID号         = trimws(as.character(住院ID号)),
    姓名             = trimws(as.character(姓名)),
    住院号           = trimws(as.character(住院号)),
    住院次数         = trimws(as.character(住院次数)),
    检验报告项目名称 = trimws(as.character(检验报告项目名称)),
    检验报告项目代码 = trimws(as.character(检验报告项目代码)),
    检验结果值       = trimws(as.character(检验结果值)),
    检验日期_标准    = parse_test_datetime(检验日期)
  ) %>%
  filter(
    is.na(姓名) | !(姓名 %in% exclude_names)
  )

patient_count <- blood_data %>%
  filter(
    !is.na(住院ID号),
    住院ID号 != ""
  ) %>%
  distinct(住院ID号) %>%
  nrow()

cat("删除3名患者后的患者人数：", patient_count, "\n")

if (patient_count != 100) {
  stop("删除3名患者后的患者人数不是 100，请检查原始数据。")
}

# =========================================================
# 8. 检查是否存在无法识别的检验日期
# =========================================================
invalid_date_data <- blood_data %>%
  filter(
    !is.na(检验日期),
    trimws(as.character(检验日期)) != "",
    is.na(检验日期_标准)
  )

if (nrow(invalid_date_data) > 0) {
  
  cat("\n以下记录的检验日期无法识别：\n")
  
  print(
    invalid_date_data %>%
      select(
        姓名,
        住院ID号,
        住院号,
        检验报告项目名称,
        检验报告项目代码,
        检验日期
      ) %>%
      head(20)
  )
  
  stop("存在无法识别的检验日期。为确保筛选结果确实是第一次检测，请先检查上述记录。")
}

# =========================================================
# 9. 从原始记录中仅保留 268 个目标指标
# =========================================================
# 必须同时按照"项目名称 + 项目代码"匹配
blood_target <- blood_data %>%
  inner_join(
    unique_tests %>%
      select(
        检验报告项目名称,
        检验报告项目代码,
        指标唯一列名
      ),
    by = c(
      "检验报告项目名称",
      "检验报告项目代码"
    )
  )

cat("匹配 268 个目标指标后的记录数量：", nrow(blood_target), "\n")

# =========================================================
# 10. 每位患者每个指标仅保留第一次检测结果
# =========================================================
# 核心逻辑：
# 按"住院ID号 + 指标唯一列名"分组；
# 按检测日期升序排列；
# 每组仅保留时间最早的一条。
# =========================================================
first_test_long <- blood_target %>%
  filter(
    !is.na(住院ID号),
    住院ID号 != "",
    !is.na(检验日期_标准)
  ) %>%
  arrange(
    住院ID号,
    指标唯一列名,
    检验日期_标准,
    原始行号
  ) %>%
  group_by(
    住院ID号,
    指标唯一列名
  ) %>%
  slice(1) %>%
  ungroup()

cat("筛选后保留的首次检测记录数量：", nrow(first_test_long), "\n")

# =========================================================
# 11. 将首次检测长表转换为宽表
# =========================================================
lab_wide <- first_test_long %>%
  select(
    住院ID号,
    指标唯一列名,
    检验结果值
  ) %>%
  distinct(
    住院ID号,
    指标唯一列名,
    .keep_all = TRUE
  ) %>%
  pivot_wider(
    names_from  = 指标唯一列名,
    values_from = 检验结果值,
    values_fill = NA_character_
  )

# =========================================================
# 12. 补齐全部 268 个指标列
# =========================================================
# 如果某些指标没有任何患者检测，也仍然保留为空列
indicator_columns <- unique_tests$指标唯一列名

missing_indicator_columns <- setdiff(
  indicator_columns,
  names(lab_wide)
)

if (length(missing_indicator_columns) > 0) {
  
  for (col_name in missing_indicator_columns) {
    lab_wide[[col_name]] <- NA_character_
  }
}

cat("补充的全空指标列数量：", length(missing_indicator_columns), "\n")

# =========================================================
# 13. 读取模板中的患者基本信息
# =========================================================
# 模板只用于：
# 1. 保留中毒蛇种、年龄、性别、心电图、胸片等人工整理信息
# 2. 保持原来的患者排列顺序
#
# 模板不再用于决定血检指标列
# =========================================================
template_data <- read_excel(
  path  = template_file,
  sheet = 1
) %>%
  mutate(
    姓名     = trimws(as.character(姓名)),
    住院号   = trimws(as.character(住院号)),
    模板行号 = row_number()
  )

# 修正模板中已知的手工录入错误
template_data <- template_data %>%
  mutate(
    住院号 = ifelse(
      姓名 == "阳小英" & 住院号 == "194347",
      "194387",
      住院号
    ),
    
    姓名 = ifelse(
      姓名 == "曾士明" & 住院号 == "177992",
      "曾土明",
      姓名
    )
  )

# 从模板中删除林文庭、龙顺香（与血检数据删除名单保持一致）
template_rows_before <- nrow(template_data)
template_data <- template_data %>%
  filter(!(姓名 %in% c("林文庭", "龙顺香")))
cat("模板中删除2名患者：", template_rows_before, "→", nrow(template_data), "人\n")

# 模板前 10 列为患者基本信息
basic_columns <- names(template_data)[1:10]

template_patient_info <- template_data %>%
  select(
    all_of(basic_columns),
    模板行号
  )

cat("模板中的患者人数：", nrow(template_patient_info), "\n")

# =========================================================
# 14. 为模板中的患者匹配住院ID号
# =========================================================
# 使用"姓名 + 住院号"匹配原始数据中的住院ID号
patient_id_map <- blood_data %>%
  filter(
    !is.na(姓名),
    姓名 != "",
    !is.na(住院号),
    住院号 != "",
    !is.na(住院ID号),
    住院ID号 != ""
  ) %>%
  distinct(
    姓名,
    住院号,
    住院ID号
  )

template_patient_info <- template_patient_info %>%
  left_join(
    patient_id_map,
    by = c("姓名", "住院号")
  )

# 检查是否存在无法匹配的患者
unmatched_patients <- template_patient_info %>%
  filter(
    is.na(住院ID号),
    is.na(住院号) | 住院号 == "" | !is.na(住院号)
  )

if (nrow(unmatched_patients) > 0) {
  
  cat("\n模板中存在无法与原始血检数据匹配的患者：\n")
  
  print(
    unmatched_patients %>%
      select(
        姓名,
        住院号
      )
  )
  
  stop("患者无法完全匹配，请检查患者姓名或住院号。")
}

# =========================================================
# 15. 合并患者基本信息和首次检测血检结果
# =========================================================
# 指标顺序严格按照 268 个去重指标列表排列
# =========================================================
final_data <- template_patient_info %>%
  left_join(
    lab_wide,
    by = "住院ID号"
  ) %>%
  arrange(
    模板行号
  ) %>%
  select(
    all_of(basic_columns),
    all_of(indicator_columns)
  )

cat("\n最终表格患者人数：", nrow(final_data), "\n")
cat("最终表格基本信息列数量：", length(basic_columns), "\n")
cat("最终表格血检指标数量：", ncol(final_data) - length(basic_columns), "\n")
cat("最终表格总列数：", ncol(final_data), "\n")

# 强制检查最终输出结构
if (nrow(final_data) != 100) {
  stop("最终表格患者人数不是 100，请检查患者匹配逻辑。")
}

if ((ncol(final_data) - length(basic_columns)) != 268) {
  stop("最终表格血检指标数量不是 268，请检查指标列。")
}

# =========================================================
# 16. 查看最终结果
# =========================================================
# View(final_data)  # 仅 RStudio 交互环境可用，命令行运行请注释掉

# =========================================================
# 17. 导出普通 Excel 表格
# =========================================================
# 不设置颜色
# 不设置筛选按钮
# 不冻结任何行或列
# 不锁定横轴
# 不自动调整列宽
# =========================================================
write.xlsx(
  x         = final_data,
  file      = output_file,
  sheetName = "100病人首次血检数据",
  overwrite = TRUE
)

cat("\n普通 Excel 文件已经成功导出至：\n")
cat(output_file, "\n")

# =========================================================
# 18. 保存当前脚本到文件
# =========================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/first_test_100patients_268indicators.R", useBytes = TRUE)
  cat("脚本已保存：/400T/guxiaoyang/first_test_100patients_268indicators.R\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}