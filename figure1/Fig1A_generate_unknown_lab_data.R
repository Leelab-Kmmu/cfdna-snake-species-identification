rm(list = ls())

# =========================================================
# 1. 加载必要的 R 包
# =========================================================
pkgs <- c("readxl", "dplyr", "openxlsx")

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(
      p,
      repos = "https://cloud.r-project.org"
    )
  }
}

library(readxl)
library(dplyr)
library(openxlsx)

# =========================================================
# 2. 设置输入和输出路径（服务器路径）
# =========================================================

# 原始 100 名患者血检数据（删除3名患者后）
input_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_首次检测_完整268指标.xlsx"

# 预测蛇种表格
# 该表格用于给每位未知患者添加“预测蛇种”
prediction_file <- "/400T/guxiaoyang/预测蛇种.xlsx"

# 清理后的 100 名患者完整血检数据
output_file_all <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_删列版.xlsx"

# 最终 47 名未知患者血检数据
# 保持原有未知患者顺序，并在“中毒蛇种”右侧添加“预测蛇种”
output_file_unknown <- "/400T/guxiaoyang/删除3名患者后_47未知病人血检项目数据.xlsx"

# 检查文件是否存在
if (!file.exists(input_file)) {
  stop("找不到输入文件：", input_file)
}

if (!file.exists(prediction_file)) {
  stop("找不到预测蛇种表格：", prediction_file)
}

# =========================================================
# 3. 定义列名清理函数
# =========================================================
clean_column_names <- function(x) {
  
  x <- as.character(x)
  
  x <- gsub(
    "[\r\n\t]",
    "",
    x
  )
  
  x <- sub(
    "[[:space:]]*\\[[^]]*\\][[:space:]]*$",
    "",
    x,
    perl = TRUE
  )
  
  x <- sub(
    "[[:space:]]*［[^］]*］[[:space:]]*$",
    "",
    x,
    perl = TRUE
  )
  
  x <- sub(
    "[[:space:]]*【[^】]*】[[:space:]]*$",
    "",
    x,
    perl = TRUE
  )
  
  trimws(x)
}

# =========================================================
# 4. 定义患者信息清理函数
# =========================================================

clean_patient_name <- function(x) {
  
  x <- as.character(x)
  
  x <- gsub(
    "　",
    " ",
    x,
    fixed = TRUE
  )
  
  trimws(x)
}

clean_hospital_id <- function(x) {
  
  x <- trimws(
    as.character(x)
  )
  
  x <- sub(
    "\\.0+$",
    "",
    x
  )
  
  x
}

make_patient_key <- function(patient_name, hospital_id) {
  
  paste0(
    clean_patient_name(patient_name),
    "___",
    clean_hospital_id(hospital_id)
  )
}

# =========================================================
# 5. 设置需要整体删除的文字型指标
# =========================================================
drop_all_base_names <- c(
  "一般细菌培养鉴定结果：",
  "亚胺培南",
  "哌拉西林/他唑巴坦",
  "多西环素",
  "头孢他啶",
  "头孢唑啉",
  "尿酸结晶",
  "左氧氟沙星",
  "性状",
  "氨曲南",
  "氨苄西林/舒巴坦",
  "氯霉素",
  "环丙沙星",
  "米诺环素",
  "粘液",
  "粘液丝",
  "细菌",
  "美罗培南",
  "血培养鉴定结果：",
  "血液",
  "颗粒管型",
  "颜色"
)

# =========================================================
# 6. 设置同名指标中需要保留的指定原始列
# =========================================================
keep_exact_original_names <- c(
  "白细胞 [WBC(UF)]",
  "红细胞 [RBC]",
  "上皮细胞 [EC]",
  "总胆红素 [TBIL]"
)

# =========================================================
# 7. 设置需要执行“同名列中仅保留指定列”的指标
# =========================================================
selective_keep_base_names <- c(
  "白细胞",
  "红细胞",
  "上皮细胞",
  "总胆红素"
)

# =========================================================
# 8. 设置额外需要精确删除的原始列
# =========================================================
drop_exact_original_names <- c(
  "总胆红素 [tBil]",
  "红细胞 [RBC.]",
  "红细胞 [红细胞]",
  "上皮细胞 [SP]",
  "上皮细胞 [U2000]"
)

# =========================================================
# 9. 读取原始表格中的全部工作表
# =========================================================
sheet_names <- excel_sheets(
  input_file
)

cat("\n检测到工作表数量：", length(sheet_names), "\n")
cat("工作表名称：\n")
print(sheet_names)

# =========================================================
# 10. 创建完整数据 Excel 工作簿
# =========================================================
wb_all <- createWorkbook()

all_delete_log <- data.frame()
all_rename_log <- data.frame()
all_duplicate_log <- data.frame()

processed_main_data <- NULL
processed_main_sheet_name <- NULL

# =========================================================
# 11. 遍历每个工作表并清理数据
# =========================================================
for (sheet_name in sheet_names) {
  
  cat("\n=========================================================\n")
  cat("正在处理工作表：", sheet_name, "\n")
  cat("=========================================================\n")
  
  data_sheet <- read_excel(
    path = input_file,
    sheet = sheet_name,
    .name_repair = "minimal"
  )
  
  original_names <- names(
    data_sheet
  )
  
  base_names <- clean_column_names(
    original_names
  )
  
  delete_by_base_name <- (
    base_names %in%
      drop_all_base_names
  )
  
  delete_by_exact_name <- (
    original_names %in%
      drop_exact_original_names
  )
  
  delete_other_selected_columns <- (
    base_names %in%
      selective_keep_base_names
  ) &
    !(
      original_names %in%
        keep_exact_original_names
    )
  
  delete_index <- (
    delete_by_base_name |
      delete_by_exact_name |
      delete_other_selected_columns
  )
  
  delete_reason <- ifelse(
    delete_other_selected_columns,
    "同名指标中仅保留指定列",
    ifelse(
      delete_by_exact_name,
      "指定删除的重复列",
      "不需要的文字型指标"
    )
  )
  
  delete_log <- data.frame(
    工作表 = sheet_name,
    原始列名 = original_names[delete_index],
    清理后的基础列名 = base_names[delete_index],
    删除原因 = delete_reason[delete_index],
    stringsAsFactors = FALSE
  )
  
  if (nrow(delete_log) > 0) {
    
    cat("\n【即将删除的列】\n")
    
    print(
      delete_log,
      row.names = FALSE
    )
    
    all_delete_log <- rbind(
      all_delete_log,
      delete_log
    )
    
  } else {
    
    cat("\n未发现需要删除的指定列。\n")
  }
  
  data_sheet <- data_sheet[
    ,
    !delete_index,
    drop = FALSE
  ]
  
  remaining_original_names <- names(
    data_sheet
  )
  
  cleaned_base_names <- clean_column_names(
    remaining_original_names
  )
  
  remaining_brackets <- grep(
    "\\[[^]]*\\][[:space:]]*$|［[^］]*］[[:space:]]*$|【[^】]*】[[:space:]]*$",
    cleaned_base_names,
    value = TRUE,
    perl = TRUE
  )
  
  if (length(remaining_brackets) > 0) {
    
    cat("\n仍然存在未成功清理的列名：\n")
    
    print(
      remaining_brackets
    )
    
    stop(
      "部分列名仍然包含末尾方括号，请检查。"
    )
  }
  
  duplicate_count <- table(
    cleaned_base_names
  )
  
  duplicated_names <- names(
    duplicate_count[
      duplicate_count > 1
    ]
  )
  
  if (length(duplicated_names) > 0) {
    
    duplicate_detail <- data.frame(
      工作表 = sheet_name,
      原始列名 = remaining_original_names[
        cleaned_base_names %in%
          duplicated_names
      ],
      清理后的基础列名 = cleaned_base_names[
        cleaned_base_names %in%
          duplicated_names
      ],
      stringsAsFactors = FALSE
    )
    
    cat("\n【删除指定列以后，仍然存在的重复指标】\n")
    
    print(
      duplicate_detail,
      row.names = FALSE
    )
    
    all_duplicate_log <- rbind(
      all_duplicate_log,
      duplicate_detail
    )
    
  } else {
    
    cat("\n✅ 删除指定列以后，没有发现其他重复指标。\n")
  }
  
  final_names <- make.unique(
    cleaned_base_names,
    sep = "_重复"
  )
  
  names(data_sheet) <- final_names
  
  rename_log <- data.frame(
    工作表 = sheet_name,
    原始列名 = remaining_original_names,
    清理后的基础列名 = cleaned_base_names,
    最终导出的列名 = final_names,
    是否修改 = ifelse(
      remaining_original_names == final_names,
      "否",
      "是"
    ),
    stringsAsFactors = FALSE
  )
  
  all_rename_log <- rbind(
    all_rename_log,
    rename_log
  )
  
  cat("\n【前 30 个保留列的列名处理结果】\n")
  
  print(
    head(
      rename_log,
      30
    ),
    row.names = FALSE
  )
  
  addWorksheet(
    wb_all,
    sheetName = sheet_name
  )
  
  writeData(
    wb_all,
    sheet = sheet_name,
    x = data_sheet
  )
  
  freezePane(
    wb_all,
    sheet = sheet_name,
    firstRow = TRUE
  )
  
  if (is.null(processed_main_data)) {
    
    processed_main_data <- data_sheet
    
    processed_main_sheet_name <- sheet_name
  }
}

# =========================================================
# 12. 将删除记录写入完整数据文件
# =========================================================
addWorksheet(
  wb_all,
  sheetName = "已删除列记录"
)

if (nrow(all_delete_log) == 0) {
  
  writeData(
    wb_all,
    sheet = "已删除列记录",
    x = data.frame(
      检查结果 = "未发现需要删除的指定列。"
    )
  )
  
} else {
  
  writeData(
    wb_all,
    sheet = "已删除列记录",
    x = all_delete_log
  )
}

# =========================================================
# 13. 将列名修改记录写入完整数据文件
# =========================================================
addWorksheet(
  wb_all,
  sheetName = "列名修改记录"
)

writeData(
  wb_all,
  sheet = "列名修改记录",
  x = all_rename_log
)

# =========================================================
# 14. 将剩余重复指标记录写入完整数据文件
# =========================================================
addWorksheet(
  wb_all,
  sheetName = "剩余重复指标记录"
)

if (nrow(all_duplicate_log) == 0) {
  
  writeData(
    wb_all,
    sheet = "剩余重复指标记录",
    x = data.frame(
      检查结果 = "删除指定列后，未发现其他重复指标。"
    )
  )
  
} else {
  
  writeData(
    wb_all,
    sheet = "剩余重复指标记录",
    x = all_duplicate_log
  )
}

# =========================================================
# 15. 保存清理后的 100 名患者完整数据
# =========================================================
saveWorkbook(
  wb_all,
  file = output_file_all,
  overwrite = TRUE
)

cat("\n=========================================================\n")
cat("✅ 100 名患者完整数据已经成功导出。\n")
cat("✅ 输出文件：\n")
cat(output_file_all, "\n")
cat("=========================================================\n")

# =========================================================
# 16. 根据“中毒蛇种”筛选未知蛇伤患者
# =========================================================
if (is.null(processed_main_data)) {
  
  stop(
    "未获得清理后的患者数据，请检查输入文件。"
  )
}

if (!("中毒蛇种" %in% names(processed_main_data))) {
  
  stop(
    "找不到“中毒蛇种”列，请检查输入文件。"
  )
}

snake_type_clean <- trimws(
  as.character(
    processed_main_data$中毒蛇种
  )
)

unknown_data <- processed_main_data[
  !is.na(snake_type_clean) &
    snake_type_clean == "未知",
  ,
  drop = FALSE
]

cat("\n=========================================================\n")
cat("未知蛇伤患者筛选结果：\n")
cat("筛选条件：中毒蛇种 == 未知\n")
cat("筛选出的患者人数：", nrow(unknown_data), "\n")
cat("=========================================================\n")

# =========================================================
# 17. 检查未知患者人数是否为 47
# =========================================================
if (nrow(unknown_data) != 47) {
  
  cat("\n⚠️ 筛选出的未知患者人数不是 47。\n")
  
  cat("\n当前“中毒蛇种”列中的分组情况：\n")
  
  print(
    table(
      snake_type_clean,
      useNA = "ifany"
    )
  )
  
  stop(
    "未知患者人数与预期不一致，请检查“中毒蛇种”列。"
  )
}

# =========================================================
# 18. 读取预测蛇种表格
# =========================================================
prediction_data <- read_excel(
  path = prediction_file,
  sheet = 1
)

# =========================================================
# 19. 检查两个表格中的必要列是否存在
# =========================================================
required_prediction_cols <- c(
  "姓名",
  "住院号",
  "预测蛇种"
)

required_unknown_cols <- c(
  "姓名",
  "住院号",
  "中毒蛇种"
)

missing_prediction_cols <- setdiff(
  required_prediction_cols,
  names(prediction_data)
)

missing_unknown_cols <- setdiff(
  required_unknown_cols,
  names(unknown_data)
)

if (length(missing_prediction_cols) > 0) {
  
  stop(
    "预测蛇种表格缺少以下必要列：",
    paste(
      missing_prediction_cols,
      collapse = "、"
    )
  )
}

if (length(missing_unknown_cols) > 0) {
  
  stop(
    "未知患者血检数据缺少以下必要列：",
    paste(
      missing_unknown_cols,
      collapse = "、"
    )
  )
}

# =========================================================
# 20. 清理姓名和住院号，并建立唯一匹配键
# =========================================================
prediction_data <- prediction_data %>%
  mutate(
    姓名 = clean_patient_name(姓名),
    住院号 = clean_hospital_id(住院号),
    预测蛇种 = trimws(as.character(预测蛇种)),
    匹配键 = make_patient_key(
      姓名,
      住院号
    )
  )

unknown_data <- unknown_data %>%
  mutate(
    姓名 = clean_patient_name(姓名),
    住院号 = clean_hospital_id(住院号),
    匹配键 = make_patient_key(
      姓名,
      住院号
    ),
    原始顺序 = seq_len(n())
  )

# =========================================================
# 21. 检查预测蛇种表格中的患者人数是否为 47
# =========================================================
if (nrow(prediction_data) != 47) {
  
  stop(
    "预测蛇种表格中的患者人数不是 47，请检查。当前人数：",
    nrow(prediction_data)
  )
}

# =========================================================
# 22. 检查姓名、住院号和预测蛇种是否存在空白
# =========================================================
invalid_prediction <- prediction_data %>%
  filter(
    is.na(姓名) |
      姓名 == "" |
      is.na(住院号) |
      住院号 == "" |
      is.na(预测蛇种) |
      预测蛇种 == ""
  )

invalid_unknown <- unknown_data %>%
  filter(
    is.na(姓名) |
      姓名 == "" |
      is.na(住院号) |
      住院号 == ""
  )

if (nrow(invalid_prediction) > 0) {
  
  cat("\n预测蛇种表格中存在姓名、住院号或预测蛇种为空的患者：\n")
  
  print(
    invalid_prediction %>%
      select(
        姓名,
        住院号,
        预测蛇种
      )
  )
  
  stop(
    "预测蛇种表格存在空白信息，请检查。"
  )
}

if (nrow(invalid_unknown) > 0) {
  
  cat("\n未知患者血检数据中存在姓名或住院号为空的患者：\n")
  
  print(
    invalid_unknown %>%
      select(
        姓名,
        住院号
      )
  )
  
  stop(
    "未知患者血检数据存在空白信息，请检查。"
  )
}

# =========================================================
# 23. 检查是否存在重复患者
# =========================================================
duplicate_prediction <- prediction_data %>%
  filter(
    duplicated(匹配键) |
      duplicated(
        匹配键,
        fromLast = TRUE
      )
  )

duplicate_unknown <- unknown_data %>%
  filter(
    duplicated(匹配键) |
      duplicated(
        匹配键,
        fromLast = TRUE
      )
  )

if (nrow(duplicate_prediction) > 0) {
  
  cat("\n预测蛇种表格中存在重复患者：\n")
  
  print(
    duplicate_prediction %>%
      select(
        姓名,
        住院号,
        预测蛇种
      )
  )
  
  stop(
    "预测蛇种表格存在重复患者，请检查。"
  )
}

if (nrow(duplicate_unknown) > 0) {
  
  cat("\n未知患者血检数据中存在重复患者：\n")
  
  print(
    duplicate_unknown %>%
      select(
        姓名,
        住院号
      )
  )
  
  stop(
    "未知患者血检数据存在重复患者，请检查。"
  )
}

# =========================================================
# 24. 检查两个表格中的患者是否完全一致
# =========================================================

missing_prediction <- unknown_data %>%
  filter(
    !匹配键 %in%
      prediction_data$匹配键
  ) %>%
  select(
    姓名,
    住院号
  )

extra_prediction <- prediction_data %>%
  filter(
    !匹配键 %in%
      unknown_data$匹配键
  ) %>%
  select(
    姓名,
    住院号,
    预测蛇种
  )

if (nrow(missing_prediction) > 0) {
  
  cat("\n以下未知患者未匹配到预测蛇种：\n")
  
  print(
    missing_prediction
  )
  
  stop(
    "存在未匹配到预测蛇种的患者，已停止导出。"
  )
}

if (nrow(extra_prediction) > 0) {
  
  cat("\n以下患者存在于预测蛇种表格，但未在未知患者血检数据中找到：\n")
  
  print(
    extra_prediction
  )
  
  stop(
    "预测蛇种表格和未知患者血检数据中的患者不完全一致，已停止导出。"
  )
}

# =========================================================
# 25. 在当前未知患者顺序基础上添加“预测蛇种”
# =========================================================

unknown_data <- unknown_data %>%
  select(
    -any_of(
      "预测蛇种"
    )
  )

prediction_for_merge <- prediction_data %>%
  select(
    匹配键,
    预测蛇种
  )

unknown_data_final <- unknown_data %>%
  left_join(
    prediction_for_merge,
    by = "匹配键"
  ) %>%
  arrange(
    原始顺序
  ) %>%
  select(
    -匹配键,
    -原始顺序
  ) %>%
  relocate(
    预测蛇种,
    .after = 中毒蛇种
  )

# =========================================================
# 26. 最终严格校验
# =========================================================

if (nrow(unknown_data_final) != 47) {
  
  stop(
    "添加预测蛇种后，患者人数不是 47，已停止导出。"
  )
}

if (any(
  is.na(unknown_data_final$预测蛇种) |
  trimws(
    as.character(
      unknown_data_final$预测蛇种
    )
  ) == ""
)) {
  
  stop(
    "添加预测蛇种后，仍然存在预测蛇种为空的患者，已停止导出。"
  )
}

original_patient_order <- make_patient_key(
  unknown_data$姓名,
  unknown_data$住院号
)

final_patient_order <- make_patient_key(
  unknown_data_final$姓名,
  unknown_data_final$住院号
)

if (!identical(
  original_patient_order,
  final_patient_order
)) {
  
  stop(
    "添加预测蛇种后，患者顺序发生变化，已停止导出。"
  )
}

cat("\n=========================================================\n")
cat("✅ 匹配检查通过。\n")
cat("✅ 未知患者人数：", nrow(unknown_data_final), "\n")
cat("✅ 患者顺序保持不变。\n")
cat("✅ 每名患者均已成功添加预测蛇种。\n")
cat("✅ “预测蛇种”列已插入“中毒蛇种”右侧。\n")
cat("=========================================================\n")

# =========================================================
# 27. 导出最终 47 名未知患者血检数据
# =========================================================
wb_unknown <- createWorkbook()

addWorksheet(
  wb_unknown,
  sheetName = "47未知病人血检数据"
)

writeData(
  wb_unknown,
  sheet = "47未知病人血检数据",
  x = unknown_data_final
)

freezePane(
  wb_unknown,
  sheet = "47未知病人血检数据",
  firstRow = TRUE
)

saveWorkbook(
  wb_unknown,
  file = output_file_unknown,
  overwrite = TRUE
)

# =========================================================
# 28. 输出最终结果
# =========================================================
cat("\n=========================================================\n")
cat("✅ 全部处理完成。\n")

cat("\n✅ 清理后的 100 名患者完整数据：\n")
cat(output_file_all, "\n")

cat("\n✅ 已添加预测蛇种的 47 名未知患者血检数据：\n")
cat(output_file_unknown, "\n")

cat("\n✅ 最终未知患者顺序保持不变。\n")
cat("✅ “预测蛇种”列位于“中毒蛇种”右侧。\n")
cat("=========================================================\n")

# =========================================================
# 29. 在 R 控制台中显示前 10 名患者的匹配结果
# =========================================================
cat("\n前 10 名未知患者的匹配结果：\n")

print(
  unknown_data_final %>%
    select(
      姓名,
      住院号,
      中毒蛇种,
      预测蛇种
    ) %>%
    head(10)
)

# =========================================================
# 30. 保存当前脚本到文件
# =========================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/generate_unknown_lab_data.R", useBytes = TRUE)
  cat("脚本已保存：/400T/guxiaoyang/generate_unknown_lab_data.R\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}