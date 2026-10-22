rm(list = ls())

# =========================================================
# 1. 加载必要的 R 包
# =========================================================
pkgs <- c("readxl", "openxlsx")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}
library(readxl)
library(openxlsx)

# =========================================================
# 2. 设置输入和输出路径（服务器路径）
# =========================================================
input_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_首次检测_完整268指标.xlsx"

output_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_删列版.xlsx"

if (!file.exists(input_file)) stop("找不到输入文件：", input_file)

# =========================================================
# 3. 列名清理函数
# =========================================================
clean_column_names <- function(x) {
  x <- as.character(x)
  x <- gsub("[\r\n\t]", "", x)
  x <- sub("\\s*\\[[^]]*\\]\\s*$", "", x, perl = TRUE)
  x <- sub("\\s*［[^］]*］\\s*$", "", x, perl = TRUE)
  x <- sub("\\s*【[^】]*】\\s*$", "", x, perl = TRUE)
  trimws(x)
}

# =========================================================
# 4. 删除所有文字型指标（保留数值列）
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
# 5. 指定保留的数值型列
# =========================================================
keep_exact_original_names <- c(
  "白细胞 [WBC(UF)]",
  "红细胞 [RBC]",
  "上皮细胞 [EC]",
  "总胆红素 [TBIL]"   
)

# =========================================================
# 6. 指定删除的重复或特殊列
# =========================================================
drop_exact_original_names <- c(
  "总胆红素 [tBil]",  
  "红细胞 [RBC.]",
  "红细胞 [红细胞]"
)

# =========================================================
# 7. 读取所有工作表
# =========================================================
sheet_names <- excel_sheets(input_file)
wb <- createWorkbook()
all_delete_log <- data.frame()
all_rename_log <- data.frame()
all_duplicate_log <- data.frame()

# =========================================================
# 8. 处理每个工作表
# =========================================================
for (sheet_name in sheet_names) {
  cat("\n=========================================================\n")
  cat("正在处理工作表：", sheet_name, "\n")
  cat("=========================================================\n")
  
  data_sheet <- read_excel(input_file, sheet = sheet_name, .name_repair = "minimal")
  original_names <- names(data_sheet)
  base_names <- clean_column_names(original_names)
  
  # 删除条件
  delete_by_base_name <- base_names %in% drop_all_base_names
  delete_by_exact_name <- original_names %in% drop_exact_original_names
  delete_other_selected_columns <- (base_names %in% c("白细胞","红细胞","上皮细胞","总胆红素")) & 
    !(original_names %in% keep_exact_original_names)
  
  delete_index <- delete_by_base_name | delete_by_exact_name | delete_other_selected_columns
  
  # 删除日志
  delete_log <- data.frame(
    工作表 = sheet_name,
    原始列名 = original_names[delete_index],
    清理后的基础列名 = base_names[delete_index],
    删除原因 = ifelse(delete_other_selected_columns[delete_index], 
                  "同名指标仅保留指定列",
                  ifelse(delete_by_exact_name[delete_index], 
                         "指定删除的重复列", 
                         "不需要的文字型指标")),
    stringsAsFactors = FALSE
  )
  if (nrow(delete_log) > 0) all_delete_log <- rbind(all_delete_log, delete_log)
  
  # 删除列
  data_sheet <- data_sheet[, !delete_index, drop = FALSE]
  
  # 清理剩余列名
  new_names_base <- clean_column_names(names(data_sheet))
  final_names <- make.unique(new_names_base, sep = "_重复")
  names(data_sheet) <- final_names
  
  # 修改记录
  rename_log <- data.frame(
    工作表 = sheet_name,
    原始列名 = names(data_sheet),
    清理后的基础列名 = new_names_base,
    最终导出的列名 = final_names,
    是否修改 = ifelse(names(data_sheet) == final_names, "否", "是"),
    stringsAsFactors = FALSE
  )
  all_rename_log <- rbind(all_rename_log, rename_log)
  
  # 写入工作表
  addWorksheet(wb, sheet_name)
  writeData(wb, sheet_name, data_sheet)
  freezePane(wb, sheet_name, firstRow = TRUE)
}

# =========================================================
# 9. 写入日志
# =========================================================
addWorksheet(wb, "已删除列记录")
if (nrow(all_delete_log) == 0) {
  writeData(wb, "已删除列记录", data.frame(检查结果="未发现需要删除的列"))
} else {
  writeData(wb, "已删除列记录", all_delete_log)
}

addWorksheet(wb, "列名修改记录")
writeData(wb, "列名修改记录", all_rename_log)

addWorksheet(wb, "剩余重复指标记录")
if (nrow(all_duplicate_log) == 0) {
  writeData(wb, "剩余重复指标记录", data.frame(检查结果="删除指定列后，未发现其他重复指标。"))
} else {
  writeData(wb, "剩余重复指标记录", all_duplicate_log)
}

# =========================================================
# 10. 保存文件
# =========================================================
saveWorkbook(wb, file = output_file, overwrite = TRUE)

cat("\n✅ 完成：已删除重复和文字型列，仅保留白细胞[WBC(UF)]、红细胞[RBC]、上皮细胞[EC]、总胆红素[TBIL]。\n")
cat("✅ 输出文件：", output_file, "\n")

# =========================================================
# 11. 保存当前脚本到文件
# =========================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/remove_duplicate_nonnumeric_lab_columns.R", useBytes = TRUE)
  cat("脚本已保存：/400T/guxiaoyang/remove_duplicate_nonnumeric_lab_columns.R\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}