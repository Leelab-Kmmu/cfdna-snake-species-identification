rm(list = ls())

# =========================================================
# 1. 加载必要的 R 包
# =========================================================
pkgs <- c("readxl", "openxlsx")

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(
      p,
      repos = "https://cloud.r-project.org"
    )
  }
}

library(readxl)
library(openxlsx)

# =========================================================
# 2. 设置输入和输出路径（服务器路径）
# =========================================================
input_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_首次检测_完整268指标.xlsx"

output_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据.xlsx"

if (!file.exists(input_file)) {
  stop("找不到输入文件：", input_file)
}

# =========================================================
# 3. 定义列名清理函数
#
# 示例：
# C-反应蛋白 [CRP]      → C-反应蛋白
# 白细胞(HR) [WBC]     → 白细胞(HR)
# CK—MB占比 [ck_mb/ck] → CK—MB占比
#
# 同时兼容：
# [CRP]
# ［CRP］
# 【CRP】
# =========================================================
clean_column_names <- function(x) {
  
  x <- as.character(x)
  
  # 删除换行符、制表符
  x <- gsub(
    "[\r\n\t]",
    "",
    x
  )
  
  # 删除末尾半角方括号及其中内容，例如 [CRP]
  x <- sub(
    "[[:space:]]*\\[[^]]*\\][[:space:]]*$",
    "",
    x,
    perl = TRUE
  )
  
  # 删除末尾全角方括号及其中内容，例如 ［CRP］
  x <- sub(
    "[[:space:]]*［[^］]*］[[:space:]]*$",
    "",
    x,
    perl = TRUE
  )
  
  # 删除末尾中文书名式方括号及其中内容，例如 【CRP】
  x <- sub(
    "[[:space:]]*【[^】]*】[[:space:]]*$",
    "",
    x,
    perl = TRUE
  )
  
  # 删除首尾空格
  x <- trimws(x)
  
  return(x)
}

# =========================================================
# 4. 读取工作表
# =========================================================
sheet_names <- excel_sheets(input_file)

cat("\n检测到工作表数量：", length(sheet_names), "\n")
cat("工作表名称：\n")
print(sheet_names)

# =========================================================
# 5. 创建新的 Excel 文件
# =========================================================
wb <- createWorkbook()

all_rename_log <- data.frame()

# =========================================================
# 6. 逐个处理工作表
# =========================================================
for (sheet_name in sheet_names) {
  
  cat("\n正在处理工作表：", sheet_name, "\n")
  
  data_sheet <- read_excel(
    path = input_file,
    sheet = sheet_name,
    .name_repair = "minimal"
  )
  
  old_names <- names(data_sheet)
  
  new_names <- clean_column_names(
    old_names
  )
  
  # -------------------------------------------------------
  # 检查是否仍存在未成功删除的方括号
  # -------------------------------------------------------
  remaining_brackets <- grep(
    "\\[[^]]*\\][[:space:]]*$|［[^］]*］[[:space:]]*$|【[^】]*】[[:space:]]*$",
    new_names,
    value = TRUE,
    perl = TRUE
  )
  
  if (length(remaining_brackets) > 0) {
    
    cat("\n仍然存在未处理成功的列名：\n")
    print(remaining_brackets)
    
    stop(
      "部分列名仍然包含末尾方括号，请检查。"
    )
  }
  
  # -------------------------------------------------------
  # 检查删除英文简称后是否出现重复列名
  # -------------------------------------------------------
  duplicate_table <- data.frame(
    原始列名 = old_names,
    清理后的基础列名 = new_names,
    stringsAsFactors = FALSE
  )
  
  duplicate_count <- table(
    duplicate_table$清理后的基础列名
  )
  
  duplicated_names <- names(
    duplicate_count[
      duplicate_count > 1
    ]
  )
  
  if (length(duplicated_names) > 0) {
    
    cat("\n=========================================================\n")
    cat("⚠️ 删除英文简称后发现重复的血检指标：\n")
    cat("=========================================================\n")
    
    duplicate_detail <- duplicate_table[
      duplicate_table$清理后的基础列名 %in% duplicated_names,
      ,
      drop = FALSE
    ]
    
    duplicate_summary <- data.frame(
      重复指标名称 = duplicated_names,
      重复次数 = as.integer(
        duplicate_count[
          duplicated_names
        ]
      ),
      stringsAsFactors = FALSE
    )
    
    cat("\n【重复指标汇总】\n")
    print(
      duplicate_summary,
      row.names = FALSE
    )
    
    cat("\n【重复指标对应的原始列名】\n")
    print(
      duplicate_detail,
      row.names = FALSE
    )
    
    cat(
      "\n程序将自动在重复列名后添加 _重复1、_重复2 等后缀，",
      "避免任何数据列丢失。\n",
      sep = ""
    )
    
    new_names <- make.unique(
      new_names,
      sep = "_重复"
    )
    
    duplicate_rename_result <- data.frame(
      原始列名 = old_names,
      最终导出的列名 = new_names,
      stringsAsFactors = FALSE
    )
    
    duplicate_rename_result <- duplicate_rename_result[
      duplicate_table$清理后的基础列名 %in% duplicated_names,
      ,
      drop = FALSE
    ]
    
    cat("\n【重复指标自动重命名结果】\n")
    print(
      duplicate_rename_result,
      row.names = FALSE
    )
    
    cat("=========================================================\n")
    
  } else {
    
    cat("\n✅ 删除英文简称后，没有发现重复的血检指标。\n")
  }
  
  # -------------------------------------------------------
  # 将清理后的列名写入数据框
  # -------------------------------------------------------
  names(data_sheet) <- new_names
  
  # -------------------------------------------------------
  # 保存所有列名修改记录
  # -------------------------------------------------------
  rename_log <- data.frame(
    工作表 = sheet_name,
    原始列名 = old_names,
    清理后的列名 = new_names,
    是否修改 = ifelse(
      old_names == new_names,
      "否",
      "是"
    ),
    stringsAsFactors = FALSE
  )
  
  all_rename_log <- rbind(
    all_rename_log,
    rename_log
  )
  
  # -------------------------------------------------------
  # 显示前 20 个列名的处理结果
  # -------------------------------------------------------
  cat("\n前 20 个列名处理结果：\n")
  
  print(
    head(
      rename_log[
        ,
        c(
          "原始列名",
          "清理后的列名"
        )
      ],
      20
    )
  )
  
  # -------------------------------------------------------
  # 写入新的工作表
  # -------------------------------------------------------
  addWorksheet(
    wb,
    sheetName = sheet_name
  )
  
  writeData(
    wb,
    sheet = sheet_name,
    x = data_sheet
  )
  
  freezePane(
    wb,
    sheet = sheet_name,
    firstRow = TRUE
  )
}

# =========================================================
# 7. 添加列名修改记录工作表
# =========================================================
addWorksheet(
  wb,
  sheetName = "列名修改记录"
)

writeData(
  wb,
  sheet = "列名修改记录",
  x = all_rename_log
)

freezePane(
  wb,
  sheet = "列名修改记录",
  firstRow = TRUE
)

# =========================================================
# 8. 保存结果
# =========================================================
saveWorkbook(
  wb,
  file = output_file,
  overwrite = TRUE
)

# =========================================================
# 9. 输出最终结果
# =========================================================
modified_count <- sum(
  all_rename_log$是否修改 == "是"
)

cat("\n=========================================================\n")
cat("✅ 列名清理完成。\n")
cat("✅ 成功修改的列名数量：", modified_count, "\n")
cat("✅ 原始数据内容未修改。\n")
cat("✅ 输出文件：\n")
cat(output_file, "\n")
cat("=========================================================\n")

# =========================================================
# 10. 保存当前脚本到文件
# =========================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/handle_duplicate_column_names.R", useBytes = TRUE)
  cat("脚本已保存：/400T/guxiaoyang/handle_duplicate_column_names.R\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}