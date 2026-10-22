rm(list = ls())
library(readxl)
library(dplyr)

# ===================== 1. 路径配置（本地 Windows 路径） =====================
unknown_path <- "/400T/guxiaoyang/删除3名患者后_47未知病人血检项目数据.xlsx"
known_path <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_删列版.xlsx"
output_dir <- "/400T/guxiaoyang/PredNaja_vs_Proto_Indicator_Validation"

# 自动创建文件夹（已存在则跳过）
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# ===================== 2. 读取数据 =====================
# 未知数据：筛选预测蛇种为眼镜蛇（只取预测眼镜蛇）
raw_unknown <- read_excel(unknown_path, .name_repair = "unique")
unknown_data <- raw_unknown %>%
  filter(预测蛇种 == "眼镜蛇")

# 已知数据：筛选中毒蛇种为眼镜蛇 + 烙铁头
raw_known <- read_excel(known_path, .name_repair = "unique")
known_data <- raw_known %>%
  filter(中毒蛇种 %in% c("眼镜蛇", "烙铁头"))

# ===================== 3. Pred. Naja atra vs Protobothrops mucrosquamatus 专属血检指标 =====================

# 【一致性指标】绿色 - 24项
consistent_indicators <- c(
  "C-反应蛋白",
  "EC(高倍视野)",
  "WBC(高倍视野)",
  "上皮细胞",
  "丙氨酸氨基转移酶(HR)",
  "中性细胞数",
  "单核细胞数",
  "嗜碱性粒细胞数",
  "嗜酸性粒细胞比率",
  "小圆上皮细胞",
  "年龄",
  "总胆红素",
  "淋巴细胞比率",
  "电导率",
  "白细胞",
  "白细胞(HR)",
  "直胆/总胆",
  "管型",
  "管型（低倍视野）",
  "纤维蛋白原(HR)",
  "结晶",
  "肌红蛋白(电化学发光法）",
  "胆碱酯酶",
  "间接胆红素"
)

# 【相似性指标】黄色 - 32项
similar_indicators <- c(
  "PT国际标准化比值",
  "α-羟丁酸脱氢酶(HR)",
  "凝血酶原时间(HR)",
  "凝血酶原百分率",
  "凝血酶时间",
  "大型血小板比率",
  "尿素(HR)",
  "平均血小板体积",
  "平均血红蛋白浓度",
  "平均血红蛋白量",
  "总蛋白(HR)",
  "总钙(HR)",
  "比重(HR)",
  "氯(HR)",
  "活化部分凝血活酶时间(HR)",
  "球蛋白",
  "白球比",
  "白蛋白(HR)",
  "碳酸氢盐(总)",
  "红细胞分布宽度CV",
  "红细胞分布宽度SD",
  "红细胞压积(HR)",
  "红细胞平均体积(HR)",
  "肌酐",
  "葡萄糖(HR)",
  "血小板(HR)",
  "血小板分布宽度",
  "血小板压积",
  "血红蛋白(HR)",
  "酸碱度(HR)",
  "钠(HR)",
  "钾(HR)"
)

# ===================== 4. 检查指标列是否全部存在 =====================
# 如果 Excel 中存在列名不一致、括号不同或隐藏空格，会直接报出具体指标
required_indicators <- unique(c(
  consistent_indicators,
  similar_indicators
))

missing_unknown <- setdiff(required_indicators, colnames(raw_unknown))
missing_known <- setdiff(required_indicators, colnames(raw_known))

if (length(missing_unknown) > 0) {
  stop(
    "未知组 Excel 中缺少以下指标列：\n",
    paste(missing_unknown, collapse = "；")
  )
}

if (length(missing_known) > 0) {
  stop(
    "已知组 Excel 中缺少以下指标列：\n",
    paste(missing_known, collapse = "；")
  )
}

# ===================== 5. 提取未知组数据（只取预测眼镜蛇） =====================

# 未知组 - 相似性指标
unknown_similar <- unknown_data %>%
  select(
    姓名,
    住院号,
    预测蛇种,
    all_of(similar_indicators)
  ) %>%
  mutate(预测蛇种 = "Pred. Naja atra")

# 未知组 - 一致性指标
unknown_consistent <- unknown_data %>%
  select(
    姓名,
    住院号,
    预测蛇种,
    all_of(consistent_indicators)
  ) %>%
  mutate(预测蛇种 = "Pred. Naja atra")

# ===================== 6. 提取已知组数据（眼镜蛇 + 烙铁头） =====================

# 已知组 - 相似性指标
known_similar <- known_data %>%
  select(
    姓名,
    住院号,
    中毒蛇种,
    all_of(similar_indicators)
  ) %>%
  mutate(
    中毒蛇种 = case_when(
      中毒蛇种 == "眼镜蛇" ~ "Naja atra",
      中毒蛇种 == "烙铁头" ~ "Protobothrops mucrosquamatus",
      TRUE ~ 中毒蛇种
    )
  )

# 已知组 - 一致性指标
known_consistent <- known_data %>%
  select(
    姓名,
    住院号,
    中毒蛇种,
    all_of(consistent_indicators)
  ) %>%
  mutate(
    中毒蛇种 = case_when(
      中毒蛇种 == "眼镜蛇" ~ "Naja atra",
      中毒蛇种 == "烙铁头" ~ "Protobothrops mucrosquamatus",
      TRUE ~ 中毒蛇种
    )
  )

# ===================== 7. 分别导出 4 个文件 =====================

# 【未知组 - 相似性】
write.csv(
  unknown_similar,
  file.path(
    output_dir,
    "Pred_Naja_atra_vs_Protobothrops_mucrosquamatus_未知组_相似性血检指标.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 【未知组 - 一致性】
write.csv(
  unknown_consistent,
  file.path(
    output_dir,
    "Pred_Naja_atra_vs_Protobothrops_mucrosquamatus_未知组_一致性血检指标.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 【已知组 - 相似性】
write.csv(
  known_similar,
  file.path(
    output_dir,
    "Pred_Naja_atra_vs_Protobothrops_mucrosquamatus_已知组_相似性血检指标.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 【已知组 - 一致性】
write.csv(
  known_consistent,
  file.path(
    output_dir,
    "Pred_Naja_atra_vs_Protobothrops_mucrosquamatus_已知组_一致性血检指标.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# ===================== 8. 完成提示 =====================
cat("===================================================\n")
cat("✅ 分组：Pred. Naja atra vs Protobothrops mucrosquamatus\n")
cat("   （预测眼镜蛇 vs 已知烙铁头）\n")
cat("✅ 文件夹：", output_dir, "\n\n")

cat("【未知组 - 只提取 Pred. Naja atra】\n")
cat("✅ 文件1：Pred_Naja_atra_vs_Protobothrops_mucrosquamatus_未知组_相似性血检指标.csv\n")
cat("   - Pred. Naja atra | 相似性指标32项\n")

cat("✅ 文件2：Pred_Naja_atra_vs_Protobothrops_mucrosquamatus_未知组_一致性血检指标.csv\n")
cat("   - Pred. Naja atra | 一致性指标24项\n\n")

cat("【已知组 - 提取 Naja atra + Protobothrops mucrosquamatus】\n")
cat("✅ 文件3：Pred_Naja_atra_vs_Protobothrops_mucrosquamatus_已知组_相似性血检指标.csv\n")
cat("   - Naja atra + Protobothrops mucrosquamatus | 相似性指标32项\n")

cat("✅ 文件4：Pred_Naja_atra_vs_Protobothrops_mucrosquamatus_已知组_一致性血检指标.csv\n")
cat("   - Naja atra + Protobothrops mucrosquamatus | 一致性指标24项\n")

cat("===================================================\n")

# ===================== 9. 保存当前脚本到文件 =====================
script_save_path <- file.path(output_dir, "extract_PredNaja_vs_Proto.R")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, script_save_path, useBytes = TRUE)
  cat("脚本已保存：", script_save_path, "\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}