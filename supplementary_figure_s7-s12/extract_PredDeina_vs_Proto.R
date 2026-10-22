rm(list = ls())
library(readxl)
library(dplyr)

# ===================== 1. 路径配置（本地 Windows 路径） =====================
unknown_path <- "/400T/guxiaoyang/删除3名患者后_47未知病人血检项目数据.xlsx"
known_path <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_删列版.xlsx"
output_dir <- "/400T/guxiaoyang/PredDeina_vs_Proto_Indicator_Validation"

if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# ===================== 2. 读取数据 =====================
raw_unknown <- read_excel(unknown_path, .name_repair = "unique")
raw_known <- read_excel(known_path, .name_repair = "unique")

# 未知组：只取预测五步蛇
unknown_data <- raw_unknown %>% filter(预测蛇种 == "五步蛇")

# 已知组：只取五步蛇 + 烙铁头
known_data <- raw_known %>% filter(中毒蛇种 %in% c("五步蛇", "烙铁头"))

# ===================== 3. Pred.Deinagkistrodon acutus vs Protobothrops 血检指标 =====================

# 一致性指标（绿色） 31项
consistent_indicators <- c(
  "C-反应蛋白",
  "EC(高倍视野)",
  "PT国际标准化比值",
  "RBC(高倍视野)",
  "WBC(高倍视野)",
  "上皮细胞",
  "丙氨酸氨基转移酶(HR)",
  "中性细胞数",
  "凝血酶原时间(HR)",
  "凝血酶原百分率",
  "凝血酶时间",
  "单核细胞数",
  "嗜碱性粒细胞数",
  "嗜酸性粒细胞数",
  "嗜酸性粒细胞比率",
  "小圆上皮细胞",
  "尿酸(HR)",
  "总胆红素",
  "淋巴细胞比率",
  "电导率",
  "病理管型",
  "白细胞",
  "白细胞(HR)",
  "磷酸肌酸激酶(HR)",
  "红细胞",
  "结晶",
  "肌红蛋白(电化学发光法）",
  "肌钙蛋白I（电化学发光法）",
  "胆碱酯酶",
  "谷丙比谷草",
  "间接胆红素"
)

# 相似性指标（黄色） 27项
similar_indicators <- c(
  "α-羟丁酸脱氢酶(HR)",
  "单核细胞比率",
  "嗜碱性粒细胞比率",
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
  "直胆/总胆",
  "碳酸氢盐(总)",
  "红细胞分布宽度CV",
  "红细胞分布宽度SD",
  "红细胞平均体积(HR)",
  "葡萄糖(HR)",
  "血小板(HR)",
  "血小板分布宽度",
  "酸碱度(HR)",
  "钠(HR)",
  "钾(HR)"
)

# ===================== 4. 提取未知组数据 =====================
unknown_similar <- unknown_data %>%
  select(姓名, 住院号, 预测蛇种, all_of(similar_indicators)) %>%
  mutate(预测蛇种 = "Pred. Deinagkistrodon acutus")

unknown_consistent <- unknown_data %>%
  select(姓名, 住院号, 预测蛇种, all_of(consistent_indicators)) %>%
  mutate(预测蛇种 = "Pred. Deinagkistrodon acutus")

# ===================== 5. 提取已知组数据 =====================
known_similar <- known_data %>%
  select(姓名, 住院号, 中毒蛇种, all_of(similar_indicators)) %>%
  mutate(中毒蛇种 = case_when(
    中毒蛇种 == "五步蛇" ~ "Deinagkistrodon acutus",
    中毒蛇种 == "烙铁头" ~ "Protobothrops mucrosquamatus",
    TRUE ~ 中毒蛇种
  ))

known_consistent <- known_data %>%
  select(姓名, 住院号, 中毒蛇种, all_of(consistent_indicators)) %>%
  mutate(中毒蛇种 = case_when(
    中毒蛇种 == "五步蛇" ~ "Deinagkistrodon acutus",
    中毒蛇种 == "烙铁头" ~ "Protobothrops mucrosquamatus",
    TRUE ~ 中毒蛇种
  ))

# ===================== 6. 导出 CSV =====================
write.csv(unknown_similar,
          file.path(output_dir, "Pred_Deinagkistrodon_acutus_vs_Protobothrops_mucrosquamatus_未知组_相似性血检指标.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

write.csv(unknown_consistent,
          file.path(output_dir, "Pred_Deinagkistrodon_acutus_vs_Protobothrops_mucrosquamatus_未知组_一致性血检指标.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

write.csv(known_similar,
          file.path(output_dir, "Pred_Deinagkistrodon_acutus_vs_Protobothrops_mucrosquamatus_已知组_相似性血检指标.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

write.csv(known_consistent,
          file.path(output_dir, "Pred_Deinagkistrodon_acutus_vs_Protobothrops_mucrosquamatus_已知组_一致性血检指标.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# ===================== 7. 完成提示 =====================
cat("===================================================\n")
cat("✅ 分组：Pred. Deinagkistrodon acutus vs Protobothrops mucrosquamatus\n")
cat("   （预测五步蛇 vs 已知烙铁头）\n")
cat("✅ 文件夹：", output_dir, "\n\n")
cat("【未知组 - 只提取 Pred. Deinagkistrodon acutus】\n")
cat("✅ 文件1：Pred_Deinagkistrodon_acutus_vs_Protobothrops_mucrosquamatus_未知组_相似性血检指标.csv\n")
cat("   - Pred. Deinagkistrodon acutus | 相似性指标27项\n")
cat("✅ 文件2：Pred_Deinagkistrodon_acutus_vs_Protobothrops_mucrosquamatus_未知组_一致性血检指标.csv\n")
cat("   - Pred. Deinagkistrodon acutus | 一致性指标31项\n\n")
cat("【已知组 - 提取 Deinagkistrodon acutus + Protobothrops mucrosquamatus】\n")
cat("✅ 文件3：Pred_Deinagkistrodon_acutus_vs_Protobothrops_mucrosquamatus_已知组_相似性血检指标.csv\n")
cat("   - Deinagkistrodon acutus + Protobothrops mucrosquamatus | 相似性指标27项\n")
cat("✅ 文件4：Pred_Deinagkistrodon_acutus_vs_Protobothrops_mucrosquamatus_已知组_一致性血检指标.csv\n")
cat("   - Deinagkistrodon acutus + Protobothrops mucrosquamatus | 一致性指标31项\n")
cat("===================================================\n")

# ===================== 8. 保存当前脚本到文件 =====================
script_save_path <- file.path(output_dir, "extract_PredDeina_vs_Proto.R")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, script_save_path, useBytes = TRUE)
  cat("脚本已保存：", script_save_path, "\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}
