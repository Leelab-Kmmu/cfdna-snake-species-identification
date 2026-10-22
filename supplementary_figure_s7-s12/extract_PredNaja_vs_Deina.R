rm(list = ls())
library(readxl)
library(dplyr)

# ===================== 1. 路径配置（本地 Windows 路径） =====================
unknown_path <- "/400T/guxiaoyang/删除3名患者后_47未知病人血检项目数据.xlsx"
known_path <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_删列版.xlsx"
output_dir <- "/400T/guxiaoyang/PredNaja_vs_Deina_Indicator_Validation"

# 自动创建文件夹
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# ===================== 2. 读取数据 =====================
raw_unknown <- read_excel(unknown_path, .name_repair = "unique")
raw_known <- read_excel(known_path, .name_repair = "unique")

# 未知组：只取预测眼镜蛇
unknown_data <- raw_unknown %>% filter(预测蛇种 == "眼镜蛇")

# 已知组：只取眼镜蛇 + 五步蛇
known_data <- raw_known %>% filter(中毒蛇种 %in% c("眼镜蛇", "五步蛇"))

# ===================== 3. 指标列表（中文名称） =====================
# 一致性指标（绿色） 18项
consistent_indicators <- c(
  "C-反应蛋白", "PT国际标准化比值", "丙氨酸氨基转移酶(HR)",
  "凝血酶原时间(HR)", "凝血酶原百分率", "凝血酶时间",
  "嗜碱性粒细胞数", "嗜酸性粒细胞数",
  "嗜酸性粒细胞比率", "小圆上皮细胞", "总胆红素", "病理管型",
  "磷酸肌酸激酶(HR)", "管型", "管型（低倍视野）",
  "纤维蛋白原(HR)", "肌红蛋白(电化学发光法）", "间接胆红素"
)

# 相似性指标（黄色） 30项
similar_indicators <- c(
  "α-羟丁酸脱氢酶(HR)", "中性细胞比率",
  "单核细胞数", "尿素(HR)",
  "尿酸(HR)", "平均血小板体积", "平均血红蛋白浓度", "平均血红蛋白量",
  "总蛋白(HR)", "总钙(HR)", "比重(HR)", "氯(HR)",
  "活化部分凝血活酶时间(HR)", "白细胞(HR)", "白蛋白(HR)",
  "碳酸氢盐(总)", "红细胞(HR)", "红细胞分布宽度CV",
  "红细胞分布宽度SD", "红细胞压积(HR)", "红细胞平均体积(HR)",
  "肌酐", "胆碱酯酶", "葡萄糖(HR)", "血小板分布宽度",
  "血小板压积", "血红蛋白(HR)", "酸碱度(HR)", "钠(HR)",
  "钾(HR)"
)

# ===================== 4. 提取未知组数据 =====================
# 相似性指标
unknown_similar <- unknown_data %>%
  select(姓名, 住院号, 预测蛇种, all_of(similar_indicators)) %>%
  mutate(预测蛇种 = "Pred. Naja atra")

# 一致性指标
unknown_consistent <- unknown_data %>%
  select(姓名, 住院号, 预测蛇种, all_of(consistent_indicators)) %>%
  mutate(预测蛇种 = "Pred. Naja atra")

# ===================== 5. 提取已知组数据 =====================
# 相似性指标
known_similar <- known_data %>%
  select(姓名, 住院号, 中毒蛇种, all_of(similar_indicators)) %>%
  mutate(中毒蛇种 = case_when(
    中毒蛇种 == "眼镜蛇" ~ "Naja atra",
    中毒蛇种 == "五步蛇" ~ "Deinagkistrodon acutus",
    TRUE ~ 中毒蛇种
  ))

# 一致性指标
known_consistent <- known_data %>%
  select(姓名, 住院号, 中毒蛇种, all_of(consistent_indicators)) %>%
  mutate(中毒蛇种 = case_when(
    中毒蛇种 == "眼镜蛇" ~ "Naja atra",
    中毒蛇种 == "五步蛇" ~ "Deinagkistrodon acutus",
    TRUE ~ 中毒蛇种
  ))

# ===================== 6. 导出 CSV =====================
write.csv(unknown_similar,
          file.path(output_dir, "Pred_Naja_atra_vs_Deinagkistrodon_acutus_未知组_相似性血检指标.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

write.csv(unknown_consistent,
          file.path(output_dir, "Pred_Naja_atra_vs_Deinagkistrodon_acutus_未知组_一致性血检指标.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

write.csv(known_similar,
          file.path(output_dir, "Pred_Naja_atra_vs_Deinagkistrodon_acutus_已知组_相似性血检指标.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

write.csv(known_consistent,
          file.path(output_dir, "Pred_Naja_atra_vs_Deinagkistrodon_acutus_已知组_一致性血检指标.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# ===================== 7. 完成提示 =====================
cat("===================================================\n")
cat("✅ 分组：Pred. Naja atra vs Deinagkistrodon acutus（预测眼镜蛇 vs 已知五步蛇）\n")
cat("✅ 文件夹：", output_dir, "\n\n")
cat("【未知组 - 只提取 Pred. Naja atra】\n")
cat("✅ 文件1：Pred_Naja_atra_vs_Deinagkistrodon_acutus_未知组_相似性血检指标.csv\n")
cat("   - Pred. Naja atra | 相似性指标30项\n")
cat("✅ 文件2：Pred_Naja_atra_vs_Deinagkistrodon_acutus_未知组_一致性血检指标.csv\n")
cat("   - Pred. Naja atra | 一致性指标18项\n\n")
cat("【已知组 - 提取 Naja atra + Deinagkistrodon acutus】\n")
cat("✅ 文件3：Pred_Naja_atra_vs_Deinagkistrodon_acutus_已知组_相似性血检指标.csv\n")
cat("   - Naja atra（已知眼镜蛇） + Deinagkistrodon acutus（已知五步蛇） | 相似性指标30项\n")
cat("✅ 文件4：Pred_Naja_atra_vs_Deinagkistrodon_acutus_已知组_一致性血检指标.csv\n")
cat("   - Naja atra（已知眼镜蛇） + Deinagkistrodon acutus（已知五步蛇） | 一致性指标18项\n")
cat("===================================================\n")

# ===================== 8. 保存当前脚本到文件 =====================
script_save_path <- file.path(output_dir, "extract_PredNaja_vs_Deina.R")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, script_save_path, useBytes = TRUE)
  cat("脚本已保存：", script_save_path, "\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}
