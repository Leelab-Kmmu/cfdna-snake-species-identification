rm(list = ls())
graphics.off()

# =========================================================
# 1. 加载必要的 R 包
# =========================================================
pkgs <- c(
  "readxl",
  "dplyr",
  "stringr",
  "ggplot2",
  "ggrepel",
  "grid",
  "cowplot"
)

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(
      p,
      repos = "https://cloud.r-project.org"
    )
  }
}

library(readxl)
library(dplyr, warn.conflicts = FALSE)
library(stringr)
library(ggplot2)
library(ggrepel)
library(grid)
library(cowplot)

# =========================================================
# 2. 全局绘图参数
# =========================================================
# Liberation Sans 与 Windows Arial 度量兼容，粗/斜/粗斜变体在服务器上拼接整齐
plot_font <- "Liberation Sans"

POINT_SIZE <- 1.6
LABEL_SIZE <- 2.2
TITLE_SIZE <- 5.5
SUBTITLE_SIZE <- 5
AXIS_TITLE_SIZE <- 6
AXIS_TEXT_SIZE <- 7
BORDER_WIDTH <- 0.4

# =========================================================
# 3. 血检指标简称映射
# =========================================================
indicator_abbr_map <- list(
  "肌红蛋白(电化学发光法）" = "MYO",
  "间接胆红素" = "IBIL",
  "钾(HR)" = "K",
  "钠(HR)" = "Na",
  "血小板(HR)" = "PLT",
  "肌钙蛋白I（电化学发光法）" = "cTnI",
  "肌酸激酶同工酶" = "CK-MB",
  "纤维蛋白原(HR)" = "FIB",
  "管型（低倍视野）" = "CAST-M",
  "直接胆红素" = "DBIL",
  "总胆红素" = "TBIL",
  "总胆汁酸" = "TBA",
  "年龄" = "Age",
  "尿酸(HR)" = "UA",
  "丙氨酸氨基转移酶(HR)" = "ALT",
  "上皮细胞" = "EC",
  "电导率" = "Cond.",
  "氯(HR)" = "CL",
  "CK—MB占比" = "ck_mb/ck",
  "磷酸肌酸激酶(HR)" = "CK",
  "隐血(HR)" = "BLD",
  "酸碱度(HR)" = "PH",
  "谷丙比谷草" = "AST/ALT",
  "血红蛋白(HR)" = "HGB",
  "血小板压积" = "PCT",
  "血小板分布宽度" = "PDW",
  "葡萄糖(HR)" = "GLU",
  "胆碱酯酶" = "CHE",
  "肌酐" = "CREA",
  "结晶" = "X'TAL",
  "细菌" = "BACT",
  "红细胞平均体积(HR)" = "MCV",
  "红细胞压积(HR)" = "HCT",
  "红细胞分布宽度SD" = "RDW-SD",
  "红细胞分布宽度CV" = "RDW-CV",
  
  # 区分血常规与尿液指标
  "红细胞(HR)" = "RBC",
  "红细胞" = "RBC(UF)",
  "白细胞(HR)" = "WBC",
  "白细胞" = "WBC(UF)",
  
  "粘液丝" = "MUCUS",
  "类酵母细胞" = "YLC",
  "管型" = "CAST",
  "碳酸氢盐(总)" = "HCO3",
  "直胆/总胆" = "DBIL/TBIL",
  "白蛋白(HR)" = "ALB",
  "白球比" = "A/G",
  "病理管型" = "P.CAST",
  "球蛋白" = "GLB",
  "淋巴细胞比率" = "LYMPH%",
  "淋巴细胞数" = "LYMPH#",
  "活化部分凝血活酶时间(HR)" = "APTT",
  "比重(HR)" = "SG",
  "总钙(HR)" = "TCa",
  "总蛋白(HR)" = "TP",
  "平均血红蛋白量" = "MCH",
  "平均血红蛋白浓度" = "MCHC",
  "平均血小板体积" = "MPV",
  "尿蛋白(HR)" = "PRO",
  "尿素(HR)" = "UREA",
  "小圆上皮细胞" = "SRC",
  "天门冬氨酸氨基转移酶(HR)" = "AST",
  "大型血小板比率" = "P-LCR",
  "嗜酸性粒细胞比率" = "EO%",
  "嗜酸性粒细胞数" = "EO#",
  "嗜碱性粒细胞比率" = "BASO%",
  "嗜碱性粒细胞数" = "BASO#",
  "单核细胞比率" = "MONO%",
  "单核细胞数" = "MONO#",
  "凝血酶时间" = "TT",
  "凝血酶原百分率" = "PT-%",
  "凝血酶原时间(HR)" = "PT",
  "中性细胞比率" = "NEUT%",
  "中性细胞数" = "NEUT#",
  "α-羟丁酸脱氢酶(HR)" = "HBDH",
  "WBC(高倍视野)" = "WBC-M",
  "RBC(高倍视野)" = "RBC-M",
  "PT国际标准化比值" = "INR",
  "EC(高倍视野)" = "EC-M",
  "C-反应蛋白" = "CRP"
)

# =========================================================
# 4. 蛇种拉丁名映射
# =========================================================
snake_type_map <- list(
  "眼镜蛇" = "Naja atra",
  "五步蛇" = "Deinagkistrodon acutus",
  "烙铁头" = "Protobothrops mucrosquamatus",
  "银环蛇" = "Bungarus multicinctus",
  "竹叶青" = "Trimeresurus stejnegeri"
)

get_all_abbr <- function(chinese_name) {
  
  chinese_name_clean <- str_squish(
    as.character(chinese_name)
  )
  
  abbr <- indicator_abbr_map[[chinese_name_clean]]
  
  if (!is.null(abbr)) {
    return(abbr)
  }
  
  return(chinese_name_clean)
}

get_snake_en <- function(chinese_snake) {
  
  chinese_snake_clean <- str_squish(
    as.character(chinese_snake)
  )
  
  snake_en <- snake_type_map[[chinese_snake_clean]]
  
  if (!is.null(snake_en)) {
    return(snake_en)
  }
  
  return(chinese_snake_clean)
}

to_num <- function(x) {
  suppressWarnings(
    as.numeric(
      as.character(x)
    )
  )
}

# =========================================================
# 5. 路径设置（本地 Windows 路径）
# =========================================================
known_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_删列版.xlsx"

unknown_file <- "/400T/guxiaoyang/删除3名患者后_47未知病人血检项目数据.xlsx"

output_dir <- "/400T/guxiaoyang/47BloodTest_Volcano_ExternalValidation_Automatic"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

if (!file.exists(known_file)) {
  stop("找不到已知金标准数据文件：", known_file)
}

if (!file.exists(unknown_file)) {
  stop("找不到未知验证组数据文件：", unknown_file)
}

# =========================================================
# 6. 读取数据
# =========================================================
data_known <- read_excel(
  known_file,
  col_names = TRUE,
  col_types = NULL
)

data_unknown <- read_excel(
  unknown_file,
  col_names = TRUE,
  col_types = NULL
)

# 已知金标准组仅保留参与比较的三个蛇种
data_known <- data_known %>%
  filter(
    中毒蛇种 %in% c(
      "眼镜蛇",
      "五步蛇",
      "烙铁头"
    )
  )

# 未知组仅保留预测为眼镜蛇和五步蛇的患者
data_unknown <- data_unknown %>%
  filter(
    预测蛇种 %in% c(
      "眼镜蛇",
      "五步蛇"
    )
  )

# =========================================================
# 7. 清理缺失值
# =========================================================
replace_na <- function(df) {
  
  df[] <- lapply(
    df,
    function(x) {
      
      x <- as.character(x)
      
      x[x %in% c(
        "",
        "无法检出",
        "无法测出",
        "无法计算"
      )] <- NA
      
      x
    }
  )
  
  df
}

data_known <- replace_na(
  data_known
)

data_unknown <- replace_na(
  data_unknown
)

# =========================================================
# 8. 自动识别两个文件共有的数值型血检指标
# =========================================================
exclude_cols <- c(
  "姓名",
  "住院号",
  "住院次数",
  "编号",
  "中毒蛇种",
  "预测蛇种"
)

candidate_cols <- setdiff(
  intersect(
    names(data_known),
    names(data_unknown)
  ),
  exclude_cols
)

numeric_cols <- candidate_cols[
  sapply(
    candidate_cols,
    function(col) {
      
      known_num <- to_num(
        data_known[[col]]
      )
      
      unknown_num <- to_num(
        data_unknown[[col]]
      )
      
      any(
        !is.na(known_num)
      ) &&
        any(
          !is.na(unknown_num)
        )
    }
  )
]

data_known[numeric_cols] <- lapply(
  data_known[numeric_cols],
  to_num
)

data_unknown[numeric_cols] <- lapply(
  data_unknown[numeric_cols],
  to_num
)

cat("\n=========================================================\n")
cat("数据读取完成\n")
cat("=========================================================\n")
cat("已知金标准样本数：", nrow(data_known), "\n")
cat("未知验证组样本数：", nrow(data_unknown), "\n")
cat("候选数值型血检指标数：", length(numeric_cols), "\n")

# =========================================================
# 9. 定义三个比较组合
#
# FC 方向统一为：
#
# FC = Type2 / Type1
#
# 已知金标准：
# Type2 / Type1
#
# 外部验证：
# Type2 / Pred.Type1
# =========================================================
pair_map <- data.frame(
  Type1_CN = c(
    "眼镜蛇",
    "眼镜蛇",
    "五步蛇"
  ),
  
  Type2_CN = c(
    "烙铁头",
    "五步蛇",
    "烙铁头"
  ),
  
  External_Combination = c(
    "Pred.Naja atra vs Protobothrops mucrosquamatus",
    "Pred.Naja atra vs Deinagkistrodon acutus",
    "Pred.Deinagkistrodon acutus vs Protobothrops mucrosquamatus"
  ),
  
  Safe_File_Name = c(
    "Pred.Naja_atra_vs_Protobothrops_mucrosquamatus",
    "Pred.Naja_atra_vs_Deinagkistrodon_acutus",
    "Pred.Deinagkistrodon_acutus_vs_Protobothrops_mucrosquamatus"
  ),
  
  stringsAsFactors = FALSE
)

# =========================================================
# 10. 安全执行 Wilcoxon 检验及 FC 计算
# =========================================================
run_test <- function(
    type1_data,
    type2_data
) {
  
  type1_data <- na.omit(
    type1_data
  )
  
  type2_data <- na.omit(
    type2_data
  )
  
  n1 <- length(
    type1_data
  )
  
  n2 <- length(
    type2_data
  )
  
  empty_result <- data.frame(
    Sample_Size1 = n1,
    Sample_Size2 = n2,
    Mean_Type1 = NA_real_,
    Mean_Type2 = NA_real_,
    Fold_Change = NA_real_,
    log2FC = NA_real_,
    pValue = NA_real_,
    neg_log10p = NA_real_,
    Test_Status = "Excluded",
    Exclusion_Reason = "",
    stringsAsFactors = FALSE
  )
  
  if (
    n1 < 3 ||
    n2 < 3
  ) {
    
    empty_result$Exclusion_Reason <- paste0(
      "Insufficient samples: n1=",
      n1,
      ", n2=",
      n2
    )
    
    return(
      empty_result
    )
  }
  
  test_result <- tryCatch(
    wilcox.test(
      type1_data,
      type2_data,
      exact = FALSE
    ),
    error = function(e) NULL
  )
  
  if (
    is.null(
      test_result
    )
  ) {
    
    empty_result$Exclusion_Reason <-
      "Wilcoxon test failed"
    
    return(
      empty_result
    )
  }
  
  mean1 <- mean(
    type1_data
  )
  
  mean2 <- mean(
    type2_data
  )
  
  if (
    is.na(mean1) ||
    is.na(mean2) ||
    mean1 == 0
  ) {
    
    empty_result$Exclusion_Reason <-
      "FC cannot be calculated"
    
    return(
      empty_result
    )
  }
  
  fc <- mean2 / mean1
  
  if (
    !is.finite(fc) ||
    fc <= 0
  ) {
    
    empty_result$Exclusion_Reason <-
      "FC is not a finite positive value"
    
    return(
      empty_result
    )
  }
  
  p <- test_result$p.value
  
  data.frame(
    Sample_Size1 = n1,
    Sample_Size2 = n2,
    Mean_Type1 = mean1,
    Mean_Type2 = mean2,
    Fold_Change = fc,
    log2FC = log2(fc),
    pValue = p,
    neg_log10p = -log10(
      max(
        p,
        .Machine$double.xmin
      )
    ),
    Test_Status = "Test success",
    Exclusion_Reason = "",
    stringsAsFactors = FALSE
  )
}

# =========================================================
# 11. 每个指标自动完成两套检验
# =========================================================
results_list <- list()

row_index <- 1

for (col in numeric_cols) {
  
  for (i in seq_len(
    nrow(pair_map)
  )) {
    
    type1_cn <- pair_map$Type1_CN[i]
    
    type2_cn <- pair_map$Type2_CN[i]
    
    # -----------------------------------------------------
    # 已知金标准组比较
    # -----------------------------------------------------
    known_test <- run_test(
      data_known[[col]][
        data_known$中毒蛇种 == type1_cn
      ],
      data_known[[col]][
        data_known$中毒蛇种 == type2_cn
      ]
    )
    
    # -----------------------------------------------------
    # 外部验证组比较
    # -----------------------------------------------------
    external_test <- run_test(
      data_unknown[[col]][
        data_unknown$预测蛇种 == type1_cn
      ],
      data_known[[col]][
        data_known$中毒蛇种 == type2_cn
      ]
    )
    
    results_list[[row_index]] <- data.frame(
      Blood_Indicator_CN = col,
      Blood_Indicator_Abbr = get_all_abbr(col),
      
      Type1_CN = type1_cn,
      Type2_CN = type2_cn,
      
      External_Combination =
        pair_map$External_Combination[i],
      
      Safe_File_Name =
        pair_map$Safe_File_Name[i],
      
      Gold_Standard_Sample_Size1 =
        known_test$Sample_Size1,
      
      Gold_Standard_Sample_Size2 =
        known_test$Sample_Size2,
      
      Gold_Standard_Mean_Type1 =
        known_test$Mean_Type1,
      
      Gold_Standard_Mean_Type2 =
        known_test$Mean_Type2,
      
      Gold_Standard_FC =
        known_test$Fold_Change,
      
      Gold_Standard_log2FC =
        known_test$log2FC,
      
      Gold_Standard_pValue =
        known_test$pValue,
      
      Gold_Standard_Test_Status =
        known_test$Test_Status,
      
      Gold_Standard_Exclusion_Reason =
        known_test$Exclusion_Reason,
      
      External_Sample_Size1 =
        external_test$Sample_Size1,
      
      External_Sample_Size2 =
        external_test$Sample_Size2,
      
      External_Mean_Type1 =
        external_test$Mean_Type1,
      
      External_Mean_Type2 =
        external_test$Mean_Type2,
      
      ExternalValidation_FC =
        external_test$Fold_Change,
      
      ExternalValidation_log2FC =
        external_test$log2FC,
      
      ExternalValidation_pValue =
        external_test$pValue,
      
      ExternalValidation_neg_log10p =
        external_test$neg_log10p,
      
      External_Test_Status =
        external_test$Test_Status,
      
      External_Exclusion_Reason =
        external_test$Exclusion_Reason,
      
      stringsAsFactors = FALSE
    )
    
    row_index <- row_index + 1
  }
}

all_results <- bind_rows(
  results_list
)

# =========================================================
# 12. 仅保留两套检验都成功的指标并自动分类
# =========================================================
classified_results <- all_results %>%
  filter(
    Gold_Standard_Test_Status == "Test success",
    External_Test_Status == "Test success",
    is.finite(
      Gold_Standard_FC
    ),
    is.finite(
      ExternalValidation_FC
    ),
    Gold_Standard_FC > 0,
    ExternalValidation_FC > 0
  ) %>%
  mutate(
    FC_Classification = case_when(
      
      Gold_Standard_FC > 0.9 &
        Gold_Standard_FC < 1.1 &
        ExternalValidation_FC > 0.9 &
        ExternalValidation_FC < 1.1 ~
        "Similar",
      
      Gold_Standard_FC < 0.9 &
        ExternalValidation_FC < 0.9 ~
        "Consistent",
      
      Gold_Standard_FC > 1.1 &
        ExternalValidation_FC > 1.1 ~
        "Consistent",
      
      TRUE ~
        "Inconsistent"
    )
  )

excluded_results <- all_results %>%
  filter(
    Gold_Standard_Test_Status != "Test success" |
      External_Test_Status != "Test success"
  )

consistent_results <- classified_results %>%
  filter(
    FC_Classification == "Consistent"
  )

similar_results <- classified_results %>%
  filter(
    FC_Classification == "Similar"
  )

inconsistent_results <- classified_results %>%
  filter(
    FC_Classification == "Inconsistent"
  )

# =========================================================
# 13. 导出完整分类结果
# =========================================================
write.csv(
  all_results,
  file.path(
    output_dir,
    "01_All_Test_Results.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  excluded_results,
  file.path(
    output_dir,
    "02_Excluded_Indicators.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  classified_results,
  file.path(
    output_dir,
    "03_All_Automatically_Classified_Indicators.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  consistent_results,
  file.path(
    output_dir,
    "04_Consistent_Indicators.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  similar_results,
  file.path(
    output_dir,
    "05_Similar_Indicators.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  inconsistent_results,
  file.path(
    output_dir,
    "06_Inconsistent_Indicators.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# =========================================================
# 14. 每个比较组合分别导出三类结果
# =========================================================
for (i in seq_len(
  nrow(pair_map)
)) {
  
  combo <- pair_map$External_Combination[i]
  
  safe_name <- pair_map$Safe_File_Name[i]
  
  combo_all <- classified_results %>%
    filter(
      External_Combination == combo
    )
  
  combo_consistent <- combo_all %>%
    filter(
      FC_Classification == "Consistent"
    )
  
  combo_similar <- combo_all %>%
    filter(
      FC_Classification == "Similar"
    )
  
  combo_inconsistent <- combo_all %>%
    filter(
      FC_Classification == "Inconsistent"
    )
  
  write.csv(
    combo_all,
    file.path(
      output_dir,
      paste0(
        safe_name,
        "_All_Classified_Indicators.csv"
      )
    ),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
  
  write.csv(
    combo_consistent,
    file.path(
      output_dir,
      paste0(
        safe_name,
        "_Consistent_Indicators.csv"
      )
    ),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
  
  write.csv(
    combo_similar,
    file.path(
      output_dir,
      paste0(
        safe_name,
        "_Similar_Indicators.csv"
      )
    ),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
  
  write.csv(
    combo_inconsistent,
    file.path(
      output_dir,
      paste0(
        safe_name,
        "_Inconsistent_Indicators.csv"
      )
    ),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

# =========================================================
# 15. 控制台输出分类统计
# =========================================================
cat("\n=========================================================\n")
cat("自动分类完成\n")
cat("=========================================================\n")

cat(
  "两套检验同时成功并进入分类的总数：",
  nrow(classified_results),
  "\n"
)

cat(
  "一致性指标总数：",
  nrow(consistent_results),
  "\n"
)

cat(
  "相似性指标总数：",
  nrow(similar_results),
  "\n"
)

cat(
  "不一致性指标总数：",
  nrow(inconsistent_results),
  "\n"
)

cat(
  "被排除的组合 × 指标总数：",
  nrow(excluded_results),
  "\n"
)

cat("\n各比较组合的分类统计：\n")

print(
  classified_results %>%
    count(
      External_Combination,
      FC_Classification,
      name = "Indicator_Count"
    )
)

# =========================================================
# 16. 控制台逐行输出每个组合的三类指标
# =========================================================
print_indicator_names <- function(
    data,
    title_text
) {
  
  cat("\n---------------------------------------------------------\n")
  cat(title_text, "\n")
  cat("指标数量：", nrow(data), "\n")
  
  if (
    nrow(data) == 0
  ) {
    
    cat("指标名称：无\n")
    
  } else {
    
    cat("指标名称：\n")
    
    for (j in seq_len(
      nrow(data)
    )) {
      
      cat(
        j,
        ". ",
        data$Blood_Indicator_CN[j],
        " [",
        data$Blood_Indicator_Abbr[j],
        "]\n",
        sep = ""
      )
    }
  }
}

for (combo in pair_map$External_Combination) {
  
  combo_data <- classified_results %>%
    filter(
      External_Combination == combo
    )
  
  cat("\n#########################################################\n")
  cat("比较组合：", combo, "\n")
  cat("#########################################################\n")
  
  print_indicator_names(
    combo_data %>%
      filter(
        FC_Classification == "Consistent"
      ),
    "一致性指标"
  )
  
  print_indicator_names(
    combo_data %>%
      filter(
        FC_Classification == "Similar"
      ),
    "相似性指标"
  )
  
  print_indicator_names(
    combo_data %>%
      filter(
        FC_Classification == "Inconsistent"
      ),
    "不一致性指标"
  )
}

# =========================================================
# 17. 绘制三联图
# =========================================================
color_pal <- c(
  "Consistent" = "#2E8B57",
  "Similar" = "#FFD700",
  "Inconsistent" = "#808080"
)

plot_list <- list()

# 暂存每个面板的标题/副标题表达式，后面统一画在一行
title_exprs <- vector("list", nrow(pair_map))
sub_exprs   <- vector("list", nrow(pair_map))

for (i in seq_len(
  nrow(pair_map)
)) {
  
  type1_cn <- pair_map$Type1_CN[i]
  
  type2_cn <- pair_map$Type2_CN[i]
  
  combo <- pair_map$External_Combination[i]
  
  type1_en <- get_snake_en(
    type1_cn
  )
  
  type2_en <- get_snake_en(
    type2_cn
  )
  
  plot_data <- classified_results %>%
    filter(
      External_Combination == combo
    ) %>%
    filter(
      is.finite(
        ExternalValidation_log2FC
      ),
      is.finite(
        ExternalValidation_neg_log10p
      )
    )
  
  plot_title <- bquote(
    bold("Pred.") *
      bolditalic(.(type1_en)) ~
      bold("vs") ~
      bolditalic(.(type2_en))
  )
  
  subtitle_text <- bquote(
    bold("FC = ") *
      bolditalic(.(type2_en)) *
      bold(" / Pred.") *
      bolditalic(.(type1_en))
  )
  
  title_exprs[[i]] <- plot_title
  sub_exprs[[i]]   <- subtitle_text
  
  if (
    nrow(plot_data) == 0
  ) {
    
    blank_plot <- ggplot() +
      annotate(
        "text",
        x = 0,
        y = 0,
        label = "No successfully classified indicators",
        size = 4,
        family = plot_font
      ) +
      labs(
        x = "log2(Fold Change)",
        y = "-log10(Wilcoxon p-value)"
      ) +
      xlim(
        -1,
        1
      ) +
      ylim(
        -1,
        1
      ) +
      theme_bw() +
      theme(
        panel.grid = element_blank(),
        
        panel.border = element_rect(
          color = "black",
          linewidth = BORDER_WIDTH
        ),
        
        text = element_text(
          family = plot_font
        ),
        
        plot.title = element_text(
          hjust = 0.5,
          size = TITLE_SIZE,
          face = "bold"
        ),
        
        plot.subtitle = element_text(
          hjust = 0.5,
          size = SUBTITLE_SIZE,
          color = "darkblue",
          face = "bold"
        ),
        
        axis.title = element_text(
          size = AXIS_TITLE_SIZE,
          face = "bold"
        ),
        
        axis.text = element_text(
          size = AXIS_TEXT_SIZE
        )
      )
    
    plot_list[[i]] <- blank_plot
    
    next
  }
  
  plot_data$FC_Classification <- factor(
    plot_data$FC_Classification,
    levels = c(
      "Consistent",
      "Similar",
      "Inconsistent"
    )
  )
  
  max_abs_log2fc <- ceiling(
    max(
      abs(
        plot_data$ExternalValidation_log2FC
      ),
      na.rm = TRUE
    )
  )
  
  if (
    !is.finite(max_abs_log2fc) ||
    max_abs_log2fc < 1
  ) {
    
    max_abs_log2fc <- 1
  }
  
  max_neg_log10p <- ceiling(
    max(
      plot_data$ExternalValidation_neg_log10p,
      na.rm = TRUE
    )
  )
  
  if (
    !is.finite(max_neg_log10p) ||
    max_neg_log10p < 1
  ) {
    
    max_neg_log10p <- 1
  }
  
  p <- ggplot(
    plot_data,
    aes(
      x = ExternalValidation_log2FC,
      y = ExternalValidation_neg_log10p,
      color = FC_Classification,
      label = Blood_Indicator_Abbr
    )
  ) +
    geom_point(
      size = POINT_SIZE,
      alpha = 0.9
    ) +
    geom_text_repel(
      size = LABEL_SIZE,
      fontface = "bold",
      force = 3,
      max.overlaps = Inf,
      segment.color = "gray50",
      segment.size = 0.1,
      segment.alpha = 0.7,
      box.padding = unit(
        0.1,
        "lines"
      ),
      point.padding = unit(
        0.1,
        "lines"
      ),
      show.legend = FALSE
    ) +
    scale_color_manual(
      values = color_pal,
      limits = c(
        "Consistent",
        "Similar",
        "Inconsistent"
      ),
      drop = FALSE,
      name = "Consistency"
    ) +
    xlim(
      -max_abs_log2fc,
      max_abs_log2fc
    ) +
    ylim(
      0,
      max_neg_log10p + 0.2
    ) +
    labs(
      x = "log2(Fold Change)",
      y = "-log10(Wilcoxon p-value)"
    ) +
    theme_bw() +
    theme(
      panel.grid = element_blank(),
      
      panel.border = element_rect(
        color = "black",
        linewidth = BORDER_WIDTH
      ),
      
      text = element_text(
        family = plot_font
      ),
      
      plot.title = element_text(
        hjust = 0.5,
        size = TITLE_SIZE,
        face = "bold"
      ),
      
      plot.subtitle = element_text(
        hjust = 0.5,
        size = SUBTITLE_SIZE,
        color = "darkblue",
        face = "bold"
      ),
      
      axis.title = element_text(
        size = AXIS_TITLE_SIZE,
        face = "bold"
      ),
      
      axis.text = element_text(
        size = AXIS_TEXT_SIZE
      ),
      
      legend.position = "none",
      
      plot.margin = margin(
        t = 2,
        r = 2,
        b = 2,
        l = 2,
        unit = "pt"
      )
    )
  
  plot_list[[i]] <- p
}

# =========================================================
# 18. 生成底部公共图例
# =========================================================
legend_df <- data.frame(
  FC_Classification = factor(
    c(
      "Consistent",
      "Similar",
      "Inconsistent"
    ),
    levels = c(
      "Consistent",
      "Similar",
      "Inconsistent"
    )
  )
)

legend_common <- ggplot(
  legend_df,
  aes(
    x = 1,
    y = 1,
    color = FC_Classification
  )
) +
  geom_point(
    size = 2
  ) +
  scale_color_manual(
    values = color_pal,
    limits = c(
      "Consistent",
      "Similar",
      "Inconsistent"
    ),
    drop = FALSE,
    name = "Consistency"
  ) +
  theme_void() +
  theme(
    legend.position = "bottom",
    
    legend.direction = "horizontal",
    
    legend.key.width = unit(0.25, "cm"),
    
    legend.spacing.x = unit(0.1, "cm"),
    
    legend.title = element_text(
      size = 6,
      face = "bold",
      family = plot_font
    ),
    
    legend.text = element_text(
      size = 5,
      face = "bold",
      family = plot_font
    ),
    
    legend.margin = margin(
      t = 5,
      b = 5
    )
  )

legend_only <- cowplot::get_legend(
  legend_common
)

# =========================================================
# 19. 拼接三联图（标题单独一行，三个标题严格对齐）
# =========================================================
plot_row <- cowplot::plot_grid(
  plotlist = plot_list,
  ncol = 3,
  align = "h",
  axis = "tb"
)

# 每个标题格：上主标题、下副标题，两个文本的 y 坐标固定，保证三个标题严格同高
make_title_cell <- function(title_expr, sub_expr) {
  cowplot::ggdraw() +
    cowplot::draw_label(
      title_expr,
      x = 0.5, y = 0.70,
      hjust = 0.5, vjust = 0.5,
      size = TITLE_SIZE,
      fontface = "bold",
      fontfamily = plot_font
    ) +
    cowplot::draw_label(
      sub_expr,
      x = 0.5, y = 0.22,
      hjust = 0.5, vjust = 0.5,
      size = SUBTITLE_SIZE,
      fontface = "bold",
      color = "darkblue",
      fontfamily = plot_font
    )
}

title_row <- cowplot::plot_grid(
  make_title_cell(title_exprs[[1]], sub_exprs[[1]]),
  make_title_cell(title_exprs[[2]], sub_exprs[[2]]),
  make_title_cell(title_exprs[[3]], sub_exprs[[3]]),
  ncol = 3
)

final_plot <- cowplot::plot_grid(
  title_row,
  plot_row,
  legend_only,
  ncol = 1,
  rel_heights = c(
    0.10,
    1,
    0.07
  )
)

# =========================================================
# 20. 导出 PDF
# =========================================================
output_pdf <- file.path(
  output_dir,
  "Automatic_All_Classified_BloodTest_Indicators_ThreePanel.pdf"
)

suppressWarnings(
  ggsave(
    filename = output_pdf,
    plot = final_plot,
    width = 21,
    height = 9.9,
    units = "cm",
    device = cairo_pdf,
    bg = "white"
  )
)

cat("\n=========================================================\n")
cat("导出完成\n")
cat("=========================================================\n")
cat("✅ PDF 已保存：", output_pdf, "\n")
cat("✅ 全部 CSV 已保存至：", output_dir, "\n")

# =========================================================
# 22. 运行结束提示
# =========================================================
cat("脚本运行结束\n")