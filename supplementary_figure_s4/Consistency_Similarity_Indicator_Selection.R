rm(list = ls())
library(dplyr)
library(stringr)
library(readxl)


# ======================================================================
# 0. 中文编码设置
#
# 目的：
# 1. 尽量确保 RStudio 控制台按 UTF-8 显示中文；
# 2. CSV 写入 UTF-8 BOM，便于 Excel 正确识别中文；
# 3. 控制台逐行打印指标，避免超长中文字符串复制时出现乱码。
# ======================================================================

options(encoding = "UTF-8")

locale_candidates <- c(
  "zh_CN.UTF-8",
  "en_US.UTF-8",
  "C.UTF-8"
)

for (loc in locale_candidates) {
  locale_result <- tryCatch(
    Sys.setlocale("LC_CTYPE", loc),
    warning = function(w) NA_character_,
    error = function(e) NA_character_
  )
  
  if (!is.na(locale_result)) {
    break
  }
}

to_utf8 <- function(x) {
  enc2utf8(as.character(x))
}

# 使用 UTF-8 BOM 写出 CSV。
# 这样在 Excel 中直接双击打开时，中文列名和指标名称也更稳定。
# 【最终修复版：0警告 0报错 全R版本兼容】
write_utf8_bom_csv <- function(
    x,
    file,
    row.names = FALSE,
    fileEncoding = "UTF-8",
    ...
) {
  # 1. 先将数据框转为标准CSV文本（含列名）
  csv_text <- utils::capture.output(
    utils::write.table(
      x,
      sep = ",",
      row.names = row.names,
      col.names = TRUE,
      quote = TRUE,
      qmethod = "double",
      na = "",
      fileEncoding = fileEncoding,
      ...
    )
  )
  
  # 2. 合并为完整CSV字符串，转为UTF-8编码
  csv_full <- paste0(csv_text, collapse = "\n")
  csv_utf8 <- enc2utf8(csv_full)
  
  # 3. 二进制写入：先写UTF-8 BOM，再写CSV内容
  con <- file(file, open = "wb")
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeBin(charToRaw(csv_utf8), con)
  close(con)
}

# ======================================================================
# 1. 核心映射表
# ======================================================================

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
  "红细胞(HR)" = "RBC",
  "红细胞" = "RBC",
  "粘液丝" = "MUCUS",
  "类酵母细胞" = "YLC",
  "管型" = "CAST",
  "碳酸氢盐(总)" = "HCO3",
  "直胆/总胆" = "DBIL/TBIL",
  "白蛋白(HR)" = "ALB",
  "白细胞(HR)" = "WBC",
  "白细胞" = "WBC",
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
  "C-反应蛋白" = "CRP",
  "总胆汁酸" = "TBA"
)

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

# ======================================================================
# 2. 路径设置
# ======================================================================

known_data_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_删列版.xlsx"

external_data_file <- "/400T/guxiaoyang/删除3名患者后_47未知病人血检项目数据.xlsx"

output_dir <- "/400T/guxiaoyang/ExternalValidation_FC_Classification"

if (!dir.exists(output_dir)) {
  dir.create(
    output_dir,
    recursive = TRUE
  )
}

if (!file.exists(known_data_file)) {
  stop(
    "未找到已知金标准数据文件：",
    known_data_file
  )
}

if (!file.exists(external_data_file)) {
  stop(
    "未找到未知验证组数据文件：",
    external_data_file
  )
}

# ======================================================================
# 3. 读取并筛选原始数据
# ======================================================================

data_known <- read_excel(
  known_data_file,
  col_names = TRUE,
  col_types = NULL
)

data_external <- read_excel(
  external_data_file,
  col_names = TRUE,
  col_types = NULL
)


# 统一列名和字符内容编码为 UTF-8
names(data_known) <- to_utf8(
  names(data_known)
)

names(data_external) <- to_utf8(
  names(data_external)
)

data_known[] <- lapply(
  data_known,
  function(x) {
    if (is.character(x)) {
      return(
        to_utf8(x)
      )
    }
    
    return(x)
  }
)

data_external[] <- lapply(
  data_external,
  function(x) {
    if (is.character(x)) {
      return(
        to_utf8(x)
      )
    }
    
    return(x)
  }
)

# 已知金标准组：仅保留三个需要参与比较的蛇种
known_snake_types_cn <- c(
  "眼镜蛇",
  "五步蛇",
  "烙铁头"
)

data_known <- data_known[
  data_known$中毒蛇种 %in% known_snake_types_cn,
]

# 未知验证组：仅保留预测为眼镜蛇和五步蛇的患者
external_valid_types_cn <- c(
  "眼镜蛇",
  "五步蛇"
)

data_external <- data_external[
  data_external$预测蛇种 %in% external_valid_types_cn,
]

cat("\n")
cat("============================================================\n")
cat("数据读取完成\n")
cat("============================================================\n")
cat("已知金标准样本数：", nrow(data_known), "\n")
cat("未知验证组样本数：", nrow(data_external), "\n")

# ======================================================================
# 4. 清理缺失值
# ======================================================================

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
      
      return(x)
    }
  )
  
  return(df)
}

data_known <- replace_na(data_known)

data_external <- replace_na(data_external)

# ======================================================================
# 5. 识别两个文件共有的数值型血检指标
#
# 此处只进行初步识别。
# 是否能够进入最终分类，还需要按照每个比较组合分别检查样本数量。
# ======================================================================

excluded_columns <- c(
  "住院号",
  "住院次数",
  "编号",
  "中毒蛇种",
  "预测蛇种"
)

candidate_columns <- intersect(
  setdiff(
    colnames(data_known),
    excluded_columns
  ),
  setdiff(
    colnames(data_external),
    excluded_columns
  )
)

numeric_columns <- character()

for (col in candidate_columns) {
  
  known_num <- suppressWarnings(
    as.numeric(data_known[[col]])
  )
  
  external_num <- suppressWarnings(
    as.numeric(data_external[[col]])
  )
  
  # 两个文件中都至少存在一个数值，才作为候选指标
  if (
    sum(!is.na(known_num)) > 0 &&
    sum(!is.na(external_num)) > 0
  ) {
    
    data_known[[col]] <- known_num
    
    data_external[[col]] <- external_num
    
    numeric_columns <- c(
      numeric_columns,
      col
    )
  }
}

cat("两个文件共有的候选数值型指标数：", length(numeric_columns), "\n")

# ======================================================================
# 6. 定义三个比较组合
#
# FC 方向：
# FC = Type2 / Type1
#
# 金标准示例：
# Deinagkistrodon acutus / Naja atra
#
# 未知验证示例：
# Deinagkistrodon acutus / Pred.Naja atra
#
# 两套结果的方向一致，不需要取倒数。
# ======================================================================

pair_map <- data.frame(
  Type1_CN = c(
    "眼镜蛇",
    "眼镜蛇",
    "五步蛇"
  ),
  
  Type2_CN = c(
    "五步蛇",
    "烙铁头",
    "烙铁头"
  ),
  
  Snake_Combination = c(
    "Naja atra vs Deinagkistrodon acutus",
    "Naja atra vs Protobothrops mucrosquamatus",
    "Deinagkistrodon acutus vs Protobothrops mucrosquamatus"
  ),
  
  External_Combination = c(
    "Pred.Naja atra vs Deinagkistrodon acutus",
    "Pred.Naja atra vs Protobothrops mucrosquamatus",
    "Pred.Deinagkistrodon acutus vs Protobothrops mucrosquamatus"
  ),
  
  stringsAsFactors = FALSE
)

# ======================================================================
# 7. 自定义秩和检验函数
#
# 只有同时满足以下条件时，才标记为 Test success：
#
# 1. 两组有效样本量均 >= 3
# 2. Wilcoxon 秩和检验成功运行
# 3. 均值可以计算
# 4. FC 可以计算，并且为有限正数
# ======================================================================

run_wilcox_test <- function(
    type1_data,
    type2_data
) {
  
  type1_data <- type1_data[
    !is.na(type1_data)
  ]
  
  type2_data <- type2_data[
    !is.na(type2_data)
  ]
  
  n1 <- length(type1_data)
  
  n2 <- length(type2_data)
  
  p_val <- NA_real_
  
  mean1 <- NA_real_
  
  mean2 <- NA_real_
  
  fc <- NA_real_
  
  log2fc <- NA_real_
  
  neg_log10p <- NA_real_
  
  test_status <- "Excluded"
  
  exclusion_reason <- ""
  
  if (
    n1 < 3 ||
    n2 < 3
  ) {
    
    exclusion_reason <- paste0(
      "Insufficient samples: n1=",
      n1,
      ", n2=",
      n2
    )
    
  } else {
    
    wilcox_result <- tryCatch(
      {
        wilcox.test(
          type1_data,
          type2_data,
          exact = FALSE
        )
      },
      
      error = function(e) {
        return(NULL)
      }
    )
    
    if (is.null(wilcox_result)) {
      
      exclusion_reason <- "Wilcoxon test failed"
      
    } else {
      
      p_val <- wilcox_result$p.value
      
      mean1 <- mean(
        type1_data,
        na.rm = TRUE
      )
      
      mean2 <- mean(
        type2_data,
        na.rm = TRUE
      )
      
      if (
        is.na(mean1) ||
        is.na(mean2)
      ) {
        
        exclusion_reason <- "Mean cannot be calculated"
        
      } else if (
        mean1 == 0
      ) {
        
        exclusion_reason <- "FC cannot be calculated: mean1 = 0"
        
      } else {
        
        fc <- mean2 / mean1
        
        if (
          !is.finite(fc) ||
          fc <= 0
        ) {
          
          fc <- NA_real_
          
          exclusion_reason <- "FC is not a finite positive value"
          
        } else {
          
          log2fc <- log2(fc)
          
          if (
            !is.na(p_val) &&
            p_val > 0
          ) {
            
            neg_log10p <- -log10(p_val)
          }
          
          test_status <- "Test success"
          
          exclusion_reason <- ""
        }
      }
    }
  }
  
  return(
    data.frame(
      Sample_Size1 = n1,
      Sample_Size2 = n2,
      Mean_Type1 = mean1,
      Mean_Type2 = mean2,
      Fold_Change = fc,
      log2FC = log2fc,
      RankSumTest_pValue = p_val,
      neg_log10p = neg_log10p,
      Test_Status = test_status,
      Exclusion_Reason = exclusion_reason,
      stringsAsFactors = FALSE
    )
  )
}

# ======================================================================
# 8. 已知金标准组：三个组合分别做秩和检验
# ======================================================================

known_results_list <- list()

row_index <- 1

for (col in numeric_columns) {
  
  for (i in seq_len(nrow(pair_map))) {
    
    type1_cn <- pair_map$Type1_CN[i]
    
    type2_cn <- pair_map$Type2_CN[i]
    
    type1_data <- data_known[
      data_known$中毒蛇种 == type1_cn,
    ][[col]]
    
    type2_data <- data_known[
      data_known$中毒蛇种 == type2_cn,
    ][[col]]
    
    test_result <- run_wilcox_test(
      type1_data,
      type2_data
    )
    
    known_results_list[[row_index]] <- data.frame(
      Blood_Indicator_CN = col,
      Blood_Indicator_Abbr = get_all_abbr(col),
      Snake_Type1_CN = type1_cn,
      Snake_Type2_CN = type2_cn,
      Snake_Combination = pair_map$Snake_Combination[i],
      Sample_Size1 = test_result$Sample_Size1,
      Sample_Size2 = test_result$Sample_Size2,
      Mean_Type1 = test_result$Mean_Type1,
      Mean_Type2 = test_result$Mean_Type2,
      Fold_Change = test_result$Fold_Change,
      log2FC = test_result$log2FC,
      RankSumTest_pValue = test_result$RankSumTest_pValue,
      neg_log10p = test_result$neg_log10p,
      Test_Status = test_result$Test_Status,
      Exclusion_Reason = test_result$Exclusion_Reason,
      stringsAsFactors = FALSE
    )
    
    row_index <- row_index + 1
  }
}

known_results_df <- bind_rows(
  known_results_list
)

# ======================================================================
# 9. 未知验证组：三个组合分别做秩和检验
# ======================================================================

external_results_list <- list()

row_index <- 1

for (col in numeric_columns) {
  
  for (i in seq_len(nrow(pair_map))) {
    
    external_type_cn <- pair_map$Type1_CN[i]
    
    known_type_cn <- pair_map$Type2_CN[i]
    
    external_type_data <- data_external[
      data_external$预测蛇种 == external_type_cn,
    ][[col]]
    
    known_type_data <- data_known[
      data_known$中毒蛇种 == known_type_cn,
    ][[col]]
    
    test_result <- run_wilcox_test(
      external_type_data,
      known_type_data
    )
    
    external_results_list[[row_index]] <- data.frame(
      Blood_Indicator_CN = col,
      Blood_Indicator_Abbr = get_all_abbr(col),
      Unknown_Type_CN = external_type_cn,
      Known_Type_CN = known_type_cn,
      Snake_Combination = pair_map$Snake_Combination[i],
      External_Combination = pair_map$External_Combination[i],
      Sample_Size_Unknown = test_result$Sample_Size1,
      Sample_Size_Known = test_result$Sample_Size2,
      Mean_Unknown = test_result$Mean_Type1,
      Mean_Known = test_result$Mean_Type2,
      Fold_Change = test_result$Fold_Change,
      log2FC = test_result$log2FC,
      RankSumTest_pValue = test_result$RankSumTest_pValue,
      neg_log10p = test_result$neg_log10p,
      Test_Status = test_result$Test_Status,
      Exclusion_Reason = test_result$Exclusion_Reason,
      stringsAsFactors = FALSE
    )
    
    row_index <- row_index + 1
  }
}

external_results_df <- bind_rows(
  external_results_list
)

# ======================================================================
# 10. 导出两套完整的秩和检验结果
#
# 这两个文件包含成功和被排除的全部指标，便于检查。
# ======================================================================

write_utf8_bom_csv(
  known_results_df,
  file.path(
    output_dir,
    "01_Known_GoldStandard_All_Wilcoxon_Results.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write_utf8_bom_csv(
  external_results_df,
  file.path(
    output_dir,
    "02_ExternalValidation_All_Wilcoxon_Results.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# ======================================================================
# 11. 匹配两套结果
#
# 只以未知验证组结果为主体。
# ======================================================================

known_results_for_join <- known_results_df %>%
  transmute(
    Snake_Combination,
    Blood_Indicator_CN,
    
    Gold_Standard_Sample_Size1 = Sample_Size1,
    Gold_Standard_Sample_Size2 = Sample_Size2,
    
    Gold_Standard_Mean_Type1 = Mean_Type1,
    Gold_Standard_Mean_Type2 = Mean_Type2,
    
    Gold_Standard_FC = Fold_Change,
    Gold_Standard_log2FC = log2FC,
    
    Gold_Standard_pValue = RankSumTest_pValue,
    Gold_Standard_neg_log10p = neg_log10p,
    
    Gold_Standard_Test_Status = Test_Status,
    Gold_Standard_Exclusion_Reason = Exclusion_Reason
  )

matched_results <- external_results_df %>%
  left_join(
    known_results_for_join,
    by = c(
      "Snake_Combination",
      "Blood_Indicator_CN"
    )
  ) %>%
  mutate(
    ExternalValidation_FC = Fold_Change,
    
    Eligible_For_Classification =
      coalesce(
        Test_Status == "Test success",
        FALSE
      ) &
      coalesce(
        Gold_Standard_Test_Status == "Test success",
        FALSE
      ) &
      !is.na(ExternalValidation_FC) &
      !is.na(Gold_Standard_FC) &
      is.finite(ExternalValidation_FC) &
      is.finite(Gold_Standard_FC) &
      ExternalValidation_FC > 0 &
      Gold_Standard_FC > 0,
    
    Final_Exclusion_Reason = case_when(
      Eligible_For_Classification ~
        "",
      
      Test_Status != "Test success" ~
        paste0(
          "External validation excluded: ",
          Exclusion_Reason
        ),
      
      is.na(Gold_Standard_Test_Status) ~
        "Gold standard result missing",
      
      Gold_Standard_Test_Status != "Test success" ~
        paste0(
          "Gold standard excluded: ",
          Gold_Standard_Exclusion_Reason
        ),
      
      is.na(ExternalValidation_FC) ~
        "External validation FC missing",
      
      is.na(Gold_Standard_FC) ~
        "Gold standard FC missing",
      
      TRUE ~
        "Unable to classify"
    )
  )

# ======================================================================
# 12. 单独导出被排除的指标
#
# 这些指标不再进入一致性、相似性或不一致性分类。
# ======================================================================

excluded_before_classification <- matched_results %>%
  filter(
    !Eligible_For_Classification
  ) %>%
  arrange(
    factor(
      Snake_Combination,
      levels = pair_map$Snake_Combination
    ),
    Blood_Indicator_CN
  )

write_utf8_bom_csv(
  excluded_before_classification,
  file.path(
    output_dir,
    "03_Excluded_Before_FC_Classification.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# ======================================================================
# 13. 只保留两套秩和检验均成功且 FC 可计算的指标
#
# 这一步之后不会再出现“无法判断”。
# ======================================================================

successful_indicators <- matched_results %>%
  filter(
    Eligible_For_Classification
  ) %>%
  mutate(
    Gold_Standard_FC = round(
      Gold_Standard_FC,
      4
    ),
    
    ExternalValidation_FC = round(
      ExternalValidation_FC,
      4
    )
  )

# ======================================================================
# 14. 对成功完成两套秩和检验的指标进行分类
#
# 一致性：
# 两边 FC 均 < 0.9
# 或者两边 FC 均 > 1.1
#
# 相似性：
# 两边 FC 均严格处于 0.9–1.1 之间
# 即：FC > 0.9 且 FC < 1.1
# 不包含边界值 0.9 和 1.1
#
# 不一致性：
# 其余情况
# 包括任意一侧 FC 恰好等于 0.9 或 1.1 的情况
# ======================================================================

classified_indicators <- successful_indicators %>%
  mutate(
    FC_Classification = case_when(
      
      Gold_Standard_FC > 0.9 &
        Gold_Standard_FC < 1.1 &
        ExternalValidation_FC > 0.9 &
        ExternalValidation_FC < 1.1 ~
        "Similarity",
      
      Gold_Standard_FC < 0.9 &
        ExternalValidation_FC < 0.9 ~
        "Consistency",
      
      Gold_Standard_FC > 1.1 &
        ExternalValidation_FC > 1.1 ~
        "Consistency",
      
      TRUE ~
        "Inconsistency"
    ),
    
    FC_Classification_CN = case_when(
      FC_Classification == "Consistency" ~
        "一致性",
      
      FC_Classification == "Similarity" ~
        "相似性",
      
      TRUE ~
        "不一致性"
    )
  ) %>%
  transmute(
    Snake_Combination,
    External_Combination,
    
    Blood_Indicator_CN,
    Blood_Indicator_Abbr,
    
    Unknown_Type_CN,
    Known_Type_CN,
    
    Sample_Size_Unknown,
    Sample_Size_Known,
    
    Gold_Standard_Sample_Size1,
    Gold_Standard_Sample_Size2,
    
    Gold_Standard_FC,
    ExternalValidation_FC,
    
    Gold_Standard_log2FC,
    ExternalValidation_log2FC = log2FC,
    
    Gold_Standard_pValue,
    ExternalValidation_pValue = RankSumTest_pValue,
    
    Gold_Standard_neg_log10p,
    ExternalValidation_neg_log10p = neg_log10p,
    
    FC_Classification,
    FC_Classification_CN
  ) %>%
  arrange(
    factor(
      Snake_Combination,
      levels = pair_map$Snake_Combination
    ),
    
    factor(
      FC_Classification,
      levels = c(
        "Consistency",
        "Similarity",
        "Inconsistency"
      )
    ),
    
    Blood_Indicator_CN
  )

# ======================================================================
# 15. 导出所有成功完成两套秩和检验的指标
# ======================================================================

write_utf8_bom_csv(
  classified_indicators,
  file.path(
    output_dir,
    "04_All_Successfully_Classified_Indicators.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# ======================================================================
# 16. 分别筛选并导出三类指标
# ======================================================================

consistency_indicators <- classified_indicators %>%
  filter(
    FC_Classification == "Consistency"
  )

similarity_indicators <- classified_indicators %>%
  filter(
    FC_Classification == "Similarity"
  )

inconsistency_indicators <- classified_indicators %>%
  filter(
    FC_Classification == "Inconsistency"
  )

write_utf8_bom_csv(
  consistency_indicators,
  file.path(
    output_dir,
    "05_Consistency_Indicators.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write_utf8_bom_csv(
  similarity_indicators,
  file.path(
    output_dir,
    "06_Similarity_Indicators.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write_utf8_bom_csv(
  inconsistency_indicators,
  file.path(
    output_dir,
    "07_Inconsistency_Indicators.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# ======================================================================
# 17. 导出每一个未知验证组合的完整结果和分类结果
#
# 注意：
# Snake_Combination 仅作为内部匹配字段，用于与金标准结果对应。
# 面向用户展示、导出分组文件名和汇总统计时，统一使用：
# External_Combination
#
# 正确的未知验证组名称为：
# Pred.Naja atra vs Deinagkistrodon acutus
# Pred.Naja atra vs Protobothrops mucrosquamatus
# Pred.Deinagkistrodon acutus vs Protobothrops mucrosquamatus
# ======================================================================

for (combo in pair_map$External_Combination) {
  
  combo_data <- classified_indicators %>%
    filter(
      External_Combination == combo
    )
  
  safe_combo_name <- gsub(
    " ",
    "_",
    combo
  )
  
  write_utf8_bom_csv(
    combo_data,
    file.path(
      output_dir,
      paste0(
        safe_combo_name,
        "_All_Successfully_Classified_Indicators.csv"
      )
    ),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
  
  write_utf8_bom_csv(
    combo_data %>%
      filter(
        FC_Classification == "Consistency"
      ),
    file.path(
      output_dir,
      paste0(
        safe_combo_name,
        "_Consistency.csv"
      )
    ),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
  
  write_utf8_bom_csv(
    combo_data %>%
      filter(
        FC_Classification == "Similarity"
      ),
    file.path(
      output_dir,
      paste0(
        safe_combo_name,
        "_Similarity.csv"
      )
    ),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
  
  write_utf8_bom_csv(
    combo_data %>%
      filter(
        FC_Classification == "Inconsistency"
      ),
    file.path(
      output_dir,
      paste0(
        safe_combo_name,
        "_Inconsistency.csv"
      )
    ),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

# ======================================================================
# 18. 生成未知验证组合汇总统计
#
# 汇总表使用 External_Combination，避免显示为已知组之间的比较。
# ======================================================================

successful_summary <- classified_indicators %>%
  count(
    External_Combination,
    name = "Successfully_Classified_Indicator_Count"
  ) %>%
  arrange(
    factor(
      External_Combination,
      levels = pair_map$External_Combination
    )
  )

classification_summary <- classified_indicators %>%
  count(
    External_Combination,
    FC_Classification_CN,
    name = "Indicator_Count"
  ) %>%
  arrange(
    factor(
      External_Combination,
      levels = pair_map$External_Combination
    ),
    
    factor(
      FC_Classification_CN,
      levels = c(
        "一致性",
        "相似性",
        "不一致性"
      )
    )
  )

write_utf8_bom_csv(
  successful_summary,
  file.path(
    output_dir,
    "08_ExternalValidation_Successfully_Classified_Indicator_Summary.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write_utf8_bom_csv(
  classification_summary,
  file.path(
    output_dir,
    "09_ExternalValidation_FC_Classification_Summary.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# ======================================================================
# 19. 定义控制台打印函数
#
# 控制台逐行显示指标，避免把几十个中文指标拼接成一个超长字符串。
# 每一行均显式转换为 UTF-8，并使用 useBytes = TRUE 输出。
# ======================================================================

print_indicator_names <- function(
    data,
    title_text
) {
  
  writeLines(
    enc2utf8(
      c(
        "",
        "------------------------------------------------------------",
        title_text,
        paste0(
          "指标数量：",
          nrow(data)
        )
      )
    ),
    useBytes = TRUE
  )
  
  if (nrow(data) == 0) {
    
    writeLines(
      enc2utf8(
        "指标名称：无"
      ),
      useBytes = TRUE
    )
    
  } else {
    
    writeLines(
      enc2utf8(
        "指标名称："
      ),
      useBytes = TRUE
    )
    
    indicator_text <- paste0(
      seq_len(
        nrow(data)
      ),
      ". ",
      data$Blood_Indicator_CN,
      " [",
      data$Blood_Indicator_Abbr,
      "]"
    )
    
    writeLines(
      enc2utf8(
        indicator_text
      ),
      useBytes = TRUE
    )
  }
}

# ======================================================================
# 20. 控制台输出：使用正确的未知验证组合名称
# ======================================================================

cat("\n")
cat("============================================================\n")
cat("未知验证组 Fold Change 分类完成\n")
cat("============================================================\n")

cat("\n")
cat("两个文件共有的候选数值型指标数：", length(numeric_columns), "\n")

cat(
  "被排除的“未知验证组合 × 指标”数量：",
  nrow(excluded_before_classification),
  "\n"
)

cat(
  "成功进入分类的“未知验证组合 × 指标”总数：",
  nrow(classified_indicators),
  "\n"
)

cat(
  "成功进入分类的血检指标去重后总数：",
  length(
    unique(
      classified_indicators$Blood_Indicator_CN
    )
  ),
  "\n"
)

cat("\n")
cat("============================================================\n")
cat("各未知验证组合：成功完成两套秩和检验并进入分类的指标\n")
cat("============================================================\n")

for (combo in pair_map$External_Combination) {
  
  combo_data <- classified_indicators %>%
    filter(
      External_Combination == combo
    )
  
  print_indicator_names(
    combo_data,
    paste0(
      "未知验证组合：",
      combo
    )
  )
}

cat("\n")
cat("============================================================\n")
cat("各未知验证组合：一致性、相似性和不一致性指标明细\n")
cat("============================================================\n")

for (combo in pair_map$External_Combination) {
  
  cat("\n")
  cat("############################################################\n")
  cat("未知验证组合：", combo, "\n")
  cat("############################################################\n")
  
  combo_data <- classified_indicators %>%
    filter(
      External_Combination == combo
    )
  
  print_indicator_names(
    combo_data %>%
      filter(
        FC_Classification == "Consistency"
      ),
    "一致性指标"
  )
  
  print_indicator_names(
    combo_data %>%
      filter(
        FC_Classification == "Similarity"
      ),
    "相似性指标"
  )
  
  print_indicator_names(
    combo_data %>%
      filter(
        FC_Classification == "Inconsistency"
      ),
    "不一致性指标"
  )
}

cat("\n")
cat("============================================================\n")
cat("全部未知验证组合汇总\n")
cat("============================================================\n")

print(
  successful_summary
)

cat("\n")

print(
  classification_summary
)

cat("\n")
cat("输出目录：", output_dir, "\n")
cat("全部 CSV 文件已生成！\n")
