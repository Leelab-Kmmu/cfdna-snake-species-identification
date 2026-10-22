rm(list = ls())
graphics.off()

library(gridExtra)
library(grid)
library(gtable)
library(readxl)
library(dplyr)

# =========================================================
# 1. 输入路径与蛇种映射
# =========================================================
input_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_首次检测_关键指标_High_Median_Low_按蛇种统计.xlsx"

output_file <- "/400T/guxiaoyang/删除3名患者后_table_final_toxicity_type_reordered_normal.pdf"

if (!file.exists(input_file)) {
  stop("找不到输入文件：", input_file)
}

# 列顺序：Naja atra / Protobothrops / Deinagkistrodon / Trimeresurus / Bungarus / Unknown
species_cn  <- c("眼镜蛇", "烙铁头", "五步蛇", "竹叶青", "银环蛇", "未知", "未填写蛇种")
species_lat <- c(
  "Naja atra",
  "Protobothrops mucrosquamatus",
  "Deinagkistrodon acutus",
  "Trimeresurus stejnegeri",
  "Bungarus multicinctus",
  "Unknown",
  "Unknown"
)

# 本表只展示 6 个指标
indicators    <- c("CK", "CK-MB", "PT", "TT", "FIB", "APTT")
indicator_cn  <- c(
  "磷酸肌酸激酶(HR)",
  "肌酸激酶同工酶",
  "凝血酶原时间(HR)",
  "凝血酶时间",
  "纤维蛋白原(HR)",
  "活化部分凝血活酶时间(HR)"
)

# =========================================================
# 2. 读取统计数据
# =========================================================
summary_simple <- read_excel(input_file, sheet = "按蛇种简洁统计") %>%
  mutate(中毒蛇种 = as.character(中毒蛇种))

raw_info <- read_excel(input_file, sheet = "原始关键指标") %>%
  mutate(
    中毒蛇种 = as.character(中毒蛇种),
    中毒蛇种 = ifelse(
      is.na(中毒蛇种) | trimws(中毒蛇种) == "",
      "未填写蛇种",
      中毒蛇种
    )
  )

cat("统计表读取成功：", nrow(summary_simple), "行\n")
cat("原始信息表读取成功：", nrow(raw_info), "人\n")

# =========================================================
# 3. 辅助函数
# =========================================================
make_row <- function(name, values = rep("", 6)) {
  data.frame(
    V1 = name,
    V2 = values[1],
    V3 = values[2],
    V4 = values[3],
    V5 = values[4],
    V6 = values[5],
    V7 = values[6],
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

make_block <- function(name, values) {
  rbind(
    make_row(name),
    make_row("High",   values[1, ]),
    make_row("Normal", values[2, ]),
    make_row("Low",    values[3, ])
  )
}

# 0 显示为空字符串
blank_zero <- function(x) {
  ifelse(is.na(x) | x == 0, "", as.character(x))
}

# =========================================================
# 4. 基础临床信息（按蛇种自动计算）
# =========================================================
get_species_stats <- function(cn_name) {
  sub <- raw_info %>% filter(中毒蛇种 == cn_name)
  
  n <- nrow(sub)
  
  age_num <- suppressWarnings(as.numeric(sub$年龄))
  age_num <- age_num[!is.na(age_num)]
  
  if (length(age_num) == 0) {
    age_str <- ""
  } else if (length(age_num) == 1) {
    age_str <- as.character(round(age_num, 1))
  } else {
    age_str <- paste0(
      round(median(age_num), 1),
      "(",
      min(age_num),
      "-",
      max(age_num),
      ")"
    )
  }
  
  sex_chr  <- trimws(as.character(sub$性别))
  male_n   <- sum(grepl("男", sex_chr, fixed = TRUE) | toupper(sex_chr) == "M", na.rm = TRUE)
  female_n <- sum(grepl("女", sex_chr, fixed = TRUE) | toupper(sex_chr) == "F", na.rm = TRUE)
  
  list(n = n, age = age_str, male = male_n, female = female_n)
}

species_stats <- lapply(species_cn, get_species_stats)

cat("\n================ 各蛇种人数（自动统计） ================\n")
for (i in seq_along(species_cn)) {
  cat(
    species_cn[i], "(",
    ifelse(species_cn[i] %in% c("未知", "未填写蛇种"), "Unknown", species_lat[i]),
    "): ", species_stats[[i]]$n,
    "人\n"
  )
}

# Unknown 列 = 未知 + 未填写蛇种
unknown_stat <- list(
  n      = species_stats[[6]]$n + species_stats[[7]]$n,
  age    = ifelse(
    species_stats[[6]]$n > 0,
    species_stats[[6]]$age,
    species_stats[[7]]$age
  ),
  male   = species_stats[[6]]$male + species_stats[[7]]$male,
  female = species_stats[[6]]$female + species_stats[[7]]$female
)

age_vec    <- c(species_stats[[1]]$age, species_stats[[2]]$age, species_stats[[3]]$age,
                species_stats[[4]]$age, species_stats[[5]]$age, unknown_stat$age)
male_vec   <- c(species_stats[[1]]$male, species_stats[[2]]$male, species_stats[[3]]$male,
                species_stats[[4]]$male, species_stats[[5]]$male, unknown_stat$male)
female_vec <- c(species_stats[[1]]$female, species_stats[[2]]$female, species_stats[[3]]$female,
                species_stats[[4]]$female, species_stats[[5]]$female, unknown_stat$female)

# =========================================================
# 5. 血检指标数据（自动读取）
# =========================================================
get_hml <- function(indicator_name) {
  sub <- summary_simple %>%
    filter(指标名称 == indicator_name)
  
  mat <- matrix("", nrow = 3, ncol = 6)
  
  for (j in 1:6) {
    cn <- species_cn[j]
    
    rows_j <- sub %>% filter(中毒蛇种 == cn)
    
    if (cn == "未知") {
      rows_j <- sub %>% filter(中毒蛇种 %in% c("未知", "未填写蛇种"))
    }
    
    mat[1, j] <- blank_zero(sum(rows_j$High,   na.rm = TRUE))
    mat[2, j] <- blank_zero(sum(rows_j$Median, na.rm = TRUE))
    mat[3, j] <- blank_zero(sum(rows_j$Low,    na.rm = TRUE))
  }
  
  mat
}

blood_values <- lapply(indicator_cn, get_hml)
names(blood_values) <- indicators

# 每个蛇种的列合计（用于自动核对）
group_n <- c(
  species_stats[[1]]$n,
  species_stats[[2]]$n,
  species_stats[[3]]$n,
  species_stats[[4]]$n,
  species_stats[[5]]$n,
  unknown_stat$n
)

# =========================================================
# 6. 组装表格
# =========================================================
basic_rows <- rbind(
  make_row(
    "Type",
    c(
      "Cytotoxicity type",
      "Hematotoxicity type",
      "",
      "",
      "Neurotoxicity type",
      "Unknown"
    )
  ),
  make_row("Snake venom types", species_lat),
  make_row("Age(median/range)", age_vec),
  make_row("Sex"),
  make_row("Male",   blank_zero(male_vec)),
  make_row("Female", blank_zero(female_vec))
)

blood_rows <- do.call(
  rbind,
  lapply(
    indicators,
    function(x) make_block(x, blood_values[[x]])
  )
)

df <- rbind(
  basic_rows,
  blood_rows
)

stopifnot(
  nrow(df) == 30,
  ncol(df) == 7
)

# =========================================================
# 7. 自动核对：每个指标 High+Normal+Low 是否等于该蛇种人数
#
# 表格共 30 行：6 行基本信息 + 6 个指标块（每块 4 行）
# 各指标块表头行号：7、11、15、19、23、27（从 7 开始，步长 4）
# 每块的 High/Normal/Low 行 = 表头行 + 1 到 + 3
# =========================================================
indicator_rows <- seq(
  from = 7,
  by = 4,
  length.out = 6
)
names(indicator_rows) <- indicators

for (indicator in names(indicator_rows)) {
  
  r <- indicator_rows[indicator]
  
  x <- df[
    (r + 1):(r + 3),
    2:7,
    drop = FALSE
  ]
  
  x[x == ""] <- "0"
  
  total <- colSums(
    matrix(
      as.numeric(as.matrix(x)),
      nrow = 3
    )
  )
  
  if (!all(total == group_n)) {
    
    print(
      data.frame(
        Snake_species  = species_lat[1:6],
        Current_total  = total,
        Expected_total = group_n,
        stringsAsFactors = FALSE
      )
    )
    
    stop(
      "数据核对失败：请检查指标 ",
      indicator
    )
  }
}

cat(
  "✅ 数据核对完成：所有指标的 High + Normal + Low 均正确。\n"
)

# =========================================================
# 8. 设置表格样式
# =========================================================
yellow_rows <- which(
  df$V1 %in% c(
    "Type",
    "Snake venom types",
    "Sex",
    indicators
  )
)

fill <- rep(
  "white",
  nrow(df)
)

fill[yellow_rows] <- "#FFF9CC"

fontface <- rep(
  "plain",
  nrow(df)
)

fontface[yellow_rows] <- "bold"

theme <- ttheme_minimal(
  core = list(
    bg_params = list(
      fill = fill,
      col = NA
    ),
    fg_params = list(
      fontface = fontface,
      fontsize = 6,
      hjust = 0.5
    )
  ),
  colhead = list(
    bg_params = list(
      fill = "#FFF9CC",
      col = NA
    ),
    fg_params = list(
      fontface = "bold",
      fontsize = 6,
      hjust = 0.5
    )
  ),
  padding = unit(
    c(0.1, 0.1),
    "mm"
  )
)

# =========================================================
# 9. 生成表格并删除空白列标题行
# =========================================================
tbl <- tableGrob(
  df,
  rows = NULL,
  cols = rep("", ncol(df)),
  theme = theme
)

tbl <- tbl[-1, ]

# =========================================================
# 10. 设置蛇种名称字体
#
# 第 2–6 列：毒蛇拉丁学名加粗斜体
# 第 1 列和第 7 列：加粗正体
# Unknown 不斜体
# =========================================================
for (i in seq_along(tbl$grobs)) {
  
  row <- tbl$layout$t[i]
  col <- tbl$layout$l[i]
  
  if (
    tbl$layout$name[i] == "core-fg" &&
    row == 2
  ) {
    
    face <- if (
      col %in% 2:6
    ) {
      "bold.italic"
    } else {
      "bold"
    }
    
    tbl$grobs[[i]] <- editGrob(
      tbl$grobs[[i]],
      gp = gpar(
        fontface = face,
        fontsize = 6
      )
    )
  }
}

# =========================================================
# 11. 添加顶部、蛇种行下方和底部横线
# =========================================================
add_line <- function(tbl, row, y) {
  
  gtable_add_grob(
    tbl,
    segmentsGrob(
      x0 = 0,
      x1 = 1,
      y0 = y,
      y1 = y,
      gp = gpar(
        lwd = 1
      )
    ),
    t = row,
    b = row,
    l = 1,
    r = ncol(tbl),
    clip = "off"
  )
}

tbl <- add_line(
  tbl,
  row = 1,
  y = 1
)

tbl <- add_line(
  tbl,
  row = 2,
  y = 1
)

tbl <- add_line(
  tbl,
  row = nrow(tbl),
  y = 0
)

# =========================================================
# 12. 设置列宽和行高
# =========================================================
tbl$widths <- unit(
  sapply(
    df,
    function(x) {
      max(
        convertWidth(
          stringWidth(as.character(x)),
          "cm",
          valueOnly = TRUE
        )
      )
    }
  ) * 0.6,
  "cm"
)

tbl$heights <- unit(
  rep(
    0.4,
    nrow(tbl)
  ),
  "cm"
)

# =========================================================
# 13. 预览（仅交互环境）
# =========================================================
if (interactive()) {
  grid.newpage()
  grid.draw(tbl)
  cat(
    "✅ 表格已显示在预览窗口。\n"
  )
}

# =========================================================
# 14. 导出 A4 纵向 PDF
# =========================================================
cairo_pdf(
  output_file,
  width = 21 / 2.54,
  height = 29.7 / 2.54,
  family = "sans"
)

grid.draw(tbl)

dev.off()

cat(
  "✅ PDF 已导出：",
  output_file,
  "\n"
)

cat(
  "✅ 血检分类为 High、Normal、Low（Normal = 统计表中的 Median）。\n"
)

cat(
  "✅ 所有数字均自动读取自统计结果文件。\n"
)

# =========================================================
# 15. 保存当前脚本到文件
# =========================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/grouped_pathology_table.R", useBytes = TRUE)
  cat("脚本已保存：/400T/guxiaoyang/grouped_pathology_table.R\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}