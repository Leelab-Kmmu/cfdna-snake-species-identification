rm(list = ls())
graphics.off()

library(gridExtra)
library(grid)
library(gtable)
library(readxl)
library(dplyr)

# =========================================================
# 1. 基础设置
# =========================================================
table_font <- "sans"
save_path  <- "/400T/guxiaoyang"

# 输入：High/Median/Low 按蛇种统计结果（上一步生成）
input_file <- "/400T/guxiaoyang/删除3名患者后_100病人血检项目数据_首次检测_关键指标_High_Median_Low_按蛇种统计.xlsx"

full_path <- file.path(
  save_path,
  "删除3名患者后_table_14_sections_all_blood_tests_grouped.pdf"
)

# 蛇种显示顺序（拉丁学名）与中文名映射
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

indicators <- c(
  "FIB", "WBC", "PT", "RBC", "CK-MB", "CREA",
  "APTT", "CK", "INR", "HGB", "MYO", "TT"
)

# 指标中文名（与统计表中"指标名称"对应）
indicator_cn <- c(
  "纤维蛋白原(HR)", "白细胞(HR)", "凝血酶原时间(HR)", "红细胞(HR)",
  "肌酸激酶同工酶", "肌酐",
  "活化部分凝血活酶时间(HR)", "磷酸肌酸激酶(HR)", "PT国际标准化比值",
  "血红蛋白(HR)", "肌红蛋白", "凝血酶时间"
)

if (!file.exists(input_file)) {
  stop("找不到输入文件：", input_file)
}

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

# 0 显示为空字符串（与原版表格风格一致）
blank_zero <- function(x) {
  ifelse(is.na(x) | x == 0, "", as.character(x))
}

set_font <- function(tbl, row, cols, face) {
  for (i in seq_along(tbl$grobs)) {
    if (
      tbl$layout$name[i] == "core-fg" &&
      tbl$layout$t[i] == row &&
      tbl$layout$l[i] %in% cols
    ) {
      tbl$grobs[[i]] <- editGrob(
        tbl$grobs[[i]],
        gp = gpar(
          fontface = face,
          fontfamily = table_font,
          fontsize = 5.6
        )
      )
    }
  }
  tbl
}

add_line <- function(tbl, row, y) {
  gtable_add_grob(
    tbl,
    segmentsGrob(
      x0 = 0, y0 = y,
      x1 = 1, y1 = y,
      gp = gpar(lwd = 1)
    ),
    t = row,
    l = 1,
    b = row,
    r = ncol(tbl),
    clip = "off"
  )
}

draw_table <- function(tbl) {
  grid.newpage()
  grid.draw(tbl)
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
  
  sex_chr <- trimws(as.character(sub$性别))
  male_n   <- sum(grepl("男", sex_chr, fixed = TRUE) | toupper(sex_chr) == "M", na.rm = TRUE)
  female_n <- sum(grepl("女", sex_chr, fixed = TRUE) | toupper(sex_chr) == "F", na.rm = TRUE)
  
  list(
    n = n,
    age = age_str,
    male = male_n,
    female = female_n
  )
}

species_stats <- lapply(species_cn, get_species_stats)

# 每个蛇种的患者数（用于在终端核对）
cat("\n================ 各蛇种人数（自动统计） ================\n")
for (i in seq_along(species_cn)) {
  cat(
    species_cn[i], "(",
    ifelse(species_cn[i] %in% c("未知", "未填写蛇种"), "Unknown", species_lat[i]),
    "): ", species_stats[[i]]$n,
    "人\n"
  )
}

# 合并"未知"和"未填写蛇种"到同一列（对应表格中的 Unknown 列）
unknown_n <- species_stats[[6]]$n + species_stats[[7]]$n

age_vec <- c(
  species_stats[[1]]$age,
  species_stats[[2]]$age,
  species_stats[[3]]$age,
  species_stats[[4]]$age,
  species_stats[[5]]$age,
  ifelse(
    unknown_n > 0,
    get_species_stats("未知")$age,
    ""
  )
)

# 若"未填写蛇种"有人而"未知"没人，则用其统计
if (species_stats[[6]]$n == 0 && species_stats[[7]]$n > 0) {
  age_vec[6] <- species_stats[[7]]$age
}

male_vec <- c(
  species_stats[[1]]$male,
  species_stats[[2]]$male,
  species_stats[[3]]$male,
  species_stats[[4]]$male,
  species_stats[[5]]$male,
  species_stats[[6]]$male + species_stats[[7]]$male
)

female_vec <- c(
  species_stats[[1]]$female,
  species_stats[[2]]$female,
  species_stats[[3]]$female,
  species_stats[[4]]$female,
  species_stats[[5]]$female,
  species_stats[[6]]$female + species_stats[[7]]$female
)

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

# =========================================================
# 5. 血检指标数据（从统计表自动读取）
#
# 每个矩阵依次为：
# 第 1 行：High
# 第 2 行：Normal（对应统计表中的 Median）
# 第 3 行：Low
# =========================================================
get_hml <- function(indicator_name) {
  sub <- summary_simple %>%
    filter(指标名称 == indicator_name)
  
  mat <- matrix(
    "",
    nrow = 3,
    ncol = 6
  )
  
  for (j in seq_along(species_cn[1:6])) {
    cn <- species_cn[j]
    
    rows_j <- sub %>% filter(中毒蛇种 == cn)
    
    # "未知"列合并"未填写蛇种"
    if (cn == "未知") {
      rows_j <- sub %>% filter(中毒蛇种 %in% c("未知", "未填写蛇种"))
    }
    
    mat[1, j] <- blank_zero(sum(rows_j$High,   na.rm = TRUE))
    mat[2, j] <- blank_zero(sum(rows_j$Median, na.rm = TRUE))
    mat[3, j] <- blank_zero(sum(rows_j$Low,    na.rm = TRUE))
  }
  
  mat
}

blood_values <- lapply(
  indicator_cn,
  get_hml
)
names(blood_values) <- indicators

# =========================================================
# 6. 自动生成完整表格
# =========================================================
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
  length(indicators) == 12,
  nrow(df) == 54,
  ncol(df) == 7
)

cat("\n✅ 数据结构核对完成：12 个血检指标，54 行，7 列。\n")

# =========================================================
# 7. 表格样式
# =========================================================
header_bg <- "#FFF9CC"

group_rows <- which(
  df$V1 %in% c(
    "Type",
    "Snake venom types",
    "Sex",
    indicators
  )
)

fill_vec <- rep("white", nrow(df))
fill_vec[group_rows] <- header_bg

font_vec <- rep("plain", nrow(df))
font_vec[group_rows] <- "bold"

tt <- ttheme_minimal(
  core = list(
    bg_params = list(
      fill = fill_vec,
      col = NA
    ),
    fg_params = list(
      fontface = font_vec,
      fontfamily = table_font,
      hjust = 0.5,
      fontsize = 5.6
    )
  ),
  
  colhead = list(
    bg_params = list(
      fill = header_bg,
      col = NA
    ),
    fg_params = list(
      fontface = "bold",
      fontfamily = table_font,
      hjust = 0.5,
      fontsize = 5.6
    )
  ),
  
  padding = unit(
    c(0.08, 0.08),
    "mm"
  )
)

# =========================================================
# 8. 生成表格
# =========================================================
tbl <- tableGrob(
  df,
  theme = tt,
  rows = NULL,
  cols = rep("", ncol(df))
)

# 删除空白表头
tbl <- tbl[-1, ]

# 毒蛇拉丁学名：加粗斜体
tbl <- set_font(
  tbl,
  row = 2,
  cols = 2:6,
  face = "bold.italic"
)

# 第一列标题和 Unknown：加粗正体
tbl <- set_font(
  tbl,
  row = 2,
  cols = c(1, 7),
  face = "bold"
)

# 三线表横线
tbl <- add_line(tbl, row = 1,         y = 1)
tbl <- add_line(tbl, row = 2,         y = 1)
tbl <- add_line(tbl, row = nrow(tbl), y = 0)

# 列宽和行高
tbl$widths <- unit(
  c(2.65, 2.20, 3.65, 3.25, 3.15, 3.05, 2.20),
  "cm"
)

tbl$heights <- unit(
  rep(0.43, nrow(tbl)),
  "cm"
)

# =========================================================
# 9. 预览（仅交互环境；服务器无头环境自动跳过）
# =========================================================
if (interactive()) {
  draw_table(tbl)
  cat("\n✅ 表格已显示在预览窗口。\n")
  readline(
    prompt = "确认预览无误后，请按回车键继续导出 PDF："
  )
}

# =========================================================
# 10. 导出 A4 纵向 PDF
# =========================================================
if (!dir.exists(save_path)) {
  dir.create(
    save_path,
    recursive = TRUE
  )
}

cairo_pdf(
  filename = full_path,
  width = 8.27,
  height = 11.69,
  family = table_font
)

draw_table(tbl)

dev.off()

cat("\n✅ PDF 导出完成：", full_path, "\n")
cat("✅ 页面尺寸：A4 纵向。\n")
cat("✅ 血检分类为 High、Normal、Low（Normal = 统计表中的 Median）。\n")
cat("✅ 所有数字均自动读取自：\n")
cat("   ", input_file, "\n")

# =========================================================
# 11. 保存当前脚本到文件
# =========================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/pathology_table_12indicators_age_sex.R", useBytes = TRUE)
  cat("脚本已保存：/400T/guxiaoyang/pathology_table_12indicators_age_sex.R\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}