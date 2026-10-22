rm(list = ls())
library(readxl)
library(dplyr)
library(ggplot2)
library(ggtext)
library(patchwork)

# ============================================================
# 数据文件夹（服务器路径）
# ============================================================
data_dir <- "/400T/guxiaoyang"

# 输入文件（服务器上的实际文件名）
file_known   <- file.path(data_dir, "删除3名患者后_100病人血检项目数据_删列版.xlsx")
file_unknown <- file.path(data_dir, "删除3名患者后_47未知病人血检项目数据.xlsx")

# 输出文件
pdf_path   <- file.path(data_dir, "snake_heatmap_combined.pdf")
csv_known  <- file.path(data_dir, "Known_Results.csv")
csv_unknown <- file.path(data_dir, "Unknown_Results.csv")

# 检查输入文件是否存在
if (!file.exists(file_known))   stop("找不到已知组文件：", file_known)
if (!file.exists(file_unknown)) stop("找不到未知组文件：", file_unknown)

# ===================== 映射表 =====================
indicator_abbr_map <- c(
  "肌红蛋白(电化学发光法）" = "MYO", "间接胆红素" = "IBIL", "钾(HR)" = "K", "钠(HR)" = "Na",
  "血小板(HR)" = "PLT", "肌钙蛋白I（电化学发光法）" = "cTnI", "肌酸激酶同工酶" = "CK-MB",
  "纤维蛋白原(HR)" = "FIB", "管型（低倍视野）" = "CAST-M", "直接胆红素" = "DBIL",
  "总胆红素" = "TBIL", "总胆汁酸" = "TBA", "年龄" = "Age", "尿酸(HR)" = "UA",
  "丙氨酸氨基转移酶(HR)" = "ALT", "上皮细胞" = "EC", "电导率" = "Cond.", "氯(HR)" = "CL",
  "CK—MB占比" = "ck_mb/ck", "磷酸肌酸激酶(HR)" = "CK", "隐血(HR)" = "BLD",
  "酸碱度(HR)" = "PH", "谷丙比谷草" = "AST/ALT", "血红蛋白(HR)" = "HGB",
  "血小板压积" = "PCT", "血小板分布宽度" = "PDW", "葡萄糖(HR)" = "GLU",
  "胆碱酯酶" = "CHE", "肌酐" = "CREA", "结晶" = "X'TAL", "细菌" = "BACT",
  "红细胞平均体积(HR)" = "MCV", "红细胞压积(HR)" = "HCT", "红细胞分布宽度SD" = "RDW-SD",
  "红细胞分布宽度CV" = "RDW-CV", "红细胞(HR)" = "RBC", "红细胞" = "RBC",
  "粘液丝" = "MUCUS", "类酵母细胞" = "YLC", "管型" = "CAST", "碳酸氢盐(总)" = "HCO3",
  "直胆/总胆" = "DBIL/TBIL", "白蛋白(HR)" = "ALB", "白细胞(HR)" = "WBC", "白细胞" = "WBC",
  "白球比" = "A/G", "病理管型" = "P.CAST", "球蛋白" = "GLB", "淋巴细胞比率" = "LYMPH%",
  "淋巴细胞数" = "LYMPH#", "活化部分凝血活酶时间(HR)" = "APTT", "比重(HR)" = "SG",
  "总钙(HR)" = "TCa", "总蛋白(HR)" = "TP", "平均血红蛋白量" = "MCH",
  "平均血红蛋白浓度" = "MCHC", "平均血小板体积" = "MPV", "尿蛋白(HR)" = "PRO",
  "尿素(HR)" = "UREA", "小圆上皮细胞" = "SRC", "天门冬氨酸氨基转移酶(HR)" = "AST",
  "大型血小板比率" = "P-LCR", "嗜酸性粒细胞比率" = "EO%", "嗜酸性粒细胞数" = "EO#",
  "嗜碱性粒细胞比率" = "BASO%", "嗜碱性粒细胞数" = "BASO#", "单核细胞比率" = "MONO%",
  "单核细胞数" = "MONO#", "凝血酶时间" = "TT", "凝血酶原百分率" = "PT-%",
  "凝血酶原时间(HR)" = "PT", "中性细胞比率" = "NEUT%", "中性细胞数" = "NEUT#",
  "α-羟丁酸脱氢酶(HR)" = "HBDH", "WBC(高倍视野)" = "WBC-M", "RBC(高倍视野)" = "RBC-M",
  "PT国际标准化比值" = "INR", "EC(高倍视野)" = "EC-M", "C-反应蛋白" = "CRP"
)

snake_type_map <- c(
  "眼镜蛇" = "Naja atra", "五步蛇" = "Deinagkistrodon acutus",
  "烙铁头" = "Protobothrops mucrosquamatus", "银环蛇" = "Bungarus multicinctus",
  "竹叶青" = "Trimeresurus stejnegeri"
)

get_all_abbr <- function(cn) {
  if (cn %in% names(indicator_abbr_map)) indicator_abbr_map[[cn]] else cn
}
get_snake_en <- function(cn) {
  if (cn %in% names(snake_type_map)) snake_type_map[[cn]] else cn
}

# ===================== 读取数据 =====================
df_known   <- read_excel(file_known)
df_unknown <- read_excel(file_unknown)

known_snake_types <- c("眼镜蛇", "五步蛇", "烙铁头", "银环蛇", "竹叶青")
df_known   <- df_known[df_known[["中毒蛇种"]] %in% known_snake_types, ]
df_unknown <- df_unknown[df_unknown[["预测蛇种"]] %in% c("眼镜蛇", "五步蛇"), ]

# 替换缺失值字符串
na_vals <- c("", "无法检出", "无法测出", "无法计算")
replace_na_strings <- function(df) {
  df[] <- lapply(df, function(col) {
    if (is.character(col)) col[col %in% na_vals] <- NA
    col
  })
  df
}
df_known   <- replace_na_strings(df_known)
df_unknown <- replace_na_strings(df_unknown)

# 数值化公共列
exclude <- c("住院号", "住院次数", "编号", "中毒蛇种", "预测蛇种")
common_cols <- intersect(names(df_known), names(df_unknown))
numeric_columns <- character(0)
for (col in setdiff(common_cols, exclude)) {
  k_num <- suppressWarnings(as.numeric(df_known[[col]]))
  u_num <- suppressWarnings(as.numeric(df_unknown[[col]]))
  if (sum(!is.na(k_num)) > 0 || sum(!is.na(u_num)) > 0) {
    df_known[[col]]   <- k_num
    df_unknown[[col]] <- u_num
    numeric_columns   <- c(numeric_columns, col)
  }
}
cat("数值指标数:", length(numeric_columns), "\n")

# ===================== Mann-Whitney 检验函数 =====================
run_test <- function(d1, d2) {
  d1 <- d1[!is.na(d1)]; d2 <- d2[!is.na(d2)]
  p_val <- NA_real_; mark <- "NA"; direction <- ""
  if (length(d1) >= 3 && length(d2) >= 3) {
    p_val <- tryCatch(suppressWarnings(wilcox.test(d1, d2, exact = FALSE)$p.value),
                      error = function(e) NA_real_)
    if (!is.na(p_val)) {
      m1 <- mean(d1); m2 <- mean(d2)
      fc <- if (m1 != 0) m2 / m1 else ifelse(m2 > 0, Inf, ifelse(m2 < 0, -Inf, NA))
      direction <- if (isTRUE(fc > 1)) "\u2191" else if (isTRUE(fc < 1)) "\u2193" else "="
      mark <- ifelse(p_val < 0.001, "***",
                     ifelse(p_val < 0.01, "**",
                            ifelse(p_val < 0.05, "*", "ns")))
    }
  }
  data.frame(pValue = p_val, Mark = mark, Direction = direction, stringsAsFactors = FALSE)
}

# ===================== 已知组：两两比较 =====================
results_known <- list()
for (col in numeric_columns) {
  valid <- known_snake_types[sapply(known_snake_types, function(s)
    sum(!is.na(df_known[[col]][df_known[["中毒蛇种"]] == s])) >= 3)]
  if (length(valid) < 2) next
  for (i in seq_len(length(valid) - 1)) {
    for (j in (i + 1):length(valid)) {
      t1 <- valid[i]; t2 <- valid[j]
      r <- run_test(df_known[[col]][df_known[["中毒蛇种"]] == t1],
                    df_known[[col]][df_known[["中毒蛇种"]] == t2])
      results_known[[length(results_known) + 1]] <- data.frame(
        Indicator = col, Type1 = t1, Type2 = t2,
        pValue = r$pValue, Mark = r$Mark, Direction = r$Direction,
        Combo = paste(get_snake_en(t1), "vs", get_snake_en(t2)),
        Abbr = get_all_abbr(col),
        SigDir = paste0(r$Mark, r$Direction),
        stringsAsFactors = FALSE
      )
    }
  }
}
df_res_k <- bind_rows(results_known)
succ_k <- df_res_k[df_res_k$Mark != "NA", ]

# ===================== 未知组：外部验证 =====================
val_groups <- data.frame(
  unk = c("眼镜蛇", "眼镜蛇", "五步蛇"),
  kn  = c("五步蛇", "烙铁头", "烙铁头"),
  stringsAsFactors = FALSE
)
results_unknown <- list()
for (col in numeric_columns) {
  for (vi in seq_len(nrow(val_groups))) {
    vg <- val_groups[vi, ]
    r <- run_test(df_unknown[[col]][df_unknown[["预测蛇种"]] == vg$unk],
                  df_known[[col]][df_known[["中毒蛇种"]] == vg$kn])
    results_unknown[[length(results_unknown) + 1]] <- data.frame(
      Indicator = col, Unknown = vg$unk, Known = vg$kn,
      pValue = r$pValue, Mark = r$Mark, Direction = r$Direction,
      Combo = paste0("Pred.", get_snake_en(vg$unk), " vs ", get_snake_en(vg$kn)),
      Abbr = get_all_abbr(col),
      SigDir = paste0(r$Mark, r$Direction),
      stringsAsFactors = FALSE
    )
  }
}
df_res_u <- bind_rows(results_unknown)
succ_u <- df_res_u[df_res_u$Mark != "NA", ]

# ===================== 热图数据构建 =====================
combo_order_known <- c(
  "Naja atra vs Protobothrops mucrosquamatus",
  "Naja atra vs Deinagkistrodon acutus",
  "Deinagkistrodon acutus vs Protobothrops mucrosquamatus"
)
combo_order_unknown <- c(
  "Pred.Naja atra vs Protobothrops mucrosquamatus",
  "Pred.Naja atra vs Deinagkistrodon acutus",
  "Pred.Deinagkistrodon acutus vs Protobothrops mucrosquamatus"
)

build_heatmap <- function(df_res, combo_order, numeric_columns) {
  succ <- df_res[df_res$Mark != "NA", ]
  sig_abbr_set <- unique(succ$Abbr)
  all_abbr <- vapply(numeric_columns, get_all_abbr, character(1))
  unique_abbrs <- unique(all_abbr[all_abbr %in% sig_abbr_set])
  actual_combos <- combo_order[combo_order %in% succ$Combo]
  
  # 同一缩写(如WBC/RBC有两个来源项目)时，每个组合只保留 p 值最小（最显著）的一行
  succ_agg <- succ %>%
    group_by(Abbr, Combo) %>%
    slice_min(order_by = pValue, n = 1, with_ties = FALSE) %>%
    ungroup()
  
  # 构造完整网格（缺失组合填 NA → 白色空格）
  grid <- expand.grid(Abbr = unique_abbrs, Combo = actual_combos, stringsAsFactors = FALSE)
  m <- match(paste(grid$Abbr, grid$Combo), paste(succ_agg$Abbr, succ_agg$Combo))
  grid$pValue <- succ_agg$pValue[m]
  grid$SigDir <- succ_agg$SigDir[m]
  list(grid = grid, abbrs = unique_abbrs, combos = actual_combos)
}

hk <- build_heatmap(df_res_k, combo_order_known,   numeric_columns)
hu <- build_heatmap(df_res_u, combo_order_unknown, numeric_columns)

# 行拆成 3 份（横向3个面板）
split_chunks <- function(x, n = 3) {
  base <- length(x) %/% n; extra <- length(x) %% n
  idx <- rep(seq_len(n), times = c(rep(base + 1, extra), rep(base, n - extra)))
  chunks <- split(x, idx)
  chunks[lengths(chunks) > 0]
}
chunks_k <- split_chunks(hk$abbrs)
chunks_u <- split_chunks(hu$abbrs)

# ===================== 坐标轴标签（markdown 斜体，衬线字体） =====================
sp <- function(name) paste0("*", name, "*")
combo_md_known <- c(
  "Naja atra vs Protobothrops mucrosquamatus" =
    paste0(sp("Naja atra"), "<br>vs<br>", sp("Protobothrops mucrosquamatus")),
  "Naja atra vs Deinagkistrodon acutus" =
    paste0(sp("Naja atra"), "<br>vs<br>", sp("Deinagkistrodon acutus")),
  "Deinagkistrodon acutus vs Protobothrops mucrosquamatus" =
    paste0(sp("Deinagkistrodon acutus"), "<br>vs<br>", sp("Protobothrops mucrosquamatus"))
)
combo_md_unknown <- c(
  "Pred.Naja atra vs Protobothrops mucrosquamatus" =
    paste0("Pred.", sp("Naja atra"), "<br>vs<br>", sp("Protobothrops mucrosquamatus")),
  "Pred.Naja atra vs Deinagkistrodon acutus" =
    paste0("Pred.", sp("Naja atra"), "<br>vs<br>", sp("Deinagkistrodon acutus")),
  "Pred.Deinagkistrodon acutus vs Protobothrops mucrosquamatus" =
    paste0("Pred.", sp("Deinagkistrodon acutus"), "<br>vs<br>", sp("Protobothrops mucrosquamatus"))
)

# ===================== 画图函数 =====================
draw_heatmap <- function(hdata, chunks, combo_md, n_valid,
                         main_title, src_note) {
  plot_df <- do.call(rbind, lapply(seq_along(chunks), function(ci) {
    sub <- hdata$grid[hdata$grid$Abbr %in% chunks[[ci]], ]
    sub$AbbrF  <- factor(sub$Abbr, levels = chunks[[ci]])
    sub$ComboF <- factor(sub$Combo, levels = hdata$combos)
    sub$chunk  <- paste0("P", ci)
    sub
  }))
  plot_df$chunk <- factor(plot_df$chunk, levels = paste0("P", seq_along(chunks)))
  
  ggplot(plot_df, aes(x = ComboF, y = AbbrF)) +
    geom_tile(aes(fill = pValue), color = "#e0e0e0", linewidth = 0.05) +
    geom_text(data = plot_df[!is.na(plot_df$pValue) &
                               !startsWith(plot_df$SigDir, "ns"), ],
              aes(label = SigDir), size = 3.2, fontface = "bold", color = "black",
              family = "sans") +
    scale_fill_gradientn(
      colors = c("#E07A7A", "#F6C9A8", "#FFFFFF", "#DCEEF5", "#B9D8E8", "#95BED9", "#7AA6C7"),
      values = c(0, 0.025, 0.05, 0.20, 0.50, 0.75, 1),
      limits = c(0, 1), na.value = "white",
      breaks = c(0, 0.01, 0.05, 1),
      guide = guide_colorbar(
        title = "Rank-Sum Test p-value",
        title.position = "bottom", title.hjust = 0.5,
        barwidth = unit(7, "cm"), barheight = unit(0.4, "cm"),
        label.position = "bottom",
        ticks.colour = "black", ticks.linewidth = 0.35,
        frame.colour = "black", frame.linewidth = 0.35,
        label.theme = element_text(size = 5.5, color = "black",
                                   angle = 45, hjust = 1),
        title.theme = element_text(size = 6.0, color = "black")
      )
    ) +
    scale_x_discrete(labels = function(x) combo_md[x], expand = c(0, 0)) +
    scale_y_discrete(expand = c(0, 0)) +
    facet_wrap(~ chunk, ncol = 3, scales = "free_y") +
    labs(title = main_title,
         subtitle = sprintf("Total Indicators : %d | Valid Test Groups : %d | \u2191 = Type2 > Type1, \u2193 = Type2 < Type1",
                            length(numeric_columns), n_valid),
         x = NULL, y = "Blood Indicator\n(Abbreviation)",
         caption = paste0(src_note,
                          "\n\n\u2191 = Type2 > Type1    \u2193 = Type2 < Type1    * p < 0.05    ** p < 0.01    *** p < 0.001")) +
    theme_bw(base_size = 8) +
    theme(
      plot.title       = element_text(hjust = 0.5, face = "bold", size = 12, color = "black",
                                      family = "sans", margin = margin(b = 14)),
      plot.subtitle    = element_text(hjust = 0.5, face = "bold", size = 6.5, color = "black",
                                      family = "sans", margin = margin(b = 40)),
      plot.caption     = element_text(hjust = 0.5, size = 5.5, color = "black",
                                      family = "sans", lineheight = 1.8),
      axis.text.x      = element_markdown(size = 4.5, family = "sans", color = "black", lineheight = 1.5),
      axis.text.y      = element_text(size = 7.0, face = "bold", color = "black", family = "sans"),
      axis.title.y     = element_text(size = 7.0, face = "bold", color = "black", family = "sans"),
      axis.ticks       = element_line(color = "black", linewidth = 0.2),
      strip.text       = element_blank(),
      strip.background = element_blank(),
      panel.grid       = element_blank(),
      panel.border     = element_rect(color = "black", fill = NA, linewidth = 0.35),
      panel.spacing.x  = unit(0.8, "cm"),
      legend.position  = "bottom",
      legend.margin    = margin(t = 10),
      plot.margin      = margin(25, 6, 20, 6)
    )
}

# ===================== 出图 =====================
fig1 <- draw_heatmap(hk, chunks_k, combo_md_known, nrow(succ_k),
                     "Pairwise Comparison | Known Snake Venom Types",
                     "Data Source : 53 Patients | FC = Type2/Type1 (Reference=Type1, Comparison=Type2)")
fig2 <- draw_heatmap(hu, chunks_u, combo_md_unknown, nrow(succ_u),
                     "External Validation | Predicted vs Known Snake Venom Types",
                     "Data Source : 53 Patients + 47 Unknown Patients | FC = Type2/Type1 = Known/Unknown")

# 一个PDF两页（A4竖版）
cairo_pdf(pdf_path, width = 21 / 2.54, height = 29.7 / 2.54)
print(fig1)
print(fig2)
dev.off()

# 导出结果表
write.csv(df_res_k, csv_known,   row.names = FALSE, fileEncoding = "UTF-8")
write.csv(df_res_u, csv_unknown, row.names = FALSE, fileEncoding = "UTF-8")

cat("\n完成！\n")
cat("两页PDF:", pdf_path, "\n")
cat("结果表:", csv_known, " / ", csv_unknown, "\n")