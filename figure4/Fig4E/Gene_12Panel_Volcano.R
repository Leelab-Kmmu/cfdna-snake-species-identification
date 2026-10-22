rm(list = ls())
gc()

# ===================== 0. 加载包 =====================
library(dplyr)
library(ggplot2)
library(ggrepel)
library(patchwork)
library(ggtext)

# 量尺寸用：png 包（纯R包，无需sudo）
#   install.packages("png")

# ===================== 1. 全局设置 =====================
setwd("/400T/guxiaoyang")

# ★ 目标主图尺寸：改成你测量想要值即可 ★
target_w_cm <- 6.0    # 主图(panel)目标宽度 cm（实测 5.99/6.05）
target_h_cm <- 5.35   # 主图(panel)目标高度 cm（实测 5.35）

volcano_colors <- c(
  "Highly Significant (p < 0.01)" = "#F18867",
  "Significant (p < 0.05)" = "#FDAE64",
  "Not Significant (p >= 0.05)" = "#4A90E2"
)

snake_type_map <- list(
  "眼镜蛇" = "Naja atra",
  "五步蛇" = "Deinagkistrodon acutus",
  "烙铁头" = "Protobothrops mucrosquamatus"
)

get_snake_en <- function(cn) {
  out <- snake_type_map[[cn]]
  ifelse(is.null(out), cn, out)
}

# ===================== 2. 文件路径 =====================
known_ndr  <- list(cobra = "NDR眼镜蛇已知基因.csv",    wubu = "NDR五步蛇已知基因.csv",    laotie = "NDR烙铁头已知基因.csv")
known_ndr2k<- list(cobra = "NDR2K眼镜蛇已知基因.csv",  wubu = "NDR2K五步蛇已知基因.csv",  laotie = "NDR2K烙铁头已知基因.csv")
pred_ndr   <- list(cobra = "NDR未知预测眼镜蛇.csv",    wubu = "NDR未知预测五步蛇基因.csv")
pred_ndr2k <- list(cobra = "NDR2K未知预测眼镜蛇基因.csv", wubu= "NDR2K未知预测五步蛇基因.csv")

read_df <- function(f) {
  x <- read.csv(f, check.names = F)
  rownames(x) <- x$Gene
  x
}

k_ndr  <- lapply(known_ndr, read_df)
k_2k   <- lapply(known_ndr2k, read_df)
p_ndr  <- lapply(pred_ndr, read_df)
p_2k   <- lapply(pred_ndr2k, read_df)

# ===================== 3. 12组定义 =====================
all_groups <- list(
  list(pl="NDR",   type="known", A="cobra", B="wubu", As="眼镜蛇", Bs="五步蛇", name="NDR_Known_Naja_vs_Deinagkistrodon"),
  list(pl="NDR",   type="known", A="cobra", B="laotie",As="眼镜蛇", Bs="烙铁头",name="NDR_Known_Naja_vs_Protobothrops"),
  list(pl="NDR",   type="known", A="wubu",  B="laotie",As="五步蛇", Bs="烙铁头",name="NDR_Known_Deinagkistrodon_vs_Protobothrops"),
  list(pl="NDR2K", type="known", A="cobra", B="wubu", As="眼镜蛇", Bs="五步蛇", name="NDR2K_Known_Naja_vs_Deinagkistrodon"),
  list(pl="NDR2K", type="known", A="cobra", B="laotie",As="眼镜蛇", Bs="烙铁头",name="NDR2K_Known_Naja_vs_Protobothrops"),
  list(pl="NDR2K", type="known", A="wubu",  B="laotie",As="五步蛇", Bs="烙铁头",name="NDR2K_Known_Deinagkistrodon_vs_Protobothrops"),
  list(pl="NDR",   type="unknown",A="cobra", B="wubu", As="眼镜蛇", Bs="五步蛇", name="NDR_UnknownPred_Naja_vs_Deinagkistrodon"),
  list(pl="NDR",   type="unknown",A="cobra", B="laotie",As="眼镜蛇", Bs="烙铁头", name="NDR_UnknownPred_Naja_vs_Protobothrops"),
  list(pl="NDR",   type="unknown",A="wubu",  B="laotie",As="五步蛇", Bs="烙铁头", name="NDR_UnknownPred_Deinagkistrodon_vs_Protobothrops"),
  list(pl="NDR2K", type="unknown",A="cobra", B="wubu", As="眼镜蛇", Bs="五步蛇", name="NDR2K_UnknownPred_Naja_vs_Deinagkistrodon"),
  list(pl="NDR2K", type="unknown",A="cobra", B="laotie",As="眼镜蛇", Bs="烙铁头", name="NDR2K_UnknownPred_Naja_vs_Protobothrops"),
  list(pl="NDR2K", type="unknown",A="wubu",  B="laotie",As="五步蛇", Bs="烙铁头", name="NDR2K_UnknownPred_Deinagkistrodon_vs_Protobothrops")
)

# ===================== 4. 计算差异表达 =====================
all_res <- list()
for (g in all_groups) {
  if (g$pl == "NDR") {
    A <- if (g$type=="known") k_ndr[[g$A]] else p_ndr[[g$A]]
    B <- k_ndr[[g$B]]
  } else {
    A <- if (g$type=="known") k_2k[[g$A]] else p_2k[[g$A]]
    B <- k_2k[[g$B]]
  }
  
  com <- intersect(rownames(A), rownames(B))
  res <- data.frame()
  
  for (gene in com) {
    d1 <- as.numeric(A[gene, !names(A) %in% "Gene"])
    d2 <- as.numeric(B[gene, !names(B) %in% "Gene"])
    if (sum(!is.na(d1))>=3 & sum(!is.na(d2))>=3) {
      wt <- wilcox.test(d1, d2, exact=FALSE)
      m1 <- mean(d1, na.rm=TRUE)
      m2 <- mean(d2, na.rm=TRUE)
      lfc <- log2(m2/m1)
      res <- rbind(res, data.frame(Gene=gene, log2FC=lfc, p=wt$p.value))
    }
  }
  all_res[[g$name]] <- res
}

# ===================== 5. 绘图函数 =====================
draw_volcano <- function(d, main_title, sub_title){
  d <- d %>% filter(!is.na(log2FC), !is.na(p))
  if(nrow(d)==0) return(ggplot() + ggtitle("No Data") + theme_bw())
  
  finite_lfc <- d$log2FC[is.finite(d$log2FC)]
  cap_value <- if(length(finite_lfc)==0) 5 else max(abs(finite_lfc), na.rm=TRUE)+0.5
  d$log2FC_plot <- d$log2FC
  d$log2FC_plot[is.infinite(d$log2FC) & d$log2FC>0] <- cap_value
  d$log2FC_plot[is.infinite(d$log2FC) & d$log2FC<0] <- -cap_value
  d$neg_log10p <- -log10(d$p)
  
  d$sig <- factor(
    case_when(
      d$p < 0.01 ~ "Highly Significant (p < 0.01)",
      d$p < 0.05 ~ "Significant (p < 0.05)",
      TRUE ~ "Not Significant (p >= 0.05)"
    ),
    levels = c("Highly Significant (p < 0.01)", "Significant (p < 0.05)", "Not Significant (p >= 0.05)")
  )
  
  x_range <- max(abs(d$log2FC_plot), na.rm=TRUE)+0.5
  
  ggplot(d, aes(log2FC_plot, neg_log10p, color=sig, label=Gene)) +
    geom_point(size=2.5, alpha=0.8) +
    geom_text_repel(size=2.2, max.overlaps=Inf, show.legend=FALSE, box.padding=0.2, fontface="italic") +
    scale_color_manual(values=volcano_colors, drop=FALSE) +
    xlim(-x_range, x_range) + ylim(0, NA) +
    labs(title=main_title, subtitle=sub_title, x="log2FC", y="-log10(p)") +
    theme_bw() +
    theme(
      panel.grid = element_blank(),
      plot.title = element_markdown(hjust=0.5, size=7, face="bold", margin=margin(b=2, t=10)),
      plot.subtitle = element_text(hjust=0.5, size=6.5, face="bold", margin=margin(b=4)),
      legend.position = "bottom",
      legend.title = element_blank(),
      plot.margin = margin(t=12, r=2, b=4, l=2),
      axis.title = element_text(size=6),
      axis.text = element_text(size=5)
    )
}

# ===================== 6. 批量绘图 =====================
plot_list <- list()
for (g in all_groups) {
  d <- all_res[[g$name]]
  t1 <- get_snake_en(g$As)
  t2 <- get_snake_en(g$Bs)
  is_known <- g$type == "known"
  
  t1_it <- paste0("*", t1, "*")
  t2_it <- paste0("*", t2, "*")
  
  pl_label <- ifelse(g$pl == "NDR2K", "TSS2K", g$pl)
  if (is_known) {
    t <- paste0(t1_it, " vs ", t2_it)
  } else {
    t <- paste0("Pred. ", t1_it, " vs ", t2_it)
  }
  s <- pl_label
  
  p <- draw_volcano(d, t, s)
  plot_list[[length(plot_list)+1]] <- p
}

# ===================== 6.5 共享图例 =====================
legend_df <- data.frame(
  sig = factor(names(volcano_colors), levels = names(volcano_colors)),
  x = 1, y = 1
)
shared_legend <- ggplot(legend_df, aes(x, y, color = sig)) +
  geom_point(size = 2.5, alpha = 0.8) +
  scale_color_manual(values = volcano_colors, drop = FALSE) +
  guides(color = guide_legend(nrow = 1,
                              override.aes = list(size = 2.5, alpha = 0.8))) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    panel.border = element_blank(),
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    legend.position = "bottom",
    legend.title = element_blank()
  ) +
  xlim(0, 0.5) + ylim(0, 0.5)

# ===================== 6.6 组合一页（不保存，返回patch对象；W/H为页面尺寸） =====================
build_page <- function(plots, W, H) {
  plots_noleg <- lapply(plots, function(p) p + theme(legend.position = "none"))
  wrap_plots(plots_noleg, ncol = 3, nrow = 1) / shared_legend +
    plot_layout(heights = c(10, 1)) +
    plot_annotation(
      title = "Gene Expression Volcano Plot",
      theme = theme(
        plot.title = element_markdown(hjust = 0.5, size = 12, face = "bold")
      )
    )
}

# ===================== 6.7 像素测量工具（与之前验证过的版本一致） =====================
find_runs <- function(flag, min_len = 10) {
  ids <- which(flag)
  if (length(ids) == 0) return(matrix(NA, 0, 2))
  breaks <- c(0, which(diff(ids) > 1), length(ids))
  runs <- lapply(seq_along(breaks[-1]),
                 function(i) ids[(breaks[i] + 1):breaks[i + 1]])
  runs <- runs[vapply(runs, length, integer(1)) >= min_len]
  if (length(runs) == 0) return(matrix(NA, 0, 2))
  do.call(rbind, lapply(runs, function(rr) c(min(rr), max(rr))))
}
dilate1d <- function(m, k, along = 1) {
  for (i in seq_len(k)) {
    if (along == 1) {
      m <- m | rbind(m[-1, , drop = FALSE], FALSE) | rbind(FALSE, m[-nrow(m), , drop = FALSE])
    } else {
      m <- m | cbind(m[, -1, drop = FALSE], FALSE) | cbind(FALSE, m[, -ncol(m), drop = FALSE])
    }
  }
  m
}
erode1d <- function(m, k, along = 1) {
  for (i in seq_len(k)) {
    if (along == 1) {
      m <- m & rbind(m[-1, , drop = FALSE], TRUE) & rbind(TRUE, m[-nrow(m), , drop = FALSE])
    } else {
      m <- m & cbind(m[, -1, drop = FALSE], TRUE) & cbind(TRUE, m[, -ncol(m), drop = FALSE])
    }
  }
  m
}
closing <- function(m, k) {
  m <- dilate1d(m, k, 1); m <- dilate1d(m, k, 2)
  m <- erode1d(m, k, 1);  m <- erode1d(m, k, 2)
  m
}

# 测量专用：点和panel背景都刷灰（点隐身，panel呈均匀灰矩形）
grayize <- function(p) {
  p +
    scale_color_manual(values = c("grey88", "grey88", "grey88")) +
    theme(panel.background = element_rect(fill = "grey88", colour = NA))
}

# 传入灰色版patch，返回该页3个panel的宽/高均值（cm）
# col_thresh/row_thresh 已针对"共享图例行"布局放宽；失败时保存调试PNG并打印灰度分布
measure_patch <- function(patch_gray, W, H, dpi = 300,
                          col_thresh = 0.35, row_thresh = 0.85,
                          debug_file = "/400T/guxiaoyang/debug_measure.png") {
  tmp <- tempfile(fileext = ".png")
  on.exit(unlink(tmp), add = TRUE)
  suppressWarnings(
    ggsave(tmp, patch_gray, width = W, height = H, units = "cm",
           dpi = dpi, device = "png", bg = "white")
  )
  img <- png::readPNG(tmp)
  
  chan_max  <- pmax(img[, , 1], img[, , 2], img[, , 3])
  chan_min  <- pmin(img[, , 1], img[, , 2], img[, , 3])
  chan_mean <- (img[, , 1] + img[, , 2] + img[, , 3]) / 3
  is_gray <- (chan_max - chan_min < 0.06) & (chan_mean < 0.98)
  is_gray <- closing(is_gray, k = 4)
  
  col_frac <- colMeans(is_gray)
  col_band <- find_runs(col_frac > col_thresh, min_len = dpi / 2)
  
  if (nrow(col_band) == 0) {
    file.copy(tmp, debug_file, overwrite = TRUE)
    stop("测量失败：未识别到panel。\n",
         "  调试PNG已保存: ", debug_file, "\n",
         "  图像尺寸: ", nrow(img), "x", ncol(img), " px\n",
         "  列灰度分布: min=", round(min(col_frac),3),
         " 25%=", round(quantile(col_frac, .25),3),
         " 50%=", round(quantile(col_frac, .5),3),
         " 75%=", round(quantile(col_frac, .75),3),
         " max=", round(max(col_frac),3), "\n",
         "  请把调试PNG发给作者分析", call. = FALSE)
  }
  
  res <- lapply(seq_len(nrow(col_band)), function(j) {
    x1 <- col_band[j, 1]; x2 <- col_band[j, 2]
    rr <- find_runs(rowMeans(is_gray[, x1:x2, drop = FALSE]) > row_thresh,
                    min_len = dpi * 0.8)
    if (nrow(rr) == 0) return(c(w = NA_real_, h = NA_real_))
    k <- which.max(rr[, 2] - rr[, 1])
    c(w = (x2 - x1 + 1) / dpi * 2.54,
      h = (rr[k, 2] - rr[k, 1] + 1) / dpi * 2.54)
  })
  keep <- !vapply(res, function(x) is.na(x["w"]), logical(1))
  res <- res[keep]
  if (length(res) == 0) {
    file.copy(tmp, debug_file, overwrite = TRUE)
    stop("测量失败：找到了列但行检测失败（调试PNG已保存: ", debug_file, "）", call. = FALSE)
  }
  c(w = mean(vapply(res, function(x) x["w"], numeric(1))),
    h = mean(vapply(res, function(x) x["h"], numeric(1))))
}

# ===================== 6.8 自动校准：迭代调整页面W/H，使panel命中目标尺寸 =====================
# 原理：panel由"页面尺寸 - 固定元素(轴文字/标题/图例)"后均分，页面放大panel近似线性放大
calibrate_page <- function(plots, target_w, target_h,
                           W0 = 21, H0 = 9.9, n_iter = 12, tol = 0.02,
                           damp = 0.7) {
  W <- W0; H <- H0
  for (iter in seq_len(n_iter)) {
    patch      <- build_page(plots, W, H)
    patch_gray <- build_page(lapply(plots, grayize), W, H)  # 测量用灰色版
    m <- measure_patch(patch_gray, W, H)
    if (is.na(m["w"])) stop("测量失败：未识别到panel")
    cat(sprintf("  [校准 %d] 页面 %.2f x %.2f cm -> panel %.3f x %.3f cm\n",
                iter, W, H, m["w"], m["h"]))
    if (abs(m["w"] - target_w) < tol && abs(m["h"] - target_h) < tol) break
    # 阻尼比例更新：panel = a*页面 + b(固定偏移)，纯比例迭代会震荡，加阻尼收敛
    W <- W * (1 + damp * (target_w / m["w"] - 1))
    H <- H * (1 + damp * (target_h / m["h"] - 1))
  }
  c(W = unname(W), H = unname(H))
}

# ===================== 7. 先校准，再正式输出 =====================
if (!requireNamespace("png", quietly = TRUE)) {
  stop("需要 png 包：install.packages('png')（纯R包，无需sudo）", call. = FALSE)
}

cat("🔧 开始校准页面尺寸（目标 panel: ", target_w_cm, " x ", target_h_cm, " cm）...\n", sep = "")
# 用第1页（1-3张图）做校准代表（12张图排版相同）
opt <- calibrate_page(plot_list[1:3], target_w_cm, target_h_cm)
page_W <- unname(opt["W"]); page_H <- unname(opt["H"])
if (is.na(page_W) || is.na(page_H)) {
  stop("校准结果异常：page_W/page_H 为 NA", call. = FALSE)
}
cat(sprintf("✅ 校准完成：页面尺寸 %.2f x %.2f cm\n\n", page_W, page_H))

make_panel <- function(plots, fname) {
  pdf_panel <- build_page(plots, page_W, page_H)
  suppressWarnings(
    ggsave(fname, pdf_panel,
           width = page_W, height = page_H, units = "cm",
           dpi = 300, device = cairo_pdf)
  )
  cat(sprintf("✅ 已保存: %s (页面 %.2f x %.2f cm)\n", fname, page_W, page_H))
}

# ---- PDF 1: 第1-3张图 ----
make_panel(plot_list[1:3], "/400T/guxiaoyang/Volcano_NDR_Known.pdf")

# ---- PDF 2-4 ----
for (i in 1:3) {
  idx_start2 <- 3 + (i-1)*3 + 1
  idx_end2   <- 3 + i*3
  make_panel(plot_list[idx_start2:idx_end2],
             sprintf("/400T/guxiaoyang/Volcano_Panel_%d.pdf", i))
}

# ---- 最终验证：逐页实测panel尺寸 ----
cat("\n========== 📏 校准后最终验证 ==========\n")
verify_all <- list()
page_idx <- list(c(1,2,3), c(4,5,6), c(7,8,9), c(10,11,12))
for (pg in seq_along(page_idx)) {
  idx <- page_idx[[pg]]
  patch_gray <- build_page(lapply(plot_list[idx], grayize), page_W, page_H)
  # 逐列测，不取均值
  tmp <- tempfile(fileext = ".png")
  suppressWarnings(
    ggsave(tmp, patch_gray, width = page_W, height = page_H,
           units = "cm", dpi = 300, device = "png", bg = "white")
  )
  img <- png::readPNG(tmp); unlink(tmp)
  chan_max  <- pmax(img[, , 1], img[, , 2], img[, , 3])
  chan_min  <- pmin(img[, , 1], img[, , 2], img[, , 3])
  chan_mean <- (img[, , 1] + img[, , 2] + img[, , 3]) / 3
  is_gray <- closing((chan_max - chan_min < 0.06) & (chan_mean < 0.98), k = 4)
  col_band <- find_runs(colMeans(is_gray) > 0.35, min_len = 150)
  for (j in seq_len(nrow(col_band))) {
    x1 <- col_band[j, 1]; x2 <- col_band[j, 2]
    rr <- find_runs(rowMeans(is_gray[, x1:x2, drop = FALSE]) > 0.85, min_len = 240)
    k <- which.max(rr[, 2] - rr[, 1])
    verify_all[[length(verify_all)+1]] <- data.frame(
      page = pg, col = j,
      panel_w_cm = round((x2 - x1 + 1)/300*2.54, 2),
      panel_h_cm = round((rr[k, 2] - rr[k, 1] + 1)/300*2.54, 2),
      panel_w_pt = round((x2 - x1 + 1)/300*2.54*28.3465, 1),
      panel_h_pt = round((rr[k, 2] - rr[k, 1] + 1)/300*2.54*28.3465, 1)
    )
  }
}
verify_df <- dplyr::bind_rows(verify_all)
print(verify_df, row.names = FALSE)
write.csv(verify_df, "/400T/guxiaoyang/plot_size_final.csv", row.names = FALSE)
cat("\n📏 最终验证已保存: plot_size_final.csv\n")

cat("🎉 全部完成！共生成 4 个 PDF 文件 + 1 个最终验证表\n")
cat("   - Volcano_NDR_Known.pdf      (图1-3)\n")
cat("   - Volcano_Panel_1.pdf        (图4-6)\n")
cat("   - Volcano_Panel_2.pdf        (图7-9)\n")
cat("   - Volcano_Panel_3.pdf        (图10-12)\n")
cat("   - plot_size_final.csv        (12张主图最终尺寸: cm + pt)\n")