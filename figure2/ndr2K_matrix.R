rm(list = ls())
gc()  # 清理内存

# -------------------------- 1. 环境准备 --------------------------
if (!requireNamespace("bedtoolsr", quietly = TRUE)) {
  install.packages("remotes")
  remotes::install_github("PhanstielLab/bedtoolsr")
}
library(bedtoolsr)
options(bedtools.path = "/opt/miniconda3/envs/biosoft/bin")

if (!requireNamespace("Rsamtools", quietly = TRUE)) {
  if (!requireNamespace("BiocManager", quietly = TRUE)) {
    install.packages("BiocManager")
  }
  BiocManager::install("Rsamtools")
}
library(Rsamtools)

if (!requireNamespace("Signac", quietly = TRUE)) {
  install.packages("Signac")
}
library(Signac)
library(Matrix)
library(GenomicRanges)

# -------------------------- 2. 核心配置（时间戳仅用于结果目录名） --------------------------
time_stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")

base_dir <- "/400T/guxiaoyang/NDR_2k"
sample_dir <- file.path(base_dir, "shedu")
tss_bed_path <- file.path(base_dir, "tss_ndr_2k.bed")

results_dir <- file.path(base_dir, "NDR_2k_results", paste0("shedu_", time_stamp))
coverage_dir <- file.path(results_dir, "feature_cut_matrix")

dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(coverage_dir, recursive = TRUE, showWarnings = FALSE)

message(paste("✅ 结果目录（带时间戳）：", results_dir))

# -------------------------- 3. 初始化结果对象 --------------------------
tss_enrichment_frame_2K <- data.frame()
info_add_0 <- matrix(nrow = 0, ncol = 1)

# -------------------------- 4. 读取 TSS 注释文件 --------------------------
tss_ndr <- read.table(tss_bed_path, header = FALSE, sep = "\t", stringsAsFactors = FALSE)
tss_annotations <- GRanges(
  seqnames = Rle(tss_ndr$V1),
  ranges = IRanges(start = tss_ndr$V2, end = tss_ndr$V3),
  symbol = tss_ndr$V5,
  strand = Rle(tss_ndr$V4)
)

# -------------------------- 5. 获取所有目标BAM文件（全量） --------------------------
setwd(sample_dir)
bam_files <- list.files(pattern = "_filtered_2k\\.bam$")
bam_files <- bam_files[!is.na(bam_files) & file.exists(bam_files)]

if (length(bam_files) == 0) {
  stop(paste("❌ 致命错误：在目录", sample_dir, "中未找到_filtered_2k.bam文件！"))
}
message(paste("📌 成功找到", length(bam_files), "个有效BAM文件，开始处理..."))

# -------------------------- 6. 循环处理每个BAM文件 --------------------------
for (i in 1:length(bam_files)) {
  current_sample <- bam_files[i]
  current_sample_short <- sub("_filtered_2k\\.bam$", "", current_sample)
  
  # 过程文件和矩阵行名都用纯样本名（时间戳只在结果目录上，目录内文件天然唯一）
  sample_prefix <- current_sample_short
  
  message(paste0("=== 处理样本 [", i, "/", length(bam_files), "]：", current_sample_short, " ==="))
  
  # 步骤1：BAM转BED并过滤
  bed_data <- bedtoolsr::bt.bamtobed(i = current_sample)
  high_quality_bed <- bed_data[which(bed_data$V5 >= 30), ]
  
  if (nrow(high_quality_bed) == 0) {
    stop(paste("❌ 样本", current_sample_short, "无高质量reads（MAPQ ≥ 30）"))
  }
  
  # 步骤2：生成Fragments文件
  fragments_data <- high_quality_bed[, 1:3]
  fragments_data$V4 <- rep("AGTCTCCTTAAACTTGCTCACC", nrow(fragments_data))
  fragments_data$V5 <- rep(1, nrow(fragments_data))
  
  output_file <- paste0(sample_prefix, "_fragments.tsv")
  write.table(fragments_data, output_file, sep = "\t", quote = FALSE, row.names = FALSE, col.names = FALSE)
  
  # 步骤3：压缩并建立索引
  Rsamtools::bgzip(output_file, dest = paste0(output_file, ".gz"), overwrite = TRUE)
  Rsamtools::indexTabix(paste0(output_file, ".gz"), format = "bed")
  
  # 步骤4：提取TSS区域片段
  tabix.file <- Rsamtools:::TabixFile(file = paste0(output_file, ".gz"))
  
  cellmap <- fragments_data$V4
  names(cellmap) <- cellmap
  cells <- names(cellmap)
  
  fragments <- Signac:::GetReadsInRegion(
    region = tss_annotations,
    cellmap = cellmap,
    cells = cells,
    tabix.file = tabix.file,
    verbose = FALSE
  )
  
  if (nrow(fragments) == 0) {
    stop(paste("❌ 样本", current_sample_short, "未提取到TSS区域片段"))
  }
  
  # 步骤5：计算相对位置
  start.lookup <- start(x = tss_annotations)
  names(start.lookup) <- seq_along(tss_annotations)
  fragstarts <- start.lookup[fragments$ident] + 1
  
  cut.df <- data.frame(
    position = c(fragments$start, fragments$end) - fragstarts,
    cell = c(fragments$cell, fragments$cell),
    feature = c(fragments$ident, fragments$ident),
    stringsAsFactors = FALSE
  )
  cut.df <- cut.df[(cut.df$position > 0) & (cut.df$position <= width(x = tss_annotations)[[1]]), ]
  
  if (nrow(cut.df) == 0) {
    stop(paste("❌ 样本", current_sample_short, "过滤后无有效片段"))
  }
  
  # 步骤6：构建Coverage矩阵
  tss_features <- 1:max(fragments$ident)
  temp_cut_df <- cut.df[cut.df$cell %in% cells[1], ]
  feature.vector <- seq_along(along.with = tss_features)
  names(x = feature.vector) <- tss_features
  feature.matrix.info <- feature.vector[temp_cut_df$feature]
  
  feature_cut_matrix <- sparseMatrix(
    i = feature.matrix.info,
    j = temp_cut_df$position,
    x = 1,
    dims = c(length(x = tss_features), width(x = tss_annotations)[[1]])
  )
  rownames(x = feature_cut_matrix) <- tss_features
  colnames(x = feature_cut_matrix) <- seq_len(width(x = tss_annotations)[[1]])
  
  # 步骤7：计算TSS富集度
  flanking.mean <- rowMeans(x = feature_cut_matrix[, c(1:2000, 4001:6000)])
  flanking.mean[is.na(x = flanking.mean)] <- 0
  flanking.mean[flanking.mean == 0] <- mean(flanking.mean, na.rm = TRUE)
  
  norm.matrix <- feature_cut_matrix / flanking.mean
  tss_enrichment_2K <- rowMeans(x = norm.matrix[, 2001:4000], na.rm = TRUE)
  tss_enrichment_2K <- t(as.data.frame(tss_enrichment_2K))
  # 行名用纯样本名，不加时间戳
  rownames(tss_enrichment_2K)[1] <- current_sample_short
  
  # 步骤8：补0到19434列并累积
  if (ncol(tss_enrichment_2K) < 19434) {
    n_add_0 <- 19434 - ncol(tss_enrichment_2K)
    add_0 <- matrix(0, nrow = 1, ncol = n_add_0)
    tss_enrichment_2K <- cbind(tss_enrichment_2K, add_0)
    colnames(tss_enrichment_2K) <- as.character(1:19434)
    
    info <- matrix(n_add_0, nrow = 1, ncol = 1)
    rownames(info)[1] <- current_sample_short
    info_add_0 <- rbind(info_add_0, info)
  }
  
  tss_enrichment_frame_2K <- rbind(tss_enrichment_frame_2K, tss_enrichment_2K)
  
  # 保存Coverage矩阵（文件名无时间戳）
  saveRDS(feature_cut_matrix, file = file.path(coverage_dir, paste0(sample_prefix, "_feature_cut_matrix.rds")))
  
  # 实时保存核心结果（文件名无时间戳，且对齐 NDR 版命名规则）
  saveRDS(tss_enrichment_frame_2K, file = file.path(results_dir, "all_samples_tss_ndr_2k.rds"))
  saveRDS(info_add_0, file = file.path(results_dir, "info_add_0.rds"))
  
  setwd(sample_dir)
}

# -------------------------- 7. 导出标准格式矩阵（Gene列 + 无后缀 + 无错位） --------------------------

# 7.1 取基因名（V5列），顺序 = 矩阵列顺序 1~19434
gene_symbols <- tss_ndr$V5

# 7.2 规整矩阵：只保留前19434列，列名统一为编号
mat <- tss_enrichment_frame_2K
mat <- mat[, 1:19434, drop = FALSE]
colnames(mat) <- as.character(1:19434)

# 7.3 样本名去掉 _filtered_2k.bam 后缀（行名已是纯样本名，此步保险）
sample_names_clean <- sub("_filtered_2k\\.bam$", "", rownames(mat))

# 7.4 转置：行 = 基因，列 = 样本
transposed_mat <- t(mat)
colnames(transposed_mat) <- sample_names_clean
rownames(transposed_mat) <- gene_symbols

# 7.5 显式加 Gene 列，杜绝错位
transposed_df <- data.frame(
  Gene = gene_symbols,
  transposed_mat,
  check.names = FALSE,
  stringsAsFactors = FALSE
)

# 7.6 导出转置版 CSV（文件名无时间戳，对齐 NDR 版命名）
transposed_csv_path <- file.path(results_dir, "transposed_all_samples_tss_ndr_2k.csv")
write.table(
  transposed_df,
  file = transposed_csv_path,
  sep = ",",
  quote = FALSE,
  row.names = FALSE,
  col.names = TRUE,
  na = "NA"
)
message(paste("✅ 导出标准格式转置矩阵（Gene列+无后缀+无错位）→", transposed_csv_path))

# 7.7 导出样本×基因版 CSV（备查，文件名无时间戳，对齐 NDR 版命名）
enrichment_df <- data.frame(
  Sample = sample_names_clean,
  mat,
  check.names = FALSE,
  stringsAsFactors = FALSE
)
write.table(
  enrichment_df,
  file = file.path(results_dir, "all_samples_tss_ndr_2k_original.csv"),
  sep = ",",
  quote = FALSE,
  row.names = FALSE,
  col.names = TRUE,
  na = "NA"
)

# -------------------------- 8. 最终提示 --------------------------
message("\n🎉 所有样本处理流程结束！")
message("📁 结果目录（带时间戳）：", results_dir)
message("✅ 成功处理样本数：", nrow(tss_enrichment_frame_2K))
message("📄 转置矩阵CSV（标准格式）：", transposed_csv_path)
message("📄 Coverage矩阵目录：", coverage_dir)