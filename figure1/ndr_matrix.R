rm(list = ls())

# -------------------------- 1. 环境准备（仅执行1次） --------------------------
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

# -------------------------- 2. 核心配置（时间戳仅用于目录名） --------------------------
sample_root_dir <- "/400T/guxiaoyang/NDR/shedu"
base_results_dir <- "/400T/guxiaoyang/NDR/NDR_results/shedu"
tss_bed_path <- "/400T/guxiaoyang/NDR/tss_ndr.bed"

time_stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")

new_results_dir <- file.path(base_results_dir, paste0("analysis_", time_stamp))
new_coverage_dir <- file.path(new_results_dir, "feature_cut_matrix")
new_process_dir <- file.path(sample_root_dir, paste0("process_files_", time_stamp))

dir.create(new_results_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(new_coverage_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(new_process_dir, recursive = TRUE, showWarnings = FALSE)

message(paste("✅ 创建全新结果目录：", new_results_dir))
message(paste("✅ 创建全新过程文件目录：", new_process_dir))

# -------------------------- 3. 定义结果文件名（不带时间戳） --------------------------
enrichment_rds <- file.path(new_results_dir, "all_samples_tss_ndr.rds")
info_0_rds <- file.path(new_results_dir, "info_add_0.rds")
rdata_file <- file.path(new_results_dir, "all_samples_ndr_analysis.RData")
failed_samples_file <- file.path(new_results_dir, "failed_samples.txt")

tss_enrichment_frame_2K <- data.frame()
info_add_0 <- matrix(nrow = 0, ncol = 1)
failed_samples <- c()

# -------------------------- 4. 获取所有BAM文件（全量） --------------------------
target_bam_files <- list.files(
  path = sample_root_dir,
  pattern = "_filtered\\.bam$",
  full.names = FALSE
)

if (length(target_bam_files) == 0) {
  stop(paste("错误：在目录", sample_root_dir, "中未找到以'_filtered.bam'结尾的BAM文件！"))
}
message(paste("📌 找到", length(target_bam_files), "个BAM文件，开始全新处理..."))

# -------------------------- 5. 循环处理所有样本 --------------------------
for (current_bam in target_bam_files) {
  sample_full_name <- current_bam
  sample_short_prefix <- sub("_filtered\\.bam", "", current_bam)
  sample_full_path <- file.path(sample_root_dir, current_bam)
  
  # 过程文件用纯样本名（时间戳只在目录上）
  sample_process_prefix <- sample_short_prefix
  fragments_tsv_path <- file.path(new_process_dir, paste0(sample_process_prefix, "_fragments.tsv"))
  compressed_gz_path <- paste0(fragments_tsv_path, ".bgz")
  coverage_save_path <- file.path(new_coverage_dir, paste0(sample_process_prefix, "_feature_cut_matrix.rds"))
  
  current_idx <- which(target_bam_files == current_bam)
  message(paste0("=== 处理样本 [", current_idx, "/", length(target_bam_files), "]：", sample_full_name, " ==="))
  
  if (!file.exists(sample_full_path)) {
    warning(paste("警告：样本文件不存在，跳过 →", sample_full_name))
    failed_samples <- c(failed_samples, sample_full_name)
    next
  }
  
  tss_ndr <- read.table(tss_bed_path, header = FALSE, sep = "\t", stringsAsFactors = FALSE)
  tss_annotations <- GRanges(
    seqnames = Rle(tss_ndr$V1),
    ranges = IRanges(start = tss_ndr$V2, end = tss_ndr$V3),
    symbol = tss_ndr$V5,
    strand = Rle(tss_ndr$V4)
  )
  tss_region_width <- width(tss_annotations)[[1]]
  
  tryCatch({
    bed_data <- bedtoolsr::bt.bamtobed(i = sample_full_path)
    high_quality_bed <- bed_data[which(bed_data$V5 >= 30), ]
    
    if (nrow(high_quality_bed) == 0) {
      stop("无高质量reads（MAPQ ≥ 30）")
    }
    
    fragments_data <- high_quality_bed[, 1:3]
    fragments_data$V4 <- rep("AGTCTCCTTAAACTTGCTCACC", nrow(fragments_data))
    fragments_data$V5 <- rep(1, nrow(fragments_data))
    
    write.table(fragments_data, file = fragments_tsv_path, sep = "\t",
                quote = FALSE, row.names = FALSE, col.names = FALSE)
    message(paste("✅ 生成全新Fragments文件 →", fragments_tsv_path))
    
    Rsamtools::bgzip(file = fragments_tsv_path, overwrite = FALSE)
    message(paste("✅ 生成全新压缩文件 →", compressed_gz_path))
    
    index_file_path <- paste0(compressed_gz_path, ".tbi")
    Rsamtools::indexTabix(file = compressed_gz_path, format = "bed")
    message(paste("✅ 生成全新索引文件 →", index_file_path))
    
    tabix_object <- Rsamtools:::TabixFile(file = compressed_gz_path)
    cell_map <- fragments_data$V4
    names(cell_map) <- cell_map
    cell_list <- names(cell_map)
    
    tss_fragments <- Signac:::GetReadsInRegion(
      region = tss_annotations, cellmap = cell_map, cells = cell_list,
      tabix.file = tabix_object, verbose = FALSE
    )
    
    if (nrow(tss_fragments) == 0) {
      stop("未提取到TSS区域片段")
    }
    
    tss_start_lookup <- start(tss_annotations)
    names(tss_start_lookup) <- seq_along(tss_annotations)
    fragment_tss_starts <- tss_start_lookup[tss_fragments$ident] + 1
    
    fragment_position_df <- data.frame(
      position = c(tss_fragments$start, tss_fragments$end) - fragment_tss_starts,
      cell = c(tss_fragments$cell, tss_fragments$cell),
      feature = c(tss_fragments$ident, tss_fragments$ident),
      stringsAsFactors = FALSE
    )
    
    valid_fragment_df <- fragment_position_df[
      (fragment_position_df$position > 0) & (fragment_position_df$position <= tss_region_width), ]
    
    if (nrow(valid_fragment_df) == 0) {
      stop("过滤后无有效片段")
    }
    
    tss_feature_list <- 1:max(tss_fragments$ident)
    
    single_cell_fragments <- valid_fragment_df[valid_fragment_df$cell %in% cell_list[1], ]
    feature_row_mapping <- seq_along(tss_feature_list)
    names(feature_row_mapping) <- tss_feature_list
    fragment_feature_rows <- feature_row_mapping[single_cell_fragments$feature]
    
    tss_coverage_matrix <- sparseMatrix(
      i = fragment_feature_rows, j = single_cell_fragments$position, x = 1,
      dims = c(length(tss_feature_list), tss_region_width)
    )
    rownames(tss_coverage_matrix) <- tss_feature_list
    colnames(tss_coverage_matrix) <- seq_len(tss_region_width)
    
    background_mean <- rowMeans(tss_coverage_matrix[, c(1:2000, 2201:4200)], na.rm = TRUE)
    background_mean[is.na(background_mean)] <- 0
    background_mean[background_mean == 0] <- mean(background_mean, na.rm = TRUE)
    
    normalized_coverage <- tss_coverage_matrix / background_mean
    tss_core_enrichment <- rowMeans(normalized_coverage[, 2001:2200], na.rm = TRUE)
    tss_core_enrichment <- t(as.data.frame(tss_core_enrichment))
    # 行名用纯样本名（无 .bam、无时间戳）
    rownames(tss_core_enrichment)[1] <- sample_short_prefix
    
    if (ncol(tss_core_enrichment) < 19434) {
      zero_pad_count <- 19434 - ncol(tss_core_enrichment)
      zero_pad_matrix <- matrix(0, nrow = 1, ncol = zero_pad_count)
      tss_core_enrichment <- cbind(tss_core_enrichment, zero_pad_matrix)
      colnames(tss_core_enrichment) <- as.character(1:19434)
      
      zero_pad_info <- matrix(zero_pad_count, nrow = 1, ncol = 1)
      rownames(zero_pad_info)[1] <- sample_short_prefix
      info_add_0 <- rbind(info_add_0, zero_pad_info)
    }
    
    tss_enrichment_frame_2K <- rbind(tss_enrichment_frame_2K, tss_core_enrichment)
    
    saveRDS(tss_coverage_matrix, file = coverage_save_path)
    message(paste("✅ 保存全新Coverage矩阵 →", coverage_save_path))
    
    saveRDS(tss_enrichment_frame_2K, file = enrichment_rds)
    saveRDS(info_add_0, file = info_0_rds)
    
    message(paste0("=== 样本处理完成 →", sample_full_name, " ===\n"))
    
  }, error = function(e) {
    message(paste("❌ 样本处理失败 →", sample_full_name, " | 原因：", e$message))
    failed_samples <- c(failed_samples, sample_full_name)
  })
}

# -------------------------- 6. 保存最终结果（文件名无时间戳） --------------------------
saveRDS(tss_enrichment_frame_2K, file = enrichment_rds)
message(paste("✅ 保存全新富集度结果 →", enrichment_rds))

saveRDS(info_add_0, file = info_0_rds)
message(paste("✅ 保存全新补0信息 →", info_0_rds))

save.image(file = rdata_file)
message(paste("✅ 保存全新R环境 →", rdata_file))

if (length(failed_samples) > 0) {
  writeLines(failed_samples, con = failed_samples_file)
  message(paste("✅ 保存失败样本列表 →", failed_samples_file))
}

message(paste0("\n🎉 全新分析完成！"))
message(paste0("📁 所有新文件存放目录 →", new_results_dir))
message(paste0("📊 成功处理样本数 →", nrow(tss_enrichment_frame_2K)))
message(paste0("❌ 失败样本数 →", length(failed_samples)))

# -------------------------- 7. 导出标准格式矩阵（Gene列 + 无后缀 + 无错位） --------------------------
tss_ndr_final <- read.table(tss_bed_path, header = FALSE, sep = "\t", stringsAsFactors = FALSE)
gene_symbols <- tss_ndr_final$V5

mat <- tss_enrichment_frame_2K
mat <- mat[, 1:19434, drop = FALSE]
colnames(mat) <- as.character(1:19434)

sample_names_clean <- sub("_filtered\\.bam$", "", rownames(mat))

transposed_mat <- t(mat)
colnames(transposed_mat) <- sample_names_clean
rownames(transposed_mat) <- gene_symbols

transposed_df <- data.frame(
  Gene = gene_symbols,
  transposed_mat,
  check.names = FALSE,
  stringsAsFactors = FALSE
)

transposed_csv_path <- file.path(new_results_dir, "transposed_all_samples_tss_ndr.csv")
write.table(transposed_df, file = transposed_csv_path, sep = ",",
            quote = FALSE, row.names = FALSE, col.names = TRUE, na = "NA")
message(paste("✅ 导出标准格式转置矩阵 →", transposed_csv_path))

enrichment_df <- data.frame(Sample = sample_names_clean, mat, check.names = FALSE, stringsAsFactors = FALSE)
write.table(enrichment_df, file = file.path(new_results_dir, "all_samples_tss_ndr_original.csv"),
            sep = ",", quote = FALSE, row.names = FALSE, col.names = TRUE, na = "NA")
message(paste("✅ 导出样本×TSS矩阵 →", file.path(new_results_dir, "all_samples_tss_ndr_original.csv")))

info_add_0_df <- as.data.frame(info_add_0)
colnames(info_add_0_df) <- "zero_pad_count"
if (nrow(info_add_0_df) > 0) {
  rownames(info_add_0_df) <- sub("_filtered\\.bam$", "", rownames(info_add_0_df))
}
write.table(info_add_0_df, file = file.path(new_results_dir, "info_add_0.csv"),
            sep = ",", quote = FALSE, row.names = TRUE, col.names = TRUE, na = "NA")
message(paste("✅ 导出补0信息 →", file.path(new_results_dir, "info_add_0.csv")))