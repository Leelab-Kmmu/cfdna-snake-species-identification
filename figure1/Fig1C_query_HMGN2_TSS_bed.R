.libPaths(c("/400T/guxiaoyang/Rpackages", .libPaths()))

library(biomaRt)

mart <- useEnsembl(biomart = "genes",
                   dataset = "hsapiens_gene_ensembl",
                   version = 115)         

hmgn2 <- getBM(
  attributes = c("hgnc_symbol", "ensembl_gene_id", "chromosome_name",
                 "start_position", "end_position", "strand"),
  filters = "hgnc_symbol",
  values = "HMGN2",
  mart = mart
)

hmgn2
hmgn2$tss <- ifelse(hmgn2$strand == 1, hmgn2$start_position, hmgn2$end_position)

hmgn2_tss <- data.frame(
  gene = hmgn2$hgnc_symbol,
  ensembl_gene_id = hmgn2$ensembl_gene_id,
  chr = paste0("chr", hmgn2$chromosome_name),
  tss = hmgn2$tss,
  strand = ifelse(hmgn2$strand == 1, "+", "-")
)
hmgn2_tss

hmgn2_bed <- data.frame(
  chr = paste0("chr", hmgn2$chromosome_name),
  start = hmgn2$start_position - 1,
  end = hmgn2$end_position,
  name = hmgn2$hgnc_symbol
)
hmgn2_bed

hmgn2_tss_bed <- data.frame(
  chr = paste0("chr", hmgn2$chromosome_name),
  start = hmgn2$tss - 1,
  end = hmgn2$tss,
  name = paste0(hmgn2$hgnc_symbol, "_TSS")
)
hmgn2_tss_bed

# ← 改动2：新增保存，不然结果只在屏幕打印，断开就没了
write.csv(hmgn2_tss, "/400T/guxiaoyang/hmgn2_tss.csv", row.names = FALSE)
write.table(hmgn2_bed,     "/400T/guxiaoyang/hmgn2_gene.bed",
            sep = "\t", quote = FALSE, row.names = FALSE, col.names = FALSE)
write.table(hmgn2_tss_bed, "/400T/guxiaoyang/hmgn2_tss.bed",
            sep = "\t", quote = FALSE, row.names = FALSE, col.names = FALSE)

print("✅ 已保存 3 个文件到 /400T/guxiaoyang/")