rm(list = ls())
graphics.off()

library(httr)
library(jsonlite)
library(dplyr)
library(tidyr)

# 查询 hg38 某区域覆盖的基因
find_genes_in_region <- function(chr, start, end) {
  
  chr_num <- sub("^chr", "", chr, ignore.case = TRUE)
  
  res <- GET(
    "https://mygene.info/v3/query",
    query = list(
      q        = paste0("chr", chr_num, ":", start, "-", end),
      species  = "human",
      assembly = "hg38",
      fields   = "symbol,name,genomic_pos,type_of_gene",
      size     = 500
    )
  )
  
  hits <- fromJSON(rawToChar(res$content))$hits
  
  if (is.null(hits) || nrow(hits) == 0) return(NULL)
  
  flatten_gp <- function(gp) {
    if (is.data.frame(gp)) return(gp)
    if (is.list(gp)) return(bind_rows(gp))
    NULL
  }
  
  hits %>%
    mutate(gp = lapply(genomic_pos, flatten_gp)) %>%
    unnest(gp) %>%
    transmute(
      symbol,
      ensembl   = ensemblgene,
      chr,
      start     = pmin(start, end),
      end       = pmax(start, end),
      strand    = ifelse(strand == 1, "+", "-"),
      gene_type = type_of_gene
    ) %>%
    arrange(start)
}

# 查缺基因名的那一行：chr13 23976700-23982700
result <- find_genes_in_region("chr13", 23976700, 23982700)
print(result)

# ============================================================
# 保存当前脚本到文件（服务器路径）
# ============================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  code <- rstudioapi::getSourceEditorContext()$contents
  writeLines(code, "/400T/guxiaoyang/tss_ndr2k_missing_lookup.R", useBytes = TRUE)
  cat("脚本已保存：/400T/guxiaoyang/tss_ndr2k_missing_lookup.R\n")
} else {
  cat("非 RStudio 环境，跳过脚本自保存\n")
}

