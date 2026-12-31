# Gene id -> gene name table from a GTF file.
#
# Usage:
#   Rscript GeneidToNameFromGtf.R <input.gtf> [gene_names.csv]
#
# Writes a CSV with the columns gene_id and gene_name, one row per gene.
# Needs the rtracklayer package (BiocManager::install("rtracklayer")).
# GeneCountMerger/src/www/scripts/generate_gene_names.R does the same and also
# writes the .Rda file the Gene Count Merger reads.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1 || length(args) > 2) {
    cat("Usage: Rscript GeneidToNameFromGtf.R <input.gtf> [gene_names.csv]\n")
    quit(status = 1)
}
gtf_file_path <- args[1]
gene_names_out_csv <- if (length(args) == 2) args[2] else "gene_names.csv"

if (!file.exists(gtf_file_path)) stop("GTF file not found: ", gtf_file_path)
if (!requireNamespace("rtracklayer", quietly = TRUE)) {
    stop("The rtracklayer package is needed: BiocManager::install(\"rtracklayer\")")
}

gtf <- rtracklayer::import(gtf_file_path)
annotation <- as.data.frame(S4Vectors::mcols(gtf))
if (!"gene_id" %in% colnames(annotation)) stop("The GTF has no gene_id attribute.")
# A GTF without gene names keeps the id as the name.
if (!"gene_name" %in% colnames(annotation)) annotation$gene_name <- NA_character_

genes <- unique(annotation[!is.na(annotation$gene_id), c("gene_id", "gene_name")])
# one row per gene: a row with a name wins over one without
genes <- genes[order(genes$gene_id, is.na(genes$gene_name)), ]
genes <- genes[!duplicated(genes$gene_id), ]
genes$gene_name[is.na(genes$gene_name)] <- genes$gene_id[is.na(genes$gene_name)]

write.csv(genes, gene_names_out_csv, row.names = FALSE)
cat("Wrote", nrow(genes), "genes to", gene_names_out_csv, "\n")
