
# BAM files of the folder that have an index; reading a region needs one.
indexed_bam_files <- function(path) {
    bamfiles <- dir(path, "\\.bam$", full.names = TRUE)
    bamfiles[file.exists(paste0(bamfiles, ".bai")) |
             file.exists(sub("\\.bam$", ".bai", bamfiles))]
}

# Promoter window plotCorrelation() scores (its defaults).
correlation_upstream <- 2000L
correlation_downstream <- 500L

output$multiple_bamfiles <- reactive({
 
    req(my_values$base_dir)

    path <- my_values$base_dir
    bamfiles <- indexed_bam_files(path)

    if(length(bamfiles) > 1){
        return(TRUE)
    } else {
         return(FALSE)
    }

    
})
outputOptions(output, "multiple_bamfiles", suspendWhenHidden = FALSE)

replicate_heatmap_plot <- reactive({
    req(
        my_values$base_dir,
        input$sel_chromosome_heatmap_tab,
        input$bs_genome_input
    )
    chromosome <- trimws(input$sel_chromosome_heatmap_tab)
    validate(need(nzchar(chromosome), "Select a chromosome to generate the heatmap."))

    # path <- system.file("extdata", package="ATACseqQC", mustWork=TRUE)
    path <- my_values$base_dir
    bamfiles <- indexed_bam_files(path)
    req(length(bamfiles) > 1)
    available_chromosomes <- names(scanBamHeader(bamfiles[[1]])[[1]]$targets)
    validate(need(
        chromosome %in% available_chromosomes,
        "The selected chromosome is not present in the BAM files."
    ))
    
    #library(input$bs_genome_input, character.only = T)
    check_and_load_bioc_package(input$bs_genome_input)
    # library(TxDb.Hsapiens.UCSC.hg19.knownGene)
    tx_db <- tx_db_list[[input$bs_genome_input]]
    check_and_load_bioc_package(tx_db)
    txs <- transcripts(get(tx_db))

    # plotCorrelation() compares the samples on the promoters of the whole
    # chromosome, so the reads of every promoter are needed, not those of the
    # first megabase. Only reads starting inside a promoter window count, so
    # reading those windows gives the whole-chromosome result without loading
    # the chromosome. Windows closer than 1 kb are merged: a read is then
    # never returned for two of them.
    chromosome_length <- scanBamHeader(bamfiles[[1]])[[1]]$targets[[chromosome]]
    windows <- suppressWarnings(promoters(
        unique(txs[as.character(seqnames(txs)) == chromosome]),
        upstream = correlation_upstream, downstream = correlation_downstream
    ))
    validate(need(
        length(windows) > 0,
        "The selected gene model has no transcripts on this chromosome."
    ))
    windows <- GenomicRanges::reduce(
        GRanges(chromosome, IRanges(
            pmax(start(windows), 1L),
            pmin(end(windows), chromosome_length)
        )),
        min.gapwidth = 1001L
    )

    gals <- lapply(bamfiles, function(bamfile){
                param <- ScanBamParam(tag = character(0), which = windows)
                readGAlignments(bamfile, use.names=TRUE, param=param)
            })
    names(gals) <- sub("\\.bam$", "", basename(bamfiles))

    plotCorrelation(GAlignmentsList(gals), txs, seqlev = chromosome,
                    upstream = correlation_upstream, downstream = correlation_downstream)
})

output$plot_heatmap <- renderPlot(replicate_heatmap_plot())
register_publication_downloads(
    output, "download_replicate_heatmap",
    function() paste0("atacseq-replicate-correlation-", input$sel_chromosome_heatmap_tab),
    replicate_heatmap_plot, width = 8, height = 7
)
