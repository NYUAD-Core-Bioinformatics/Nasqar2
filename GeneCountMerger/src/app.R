library(shiny)
source("nasqar-project.R")
library(shinyBS)
library(parallel)
library(shinyjs)
library(sodium)
library(uuid)
library(readr)
library(tximport)

merge_count_frames <- function(frames) {
    if (!is.list(frames) || length(frames) == 0L) {
        stop("At least one count table is required.", call. = FALSE)
    }

    frames <- lapply(seq_along(frames), function(index) {
        frame <- as.data.frame(frames[[index]], check.names = FALSE)
        if (!"gene.ids" %in% names(frame)) {
            stop(sprintf("Count table %d has no gene.ids column.", index),
                 call. = FALSE)
        }
        identifiers <- trimws(as.character(frame$gene.ids))
        if (anyNA(identifiers) || any(!nzchar(identifiers))) {
            stop(sprintf("Count table %d contains an empty gene identifier.",
                         index),
                 call. = FALSE)
        }
        duplicated_ids <- unique(identifiers[duplicated(identifiers)])
        if (length(duplicated_ids) > 0L) {
            stop(
                sprintf(
                    "Count table %d contains duplicate gene identifiers: %s",
                    index,
                    paste(utils::head(duplicated_ids, 5L), collapse = ", ")
                ),
                call. = FALSE
            )
        }
        frame$gene.ids <- identifiers
        frame
    })

    sample_names <- unlist(lapply(frames, function(frame) {
        setdiff(names(frame), "gene.ids")
    }), use.names = FALSE)
    duplicated_samples <- unique(sample_names[duplicated(sample_names)])
    if (length(duplicated_samples) > 0L) {
        stop(
            sprintf(
                "Sample column names must be unique across files: %s",
                paste(duplicated_samples, collapse = ", ")
            ),
            call. = FALSE
        )
    }

    merged <- Reduce(
        function(left, right) {
            merge(left, right, by = "gene.ids", all = TRUE, sort = FALSE)
        },
        frames
    )
    count_columns <- setdiff(names(merged), "gene.ids")
    for (column in count_columns) {
        merged[[column]][is.na(merged[[column]])] <- 0
    }
    merged[order(merged$gene.ids), , drop = FALSE]
}


ui <- tagList(
    tags$head(
        # same icon as the NASQAR2 landing page
        tags$link(rel = "icon", type = "image/png", href = "CGSB-Logo.png"),
        tags$link(rel = "shortcut icon", type = "image/png", href = "CGSB-Logo.png"),
        tags$style(HTML(" .shiny-output-error-validation {color: darkred; } ")),
        tags$style(".mybuttonclass{background-color:#CD0000;} .mybuttonclass{color: #fff;} .mybuttonclass{border-color: #9E0000;}"),
        tags$style(".BoxArea2 { padding:19px; margin: 5px; border: 3px solid; border-color:#c7dbe6; border-radius:10px;}"),
        tags$style(".BoxArea3 { padding:19px; margin: 5px; border: 3px solid; border-color:#ced2d6; border-radius:10px;}"),
        includeCSS("www/custom.css"),
        includeScript("www/shinybs_fix.js")
    ),
    navbarPage(
        theme = shinythemes::shinytheme("cerulean"),
        inverse = T,
        title = "Gene Count Merger (Pre-processing)",
        tabPanel("Home",
            icon = icon("home"),
            useShinyjs(), # Set up shinyjs
            fluidRow(
                column(
                    4,
                    bsCollapse(
                        id = "input_collapse_panel", open = "data_panel", multiple = FALSE,
                        bsCollapsePanel(
                            title = "1. Input data", value = "data_panel", style = "primary",
                            # One question decides what the rest of the panel shows.
                            # The two private-space choices are removed by the
                            # server on a public instance.
                            nasqar_project_step_ui("counts-project"),
                            radioButtons("counts_source", "Where is your data?",
                                c(
                                    "Upload files" = "upload",
                                    "Files in the private space" = "private_files"
                                ),
                                selected = "upload"),
                            conditionalPanel(
                            condition = "input.counts_source!='savedProject'",
                            radioButtons("inputType", "What are you merging?",
                                c(
                                    "Raw gene counts" = "raw",
                                    "Kallisto estimated counts (.tsv)"              = "kallisto"
                                ),
                                selected = "raw"
                            ),
                            hr(),

                            # ---- RAW COUNTS ----
                            conditionalPanel(
                                "input.inputType == 'raw'",
                                radioButtons("mergeType", "How are the counts stored?",
                                    c(
                                        "One file per sample" = "single",
                                        "Two or more count matrices"       = "multiple"
                                    ),
                                    selected = "single"
                                ),
                                checkboxInput("hasHeader", "Files have header row", value = FALSE),
                                conditionalPanel(
                                    condition = "input.counts_source=='private_files'",
                                    div(
                                        style = "display:flex; gap:8px; align-items:flex-end;",
                                        div(style = "flex:1;",
                                            textAreaInput("private_count_files", "Count files in the private space (one per line)", value = "", rows = 4)
                                        ),
                                        div(style = "margin-bottom:15px;", shinyFiles::shinyFilesButton("browse_private_count_files", "Browse...", "Choose the count files in the private space", multiple = TRUE))
                                    ),
                                    helpText("Pick the files to merge with Browse (several at once) or paste their paths; files are read in place.")
                                ),
                                conditionalPanel(
                                    condition = "input.counts_source=='upload'",
                                    fileInput("datafile", "Count files (.csv, .txt or .tsv), several at once",
                                        accept = c(
                                            "text/csv",
                                            "text/comma-separated-values,text/plain",
                                            "text/tab-separated-values",
                                            ".csv", ".txt", ".tsv"
                                        ), multiple = TRUE
                                    )
                                ),
                                helpText("File names become the sample (column) names of the merged table.")
                            ),

                            # ---- KALLISTO ----
                            conditionalPanel(
                                "input.inputType == 'kallisto'",
                                conditionalPanel(
                                    condition = "input.counts_source=='private_files'",
                                    helpText("Kallisto files are uploaded: they cannot be read from the private space.")
                                ),
                                fileInput("kallistoFiles", "Kallisto output files, one per sample (.tsv)",
                                    accept  = c(".tsv", "text/tab-separated-values"),
                                    multiple = TRUE
                                ),
                                helpText("File names become the sample (column) names of the merged table.")
                            )
                            )
                        ),

                        # ------------------------------------------------------------------ #
                        # CONFIGURE panel
                        #   Raw mode    → column selectors (gene ID / count column)
                        #   Kallisto    → transcript-to-gene mapping (prebuilt or custom CSV)
                        # ------------------------------------------------------------------ #
                        bsCollapsePanel(
                            title = "2. Configure and merge", value = "column_panel", style = "info",

                            # ---- RAW: column selectors ----
                            conditionalPanel(
                                "input.inputType == 'raw'",
                                uiOutput("columnSelectionUI")
                            ),

                            # ---- KALLISTO: tx2gene mapping ----
                            conditionalPanel(
                                "input.inputType == 'kallisto'",
                                p(strong("Transcript-to-gene mapping:")),
                                radioButtons("tx2geneSource", "",
                                    c(
                                        "Use pre-built genome mapping" = "prebuilt",
                                        "Upload custom mapping (.csv)" = "custom"
                                    ),
                                    selected = "prebuilt"
                                ),
                                conditionalPanel(
                                    "input.tx2geneSource == 'prebuilt'",
                                    uiOutput("kallistoRefGenomeUI")
                                ),
                                conditionalPanel(
                                    "input.tx2geneSource == 'custom'",
                                    p("Upload a .csv with two columns:"),
                                    tags$ul(
                                        tags$li(strong("TX_NAME"), " – transcript IDs (must match those in the Kallisto output files)"),
                                        tags$li(strong("GENE_ID"), " – corresponding gene IDs")
                                    ),
                                    p("If not available in the pre-built options and you have a .gtf file for your genome,",
                                      a(href = "scripts/generate_tx2gene.R",
                                        "download this R script to generate a mapping.", download = NA, target = "_blank")),
                                    fileInput("tx2geneFile", "",
                                        accept  = c("text/csv", ".csv"),
                                        multiple = FALSE
                                    )
                                ),
                                uiOutput("tx2genePreviewUI")
                            ),
                            hr(),
                            checkboxInput("addGeneNames", "Retrieve gene names from ensembl ids", FALSE),
                            conditionalPanel(
                                "input.addGeneNames",
                                wellPanel(

                                    radioButtons("geneNamesSource", "",
                                        c(
                                            "Use pre-built gene name mapping" = "prebuilt",
                                            "Upload custom mapping (.csv)"    = "custom"
                                        ),
                                        selected = "prebuilt"
                                    ),
                                    conditionalPanel(
                                        "input.geneNamesSource == 'prebuilt'",
                                        uiOutput("refGenomeUI")
                                    ),
                                    conditionalPanel(
                                        "input.geneNamesSource == 'custom'",
                                        p("If not available in the options above and you have a .gtf file for your genome,",
                                          a(href = "scripts/generate_gene_names.R",
                                            "download this R script to generate a mapping.", download = NA, target = "_blank")),
                                        fileInput("gtfMappingFile", "Upload gene/id lookup table (.csv)",
                                            accept = c(
                                                "text/csv",
                                                "text/comma-separated-values,text/plain",
                                                ".csv"
                                            ), multiple = F
                                        )
                                    ),
                                    uiOutput("geneNamesPreviewUI"),

                                    radioButtons("geneNameColumn", "",
                                        c(
                                            "Add gene.names column after gene ids" = "add",
                                            "Replace gene ids column by gene names" = "replace"
                                        ),
                                        selected = "replace"
                                    )
                                )
                            ),
                            conditionalPanel(
                                "output.filesUploaded",
                                actionButton("upload_data", "Merge files", icon = icon("play"), class = "btn-primary", style = "color:#fff;")
                            ),
                            conditionalPanel(
                                "output.filesMerged",
                                hr(),
                                wellPanel(
                                    style = "background-color: #ffffff;",
                                    uiOutput("tab")
                                )
                            )
                        )
                    ) # bscollapse
                ), # column
                column(
                    8,
                    mainPanel(
                        width = 12,
                        tabsetPanel(
                            id = "tabs",
                            tabPanel(
                                "User Guide",
                                hr(),
                                includeMarkdown("guide_intro.md"),
                                hr(),
                                # wellPanel(
                                h3(style = "font-size:20px; font-weight:600;", "Input files"),
                                tags$div(
                                    class = "BoxArea2",
                                    h5(strong("A) Raw counts")),
                                    p("Upload one count file per sample. Each file must have:"),
                                    tags$ul(
                                        tags$li("Column 1 – gene IDs (must match across all files)"),
                                        tags$li("Column 2 – raw read counts for that sample"),
                                        tags$li(strong("No header row"), " by default (tick ", em("Files have header row"), " if your files include column names)")
                                    ),
                                    fluidRow(
                                        column(
                                            12,
                                            p(strong("Example input files (no header):")),
                                            column(
                                                3,
                                                p(strong(tags$em("File 1 of 8: ")), "CT6_1.txt"),
                                                tags$table(
                                                    class = "table table-bordered table-condensed",
                                                    style = "width:100%; font-size:12px; background-color:#fff;",
                                                    tags$tbody(
                                                        tags$tr(tags$td("ENSMUSG00000000001"), tags$td("27")),
                                                        tags$tr(tags$td("ENSMUSG00000000003"), tags$td("0")),
                                                        tags$tr(tags$td("ENSMUSG00000000028"), tags$td("155")),
                                                        tags$tr(tags$td("ENSMUSG00000000037"), tags$td("5")),
                                                        tags$tr(tags$td("..."),               tags$td("..."))
                                                    )
                                                )
                                            ),
                                            column(
                                                3,
                                                p(strong(tags$em("File 2 of 8: ")), "CT6_2.txt"),
                                                tags$table(
                                                    class = "table table-bordered table-condensed",
                                                    style = "width:100%; font-size:12px; background-color:#fff;",
                                                    tags$tbody(
                                                        tags$tr(tags$td("ENSMUSG00000000001"), tags$td("31")),
                                                        tags$tr(tags$td("ENSMUSG00000000003"), tags$td("0")),
                                                        tags$tr(tags$td("ENSMUSG00000000028"), tags$td("203")),
                                                        tags$tr(tags$td("ENSMUSG00000000037"), tags$td("8")),
                                                        tags$tr(tags$td("..."),               tags$td("..."))
                                                    )
                                                )
                                            ),
                                            column(
                                                6,
                                                p("etc ...")
                                            )
                                        ),
                                        div(style = "clear:both;")
                                    ),
                                    p(strong("Note: "), "File names are used as sample (column) names in the output table. Column names can be edited after merging."),
                                    hr(),
                                    h5(strong("B) Kallisto")),
                                    p("Upload all Kallisto output files (one file per sample)."),
                                    fluidRow(
                                        column(
                                            12,
                                            p(strong("Example input files:")),
                                            column(
                                                5,
                                                p(strong(tags$em("File 1 of N: ")), "sample1.tsv"),
                                                tags$table(
                                                    class = "table table-bordered table-condensed",
                                                    style = "width:100%; font-size:12px; background-color:#fff;",
                                                    tags$thead(
                                                        tags$tr(style = "background-color:#f5f5f5;",
                                                            tags$th("target_id"),
                                                            tags$th("length"),
                                                            tags$th("eff_length"),
                                                            tags$th("est_counts"),
                                                            tags$th("tpm")
                                                        )
                                                    ),
                                                    tags$tbody(
                                                        tags$tr(tags$td("ENSMUST00000193812"), tags$td("1070"), tags$td("880.305"), tags$td("0"),       tags$td("0")),
                                                        tags$tr(tags$td("ENSMUST00000082908"), tags$td("110"),  tags$td("34.085"),  tags$td("0"),       tags$td("0")),
                                                        tags$tr(tags$td("ENSMUST00000162897"), tags$td("4153"), tags$td("3963.3"),  tags$td("0"),       tags$td("0")),
                                                        tags$tr(tags$td("ENSMUST00000195166"), tags$td("3012"), tags$td("3264.45"), tags$td("1.00032"), tags$td("0.1035")),
                                                        tags$tr(tags$td("ENSMUST00000194454"), tags$td("2351"), tags$td("2908.04"), tags$td("1"),       tags$td("0.1161")),
                                                        tags$tr(tags$td("..."),                tags$td("..."),  tags$td("..."),     tags$td("..."),     tags$td("..."))
                                                    )
                                                )
                                            ),
                                            column(
                                                3,
                                                p("etc ...")
                                            )
                                        ),
                                        div(style = "clear:both;")
                                    ),
                                    tags$ul(
                                        tags$li("A transcript-to-gene (tx2gene) mapping is required to summarise transcript-level estimates to gene level."),
                                        tags$li("Choose a pre-built mapping for a supported genome, or upload a custom two-column CSV with columns ", strong("TX_NAME"), " and ", strong("GENE_ID"), "."),
                                        tags$li("If you have a .gtf file for your genome, ", a(href = "scripts/generate_tx2gene.R", "download this R script to generate a mapping.", download = NA, target = "_blank")),
                                        tags$li("After upload, a ", strong("preview of the first uploaded file (first 6 rows)"), " is shown automatically.")
                                    ),
                                    p(strong("Note: "), "File names are used as sample (column) names. Column names can be edited after merging.")
                                ),
                                column(12, hr()),
                                h3(style = "font-size:20px; font-weight:600;", "Output file"),
                                div(style = "clear:both;"),
                                tags$div(
                                    class = "BoxArea2",
                                    p(strong("Output depending on options selected:")),
                                    p("The merged output is a ", strong("tab-separated CSV with a header row"), ". Column 1 contains gene IDs (or names if replaced); remaining columns are sample counts named after the uploaded file names."),
                                    column(
                                        12,
                                        p(strong(em("A) Without renaming/converting genes (Default)"))),
                                        tags$div(style = "overflow-x:auto;",
                                            tags$table(
                                                class = "table table-bordered table-condensed",
                                                style = "width:auto; font-size:12px; background-color:#fff;",
                                                tags$thead(tags$tr(style = "background-color:#f5f5f5;",
                                                    tags$th("gene.ids"),            tags$th("CT6_1"), tags$th("CT6_2"), tags$th("CT6_3"), tags$th("...")
                                                )),
                                                tags$tbody(
                                                    tags$tr(tags$td("ENSMUSG00000000001"), tags$td("27"),  tags$td("31"),  tags$td("18"),  tags$td("...")),
                                                    tags$tr(tags$td("ENSMUSG00000000003"), tags$td("0"),   tags$td("0"),   tags$td("0"),   tags$td("...")),
                                                    tags$tr(tags$td("ENSMUSG00000000028"), tags$td("155"), tags$td("203"), tags$td("98"),  tags$td("...")),
                                                    tags$tr(tags$td("ENSMUSG00000000037"), tags$td("5"),   tags$td("8"),   tags$td("3"),   tags$td("...")),
                                                    tags$tr(tags$td("..."),               tags$td("..."), tags$td("..."), tags$td("..."), tags$td("..."))
                                                )
                                            )
                                        )
                                    ),
                                    column(
                                        12,
                                        hr()
                                    ),
                                    column(
                                        12,
                                        p(strong(em("B) Retrieve gene names (replace), E.g. output file"))),
                                        tags$div(style = "overflow-x:auto;",
                                            tags$table(
                                                class = "table table-bordered table-condensed",
                                                style = "width:auto; font-size:12px; background-color:#fff;",
                                                tags$thead(tags$tr(style = "background-color:#f5f5f5;",
                                                    tags$th("gene.names"), tags$th("CT6_1"), tags$th("CT6_2"), tags$th("CT6_3"), tags$th("...")
                                                )),
                                                tags$tbody(
                                                    tags$tr(tags$td("Gnai3"), tags$td("27"),  tags$td("31"),  tags$td("18"),  tags$td("...")),
                                                    tags$tr(tags$td("Pbsn"),  tags$td("0"),   tags$td("0"),   tags$td("0"),   tags$td("...")),
                                                    tags$tr(tags$td("Cdc45"), tags$td("155"), tags$td("203"), tags$td("98"),  tags$td("...")),
                                                    tags$tr(tags$td("Hira"),  tags$td("5"),   tags$td("8"),   tags$td("3"),   tags$td("...")),
                                                    tags$tr(tags$td("..."),   tags$td("..."), tags$td("..."), tags$td("..."), tags$td("..."))
                                                )
                                            )
                                        )
                                    ),
                                    column(
                                        12,
                                        hr()
                                    ),
                                    column(
                                        12,
                                        p(strong(em("C) Retrieve gene names (add), E.g. output file"))),
                                        tags$div(style = "overflow-x:auto;",
                                            tags$table(
                                                class = "table table-bordered table-condensed",
                                                style = "width:auto; font-size:12px; background-color:#fff;",
                                                tags$thead(tags$tr(style = "background-color:#f5f5f5;",
                                                    tags$th("gene.ids"),            tags$th("gene.names"), tags$th("CT6_1"), tags$th("CT6_2"), tags$th("CT6_3"), tags$th("...")
                                                )),
                                                tags$tbody(
                                                    tags$tr(tags$td("ENSMUSG00000000001"), tags$td("Gnai3"), tags$td("27"),  tags$td("31"),  tags$td("18"),  tags$td("...")),
                                                    tags$tr(tags$td("ENSMUSG00000000003"), tags$td("Pbsn"),  tags$td("0"),   tags$td("0"),   tags$td("0"),   tags$td("...")),
                                                    tags$tr(tags$td("ENSMUSG00000000028"), tags$td("Cdc45"), tags$td("155"), tags$td("203"), tags$td("98"),  tags$td("...")),
                                                    tags$tr(tags$td("ENSMUSG00000000037"), tags$td("Hira"),  tags$td("5"),   tags$td("8"),   tags$td("3"),   tags$td("...")),
                                                    tags$tr(tags$td("..."),               tags$td("..."),   tags$td("..."), tags$td("..."), tags$td("..."), tags$td("..."))
                                                )
                                            )
                                        )
                                    ),
                                    div(style = "clear:both;")
                                ),
                                column(12, hr()),
                                h3(style = "font-size:20px; font-weight:600;", "Continue with the analysis"),
                                div(style = "clear:both;"),
                                tags$div(
                                    class = "BoxArea2",
                                    p("Once the files are merged, buttons appear under the Merge button that open ",
                                      strong("DESeq2Shiny"), " or ", strong("START"),
                                      " with the merged counts already loaded, so there is nothing to download and upload again."),
                                    p(strong("Sample names must follow the pattern sampleName_replicateNumber"),
                                      ", for example kidneyA_1 and kidneyA_2, with no special characters other than the underscore. ",
                                      "The Output tab warns when they do not and lets you edit them."),
                                    div(style = "clear:both;")
                                ),
                                includeMarkdown("guide_private.md")
                            ),
                            tabPanel(
                                "Output",
                                h4(p(strong("Merged counts"))),
                                hr(),
                                conditionalPanel(
                                    "output.filesMerged",
                                    conditionalPanel(
                                        "!output.columnNamesValid",
                                        div(
                                            class = "alert alert-warning",
                                            p(strong("Sample names are NOT valid for use in our analysis apps")),
                                            p("Edit the column names so they are of the following format:"),
                                            tags$ul(
                                                tags$li(strong("sampleName_replicateNumber. Eg: kidneyA_1, kidneyA_2, liver_1, liver_2, etc ...")),
                                                tags$li(strong("do NOT use any special characters in sample names except underscore'_' to denote replicate numbers"))
                                            )
                                        )
                                    ),
                                    bsCollapse(
                                        id = "editCols_collapse_panel", multiple = FALSE,
                                        bsCollapsePanel(
                                            title = "Edit Column Names", value = "editCols_panel", style = "primary",
                                            uiOutput("editColumnNamesView")
                                        )
                                    ),
                                    uiOutput("projectSavedNote"),
                                    p(
                                        downloadLink("downloadData", "Download Merged File", class = "btn btn-warning", style = "color: #fff; background-color: #9E0000; border-color: #9E0000")
                                    ),
                                    hr(),
                                    DT::DTOutput("contents")
                                ),
                                conditionalPanel(
                                    "!output.filesMerged",
                                    p(
                                        # verbatimTextOutput("mergeStatus")
                                        uiOutput("mergeStatus")
                                    ),
                                    h4(p(em(
                                        # verbatimTextOutput("mergeStatus")
                                    ), style = "color:#f56a6a;"))
                                )
                            )
                        )
                    )
                )
            ) # fluidrow
        ), # tabpanel
        # private instance only; removed by the server otherwise
        tabPanel(
            "Project files",
            icon = icon("folder-open"),
            div(class = "nasqar-project-private", style = "padding: 0 15px;",
                h3("Saved files of this project"),
                nasqar_project_files_ui(save_all = FALSE)
            )
        ),
        tabPanel(
            "Terms of Use",
            fluidRow(
                column(10,
                    offset = 1,
                    includeMarkdown("termsConditions.Rmd")
                )
            )
        ),


        ## ==================================================================================== ##
        ## FOOTER
        ## ==================================================================================== ##
        footer = p(
            hr(), p("Gene Count Merger created by ", "Core Bioinformatics Team", " of ", align = "center", width = 4),
            p(("Center for Genomics and Systems Biology, NYU Abu Dhabi"), align = "center", width = 4),
            p(("Copyright (C) 2018, code licensed under GPLv3"), align = "center", width = 4)
        )
    ) # end navbarpage
) # end taglist




options(shiny.maxRequestSize = 60 * 1024^2)
# Define server logic required to draw a histogram ----
server <- function(input, output, session) {
    observe({
        myValues$status <- "Upload file(s) first"
    })

    myValues <- reactiveValues()

    # Private-space projects: projects/<name>/GeneCountMerger (shared convention)
    source("nasqar-project.R", local = TRUE)
    project_app <- "GeneCountMerger"
    private_space <- nasqar_project_available(project_app)
    # Reopening a project and its files page exist in a private instance only.
    if (!private_space) {
        shinyjs::runjs("$('input[name=counts_source][value=savedProject]').closest('.radio').remove()")
        # only "Upload files" is left: a one-choice question is not worth asking
        shinyjs::hide("counts_source")
        shinyjs::runjs("$('.navbar-nav a[data-value=\\'Project files\\']').parent().remove()")
    }
    current_project_name <- function() {
        name <- input$nasqar_project_name
        if (!(private_space && !is.null(name) && nzchar(trimws(name)))) return(paste0("session-", session$token))
        # checked on every write: another session may have taken the name since
        nasqar_project_session_name(project_app, trimws(name), session, fallback = "counts-project")
    }
    restored_merged <- reactiveVal(NULL)
    skip_next_save <- FALSE
    # The count files behind the project's table and the merge settings, saved
    # with it so a reopened project can merge again without a new upload.
    project_inputs <- NULL
    restored_settings <- reactiveVal(NULL)
    merge_setting_ids <- c("mergeType", "hasHeader", "idColumn", "countColumn", "addGeneNames",
                           "geneNamesSource", "refGenome", "geneNameColumn")
    keep_project_inputs <- function(inFile) {
        if (!private_space) return(invisible())
        settings <- lapply(setNames(merge_setting_ids, merge_setting_ids), function(id) input[[id]])
        if (identical(input$counts_source, "private_files")) {
            files <- inFile$datapath   # already in the private space: read in place
            # still the uploads kept from an earlier merge (a reopened project)
            uploaded <- isTRUE(project_inputs$uploaded) && setequal(files, project_inputs$files)
        } else {
            dir <- nasqar_project_dir(project_app, current_project_name(), fallback = "counts-project")
            inputs_dir <- file.path(normalizePath(dir, winslash = "/", mustWork = FALSE), "inputs")
            dir.create(inputs_dir, recursive = TRUE, showWarnings = FALSE, mode = "0700")
            # keep the uploaded names: they are the sample names of the table
            targets <- file.path(inputs_dir, basename(inFile$name))
            copied <- file.copy(inFile$datapath, targets, overwrite = TRUE)
            if (!all(copied)) {
                showNotification("The uploaded count files could not all be saved in the project.", type = "warning", duration = 10)
            }
            files <- targets[copied]
            # files an earlier merge saved here and this one no longer uses
            stale <- setdiff(project_inputs$files[startsWith(project_inputs$files %||% character(0), paste0(inputs_dir, "/"))], files)
            if (length(stale)) file.remove(stale[file.exists(stale)])
            uploaded <- TRUE
        }
        project_inputs <<- list(files = files, settings = settings, uploaded = uploaded)
        invisible()
    }

    # Private data root: input files read in place (private instance only)
    data_root <- Sys.getenv("NASQAR_CONTAINER_DATA_ROOT", unset = "")
    data_root <- if (nzchar(data_root)) normalizePath(data_root, winslash = "/", mustWork = FALSE) else NULL
    if (!is.null(data_root)) {
        browse_roots <- nasqar_browse_roots   # a function: the open project comes first
        shinyFiles::shinyFileChoose(input, "browse_private_count_files", roots = browse_roots, session = session)
        observeEvent(input$browse_private_count_files, {
            selected <- tryCatch(shinyFiles::parseFilePaths(browse_roots, input$browse_private_count_files), error = function(e) NULL)
            if (!is.null(selected) && nrow(selected)) {
                updateTextAreaInput(session, "private_count_files", value = paste(as.character(selected$datapath), collapse = "\n"))
            }
        }, ignoreInit = TRUE)
    } else {
        removeUI(selector = "#browse_private_count_files")
        shinyjs::runjs("$('input[name=counts_source][value=private_files]').closest('.radio').remove()")
    }
    # Selected data-root files, in the same shape as a multi-file upload.
    data_root_files <- function() {
        lines <- trimws(unlist(strsplit(input$private_count_files %||% "", "\n", fixed = TRUE)))
        lines <- lines[nzchar(lines)]
        shiny::validate(need(length(lines) > 0, "Select at least one file in the private space."))
        files <- vapply(lines, function(path) {
            tryCatch(nasqar_private_path(path, what = "count file"), error = function(e) shiny::validate(need(FALSE, conditionMessage(e))))
        }, character(1), USE.NAMES = FALSE)
        data.frame(name = basename(files), size = file.info(files)$size, type = "", datapath = files, stringsAsFactors = FALSE)
    }

    observeEvent(myValues$mergedData, {
        if (!private_space || is.null(myValues$mergedData)) return()
        # the table just read back from a project is already saved; later
        # changes (renamed columns) are saved again
        if (skip_next_save) { skip_next_save <<- FALSE; return() }
        dir <- nasqar_project_dir(project_app, current_project_name(), fallback = "counts-project")
        merged_file <- file.path(dir, "merged-counts.csv")
        utils::write.csv(myValues$mergedData, merged_file, row.names = FALSE)
        label <- sprintf("%d samples", ncol(myValues$mergedData) - 1L)
        nasqar_project_state_write(dir, project_app, nasqar_project_name(dir), "merged", input_label = label, merged_file = merged_file,
                                   input_files = project_inputs$files, merge_settings = project_inputs$settings)
        # also under downloads/, so it shows on the Project files page
        nasqar_project_save_output(merged_file, "merged-counts.csv", session)
        project_saved(list(name = nasqar_project_name(dir), uploaded = isTRUE(project_inputs$uploaded)))
        project_refresh(nasqar_project_name(dir))
    })
    project_saved <- reactiveVal(NULL)
    output$projectSavedNote <- renderUI({
        saved <- project_saved()
        if (!private_space || is.null(saved)) return(NULL)
        div(class = "alert alert-success", style = "margin-bottom:12px;",
            icon("check-circle"), " Saved in the private space as project ", strong(saved$name),
            ". The file is ",
            tags$code(file.path("projects", saved$name, project_app, "downloads", "merged-counts.csv")),
            ": pick it in DESeq2 under ", em("Counts file in the private space"),
            ", or see it on the ", strong("Project files"), " page. Renaming columns saves it again.",
            if (isTRUE(saved$uploaded)) tagList(" The uploaded count files are kept in ",
                tags$code(file.path("projects", saved$name, project_app, "inputs")),
                ": reopening the project fills them in, so you can merge again without uploading them."))
    })

    project_refresh <- nasqar_project_server(input, output, session, project_app, on_restore = function(state, dir) {
        if (!identical(state$app, project_app)) return("this project belongs to another application")
        if (is.null(state$merged_file) || !file.exists(state$merged_file)) return("the project's merged table is missing")
        restored_merged(TRUE)
        skip_next_save <<- TRUE
        myValues$mergedData <- utils::read.csv(state$merged_file, check.names = FALSE, stringsAsFactors = FALSE)
        myValues$fileUrl <- file.path(nasqarExchangeDir(), paste0(UUIDgenerate(), ".csv"))
        files <- unlist(state$input_files %||% character(0))
        if (length(files) && all(file.exists(files))) {
            settings <- state$merge_settings %||% list()
            project_inputs <<- list(files = files, settings = settings,
                                    uploaded = all(startsWith(files, paste0(normalizePath(dir, winslash = "/", mustWork = FALSE), "/inputs/"))))
            restored_settings(settings)
            updateRadioButtons(session, "counts_source", selected = "private_files")
            updateRadioButtons(session, "inputType", selected = "raw")
            if (!is.null(settings$mergeType)) updateRadioButtons(session, "mergeType", selected = settings$mergeType)
            if (!is.null(settings$hasHeader)) updateCheckboxInput(session, "hasHeader", value = isTRUE(settings$hasHeader))
            if (!is.null(settings$addGeneNames)) updateCheckboxInput(session, "addGeneNames", value = isTRUE(settings$addGeneNames))
            if (!is.null(settings$geneNamesSource)) updateRadioButtons(session, "geneNamesSource", selected = settings$geneNamesSource)
            if (!is.null(settings$geneNameColumn)) updateRadioButtons(session, "geneNameColumn", selected = settings$geneNameColumn)
            updateTextAreaInput(session, "private_count_files", value = paste(files, collapse = "\n"))
            showNotification("The project's count files are filled in: change the settings and press Merge files to merge them again.",
                             type = "message", duration = 12)
        }
        updateTabsetPanel(session, "tabs", selected = "Output")
        NULL
    })

    # ---------------------------------------------------------------------- #
    # tx2gene preview – loads the first 6 rows from whichever source is active
    # ---------------------------------------------------------------------- #
    tx2genePreviewReactive <- reactive({
        if (!isTRUE(input$inputType == "kallisto")) return(NULL)

        if (isTRUE(input$tx2geneSource == "prebuilt")) {
            rda_path <- paste0("www/tx2gene/", input$kallistoRefGenome, ".Rda")
            if (!file.exists(rda_path)) return(NULL)
            e <- new.env(parent = emptyenv())
            load(rda_path, envir = e)
            return(head(e$tx2gene, 6))
        } else {
            if (is.null(input$tx2geneFile)) return(NULL)
            tbl <- tryCatch(
                read.csv(input$tx2geneFile$datapath, header = TRUE,
                         colClasses = c("character", "character"),
                         strip.white = TRUE),
                error = function(e) NULL
            )
            if (is.null(tbl) || ncol(tbl) < 2) return(NULL)
            colnames(tbl)[1:2] <- c("TX_NAME", "GENE_ID")
            return(head(tbl, 6))
        }
    })

    # Dynamically list only the tx2gene .Rda files that actually exist on disk
    output$kallistoRefGenomeUI <- renderUI({
        choices <- tools::file_path_sans_ext(
            list.files("www/tx2gene", pattern = "\\.Rda$")
        )
        selectInput("kallistoRefGenome", "Select pre-built tx2gene mapping:",
                    choices  = choices,
                    selected = choices[1])
    })

    # Dynamically list only the gene name .Rda files that actually exist on disk
    output$refGenomeUI <- renderUI({
        choices <- tools::file_path_sans_ext(
            list.files("www/gene_names", pattern = "\\.Rda$")
        )
        restored <- restored_settings()$refGenome
        selectInput("refGenome", "Select pre-built gene name mapping:",
                    choices  = choices,
                    selected = if (!is.null(restored) && restored %in% choices) restored else choices[1])
    })

    output$tx2genePreviewUI <- renderUI({
        preview <- tx2genePreviewReactive()
        if (is.null(preview)) return(NULL)
        tagList(
            hr(),
            p(strong("Mapping preview (first 6 rows):")),
            tableOutput("tx2genePreviewTable")
        )
    })

    output$tx2genePreviewTable <- renderTable({
        tx2genePreviewReactive()
    }, bordered = TRUE, striped = TRUE, hover = TRUE, width = "100%")

    # ---------------------------------------------------------------------- #
    # Gene names preview – first 6 rows from whichever source is active
    # ---------------------------------------------------------------------- #
    geneNamesPreviewReactive <- reactive({
        if (!isTRUE(input$addGeneNames)) return(NULL)

        if (isTRUE(input$geneNamesSource == "prebuilt")) {
            rda_path <- paste0("www/gene_names/", input$refGenome, ".Rda")
            if (!file.exists(rda_path)) return(NULL)
            e <- new.env(parent = emptyenv())
            load(rda_path, envir = e)
            return(head(e$geneid2name, 6))
        } else {
            if (is.null(input$gtfMappingFile)) return(NULL)
            tbl <- tryCatch(
                read.csv(input$gtfMappingFile$datapath, header = TRUE,
                         colClasses = c("character", "character"),
                         strip.white = TRUE),
                error = function(e) NULL
            )
            if (is.null(tbl) || ncol(tbl) < 2) return(NULL)
            colnames(tbl)[1:2] <- c("GENE_ID", "GENE_NAME")
            return(head(tbl, 6))
        }
    })

    output$geneNamesPreviewUI <- renderUI({
        preview <- geneNamesPreviewReactive()
        if (is.null(preview)) return(NULL)
        tagList(
            hr(),
            p(strong("Mapping preview (first 6 rows):")),
            tableOutput("geneNamesPreviewTable")
        )
    })

    output$geneNamesPreviewTable <- renderTable({
        geneNamesPreviewReactive()
    }, bordered = TRUE, striped = TRUE, hover = TRUE, width = "100%")

    output$mergeStatus <- renderUI({
        div(
            class = "alert alert-danger",
            strong(myValues$status)
        )
    })

    observeEvent(input$viewRenameColumns, {
        toggle("editColumnNamesView", TRUE)
    })

    # Auto-open the Configure panel when Kallisto abundance.tsv files are uploaded,
    # mirroring the raw-mode behaviour (inputDataReactive opens it for raw files).
    observeEvent(input$kallistoFiles, {
        req(input$kallistoFiles)
        updateCollapse(session,
            id = "input_collapse_panel", open = "column_panel",
            style = list("column_panel" = "info", "data_panel" = "success")
        )
    })

    # Trigger that increments each time the Edit Column Names panel is opened.
    # renderUI observes this trigger (not myValues$mergedData) so that the
    # textboxes are only rebuilt when the panel opens – never while the user
    # is actively typing inside them.
    # Increments each time the Edit Column Names panel is opened so renderUI
    # gets fresh input IDs — Shiny never restores a stale cached value.
    editColsTrigger <- reactiveVal(0)
    observeEvent(input$editCols_collapse_panel, {
        if ("editCols_panel" %in% input$editCols_collapse_panel) {
            editColsTrigger(editColsTrigger() + 1)
        }
    })

    output$editColumnNamesView <- renderUI({
        trigger     <- editColsTrigger()
        columnNames <- isolate(colnames(myValues$mergedData))
        req(length(columnNames) > 0)

        outputUI <- lapply(seq_along(columnNames), function(i) {
            id <- paste0("textboxColumns", i, "_", trigger)
            div(style = "margin-bottom: 12px;",
                tags$label(
                    style = "display:block; font-weight:600;",
                    paste0("Column ", i, ":  "),
                    tags$small(style = "font-weight:normal; color:#555;",
                               columnNames[i])
                ),
                tags$input(
                    id       = id,
                    type     = "text",
                    class    = "form-control",
                    value    = columnNames[i],
                    style    = "width:100%;",
                    disabled = if (i == 1) NA else NULL
                )
            )
        })

        outputUI[[length(outputUI) + 1]] <- tags$br()
        outputUI[[length(outputUI) + 2]] <- actionButton("saveColumnNames", "Save")

        wellPanel(style = "overflow-x: auto;", outputUI)
    })

    observeEvent(input$saveColumnNames, {
        req(myValues$mergedData)
        trigger     <- isolate(editColsTrigger())
        newColNames <- sapply(seq_along(colnames(myValues$mergedData)), function(i) {
            val <- input[[paste0("textboxColumns", i, "_", trigger)]]
            if (is.null(val) || nchar(trimws(val)) == 0) colnames(myValues$mergedData)[i] else val
        })
        colnames(myValues$mergedData) <- newColNames
        updateCollapse(session, id = "editCols_collapse_panel", close = "editCols_panel")
    })


    handoffLink <- function(label, path, token, style = "width: 100%;") {
        basePath <- Sys.getenv("NASQAR_CONTAINER_BASE_PATH", unset = "")
        handoffPath <- paste0(basePath, path, "?countsdata=", token, nasqar_project_handoff_query(session))
        a(
            label,
            href = handoffPath,
            `data-handoff-path` = handoffPath,
            onclick = paste(
                "this.href = window.location.origin +",
                "this.getAttribute('data-handoff-path');"
            ),
            class = "btn btn-success",
            target = "_blank",
            style = style
        )
    }

    nasqarExchangeDir <- function() {
        path <- file.path(dirname(tempdir(check = TRUE)), "nasqar_exchange")
        dir.create(path, recursive = TRUE, showWarnings = FALSE, mode = "0700")
        normalizePath(path, mustWork = TRUE)
    }

    output$tab <- renderUI({
        if (is.null(myValues$fileUrl)) return(NULL)
        if (is.null(myValues$startAppFileUrl)) return(NULL)
        analysisCard <- tags$div(
            class = "BoxArea3 analysis-handoff-card",
            style = "text-align: center;",
            p(strong("Bulk RNA")),
            div(
                class = "alert alert-info",
                style = "text-align: left; font-size: 13px;",
                p(
                    style = "margin-bottom: 0;",
                    strong("Gene columns: "),
                    code("gene.ids"), " is required; ",
                    code("gene.names"), " is optional. Neither column is",
                    "treated as count data."
                )
            ),
            h4(strong("DESeq2Shiny")),
            p(
                style = "text-align: left; font-size: 13px;",
                "Define biological groups and contrasts using the sample",
                "metadata uploaded in DESeq2Shiny."
            ),
            handoffLink(
                "Open DESeq2Shiny",
                "/deseq2shiny/",
                encryptUrlParam(myValues$fileUrl)
            ),
            hr(),
            h4(strong("START")),
            div(
                class = "alert alert-info",
                style = "text-align: left; font-size: 13px;",
                textOutput("startHandoffNote", inline = TRUE)
            ),
            uiOutput("startHandoffLink")
        )

        tagList(
            h4(strong("Transcriptome Analysis (Optional):")),
            p("Continue to a compatible bulk RNA-seq application."),
            p(strong("Your merged counts data will be automatically loaded")),
            fluidRow(
                column(10, offset = 1, analysisCard)
            )
        )
    })

    encryptUrlParam <- function(paramStr) {
        pubkeyHex <- read_file("public.txt")
        pubkey <- hex2bin(pubkeyHex)

        # Plain text, never a serialized R object: the receiving app must not
        # unserialize bytes that arrive in a URL.
        msg <- charToRaw(enc2utf8(paramStr))
        ciphertext <- simple_encrypt(msg, pubkey)

        bin2hex(ciphertext)
    }

    output$contents <- DT::renderDT(
        {
            if (!is.null(myValues$mergedData)) myValues$mergedData
        },
        filter  = "none",
        options = list(scrollX = TRUE, pageLength = 10)
    )

    # a plain download: the merged table is already saved in the project, so no
    # second copy is kept under another name
    output$downloadData <- shiny::downloadHandler(
        filename = function() {
            paste("data-", Sys.Date(), ".csv", sep = "")
        },
        content = function(con) {
            write.csv(myValues$mergedData, con, row.names = FALSE)
        }
    )

    inputDataReactive <- reactive({
        inFile <- if (identical(input$counts_source, "private_files")) data_root_files() else input$datafile
        if (is.null(inFile)) {
            return(NULL)
        }

        updateCollapse(session,
            id = "input_collapse_panel", open = "column_panel",
            style = list(
                "column_panel" = "info",
                "data_panel" = "success"
            )
        )

        return(inFile)
    })


    # Detect column names/indices from the first uploaded file
    fileColumnsReactive <- reactive({
        inFile <- if (identical(input$counts_source, "private_files")) {
            tryCatch(data_root_files(), error = function(e) NULL)
        } else input$datafile
        if (is.null(inFile) || !nrow(inFile)) return(NULL)

        useHeader <- isTRUE(input$hasHeader)

        sep <- "\t"
        firstFile <- tryCatch(
            read.csv(inFile$datapath[1], header = useHeader, sep = "\t", nrows = 5),
            error = function(e) NULL
        )
        if (is.null(firstFile) || ncol(firstFile) < 2) {
            sep <- ","
            firstFile <- tryCatch(
                read.csv(inFile$datapath[1], header = useHeader, sep = ",", nrows = 5),
                error = function(e) NULL
            )
        }

        if (is.null(firstFile)) return(NULL)

        if (useHeader) {
            cols <- colnames(firstFile)
        } else {
            cols <- paste0("Column ", seq_len(ncol(firstFile)))
        }

        list(cols = cols, ncols = length(cols))
    })

    output$columnSelectionUI <- renderUI({
        colInfo <- fileColumnsReactive()

        if (is.null(colInfo)) {
            return(p(em("Upload files first to see column options."), style = "color:#888;"))
        }

        cols <- colInfo$cols
        choices <- setNames(as.list(seq_along(cols)), cols)
        defaultCount <- if (length(cols) >= 2) 2 else 1
        restored <- isolate(restored_settings())
        defaultId <- 1
        if (!is.null(restored$idColumn) && as.integer(restored$idColumn) <= length(cols)) defaultId <- restored$idColumn
        if (!is.null(restored$countColumn) && as.integer(restored$countColumn) <= length(cols)) defaultCount <- restored$countColumn

        tagList(
            p("Specify which columns in your files contain gene IDs and counts:"),
            selectInput("idColumn", "Gene ID Column:", choices = choices, selected = defaultId),
            if (input$mergeType == "single") {
                selectInput("countColumn", "Count Column:", choices = choices, selected = defaultCount)
            }
        )
    })

    analyzeDataReactive <-
        eventReactive(input$upload_data,
            ignoreNULL = FALSE,
            {
                removeNotification("errorNotify")

                isKallisto <- isTRUE(input$inputType == "kallisto")

                if (isKallisto) {
                    # ------------------------------------------------------------------ #
                    # KALLISTO PATH – import estimated counts from abundance.h5 via tximport
                    # ------------------------------------------------------------------ #
                    tx2geneReady <- isTRUE(input$tx2geneSource == "prebuilt") || !is.null(input$tx2geneFile)
                    if (is.null(input$kallistoFiles) || !tx2geneReady) {
                        return(NULL)
                    }

                    progress <- Progress$new(session, min = 0, max = 1)
                    on.exit(progress$close())
                    progress$set(message = "Importing Kallisto counts via tximport ...")

                    suppressWarnings(
                        validate(need(
                            tryCatch(
                                {
                                    total <- multmerge_kallisto(input$kallistoFiles)
                                },
                                error = function(e) {
                                    myValues$status <- paste("Error: ", e$message)
                                    updateTabsetPanel(session, "tabs", selected = "Output")
                                    showNotification(id = "errorNotify", myValues$status, type = "error", duration = 20)
                                    return(NULL)
                                }
                            ),
                            "Error importing Kallisto files. Check!"
                        ))
                    )

                } else {
                    # ------------------------------------------------------------------ #
                    # RAW COUNTS PATH – merge individual count files / matrices
                    # ------------------------------------------------------------------ #
                    inFile <- inputDataReactive()
                    if (is.null(inFile)) {
                        return(NULL)
                    }

                    progress <- Progress$new(session, min = 0, max = 1)
                    on.exit(progress$close())
                    progress$set(message = "Merging files ...")

                    if (length(inFile$datapath) == 0) {
                        return(NULL)
                    }

                    suppressWarnings(
                        validate(need(
                            tryCatch(
                                {
                                    total <- multmerge(inFile, input$mergeType == "multiple")
                                },
                                error = function(e) {
                                    # Input problems already explained themselves (modal); let the validation error through
                                    if (inherits(e, "shiny.silent.error")) stop(e)
                                    myValues$status <- paste("Error: ", e$message, "\nMake sure your file(s) have the same dimensions")
                                    updateTabsetPanel(session, "tabs", selected = "Output")
                                    showNotification(id = "errorNotify", myValues$status, type = "error", duration = 20)
                                    return(NULL)
                                }
                            ),
                            "Error merging files. Check!"
                        ))
                    )
                }

                # ------------------------------------------------------------------ #
                # SHARED DOWNSTREAM – gene name conversion, pseudocounts, save & launch
                # ------------------------------------------------------------------ #

                if (input$addGeneNames) {
                    geneNames <- getNamesFromEnsembl(total[, 1], progress)

                    # IDs absent from the mapping come back as NA. With none
                    # found the genome is wrong; a few missing keep their ID
                    # instead of turning into "NA.", "NA..1", ...
                    unmatched <- is.na(geneNames) | !nzchar(geneNames)
                    if (length(geneNames) == nrow(total) && any(unmatched) && !all(unmatched)) {
                        geneNames[unmatched] <- as.character(total[unmatched, 1])
                        showNotification(
                            id = "unmatchedGeneNames",
                            sprintf(
                                "%s of %s gene IDs have no name in the selected genome and keep their ID.",
                                format(sum(unmatched), big.mark = ","), format(nrow(total), big.mark = ",")
                            ),
                            type = "warning", duration = 20
                        )
                    }

                    if (length(geneNames) != nrow(total) || all(unmatched)) {
                        myValues$status <- paste("Error converting gene names", "", "\nMake sure to select the correct genome/version")
                        showNotification(id = "errorNotify", myValues$status, type = "error", duration = 20)
                        updateTabsetPanel(session, "tabs", selected = "Output")

                        return(NULL)
                    }


                    if (input$geneNameColumn == "add") {
                        total <- as.data.frame(append(total, list(gene.names = geneNames), after = 1))
                    } else {
                        # total[,1] = list(gene.names= geneNames)

                        total[, 1] <- make.names(geneNames, unique = TRUE)
                        colnames(total)[1] <- "gene.names"
                    }
                }


                myValues$fileUrl <- file.path(
                    nasqarExchangeDir(),
                    paste0(UUIDgenerate(), ".csv")
                )

                updateTabsetPanel(session, "tabs", selected = "Output")

                total[, 1] <- as.character(total[, 1])
                if (isKallisto) project_inputs <<- NULL else keep_project_inputs(inFile)
                restored_merged(NULL)
                myValues$mergedData <- total
                return(list("data" = total))
            }
        )

    observeEvent(
        {
            myValues$mergedData
        },
        {
            write.csv(myValues$mergedData, myValues$fileUrl, row.names = F)

            secondColumnName <- if (ncol(myValues$mergedData) >= 2L) {
                tolower(gsub(
                    "[^a-z0-9]",
                    "",
                    colnames(myValues$mergedData)[[2L]]
                ))
            } else {
                ""
            }
            hasSeparateGeneNames <- secondColumnName %in% c(
                "genename", "genenames", "genesymbol", "symbol"
            )

            myValues$startAppFileUrl <- gsub(
                "\\.csv$",
                "_startapp.csv",
                myValues$fileUrl
            )
            write.csv(myValues$mergedData, myValues$startAppFileUrl, row.names = F)

            identifierColumnCount <- if (hasSeparateGeneNames) 2L else 1L
            startSampleNames <- colnames(myValues$mergedData)[
                -(seq_len(identifierColumnCount))
            ]
            validStartNames <- grepl(
                "^[A-Za-z0-9.-]+_[0-9]+$",
                startSampleNames
            )
            startGroups <- sub("_[0-9]+$", "", startSampleNames)
            replicatedGroups <- length(startGroups) > 0L &&
                all(table(startGroups) >= 2L)
            myValues$startHandoffReady <- length(startSampleNames) >= 2L &&
                all(validStartNames) &&
                replicatedGroups
            myValues$startHandoffNote <- if (isTRUE(
                myValues$startHandoffReady
            )) {
                paste(
                    "Ready. Sample columns use GROUP_REPLICATE names and",
                    "each group has at least two biological replicates."
                )
            } else {
                paste(
                    "START requires GROUP_REPLICATE sample names such as",
                    "WT_1, WT_2, HET_1, and HET_2.",
                    "Use Edit Column Names before launching START."
                )
            }
        }
    )

    output$startHandoffNote <- renderText({
        req(myValues$startHandoffNote)
        myValues$startHandoffNote
    })

    output$startHandoffLink <- renderUI({
        req(!is.null(myValues$startHandoffReady))
        if (!isTRUE(myValues$startHandoffReady)) {
            return(tags$span(
                class = paste(
                    "btn btn-default disabled",
                    "analysis-handoff-button"
                ),
                role = "button",
                `aria-disabled` = "true",
                "START unavailable"
            ))
        }
        handoffLink(
            "START",
            "/tsar_nasqar/",
            encryptUrlParam(myValues$startAppFileUrl)
        )
    })

    # What a per-sample count file must look like, for the input-problem modal
    count_file_expected <- function(isMultiple, useHeader) {
        c(
            "A plain-text table, tab- or comma-separated, one file per sample (e.g. htseq-count or featureCounts output); the file name becomes the sample name.",
            if (isMultiple) {
                "Matrix layout: the Gene ID column (column 1 by default) holds one gene identifier per row, every other column holds the numeric counts of one sample."
            } else {
                "The Gene ID column (column 1 by default) holds one gene identifier per row; the Count column (column 2 by default) holds the raw read counts of this sample, numeric."
            },
            if (useHeader) {
                "A header row with column names ('Files have header row' is ticked)."
            } else {
                "No header row: data starts on the first line (tick 'Files have header row' if the files have column names)."
            },
            "Gene identifiers are unique within a file and shared across files; htseq-count summary lines (__no_feature, __ambiguous, ...) are ignored.",
            "Files picked in the private space are read in place and must have the same layout as uploaded files."
        )
    }

    # Read one count file: separator detected from the first line, header
    # optional, every problem explained through nasqar_input_problem()
    read_count_file <- function(path, expected, label, useHeader) {
        nasqar_read_table(path, expected, label = label, header = isTRUE(useHeader))
    }

    multmerge <- function(inFiles, isMultiple) {
        filenames <- inFiles$datapath

        idColIdx    <- if (!is.null(input$idColumn))    as.integer(input$idColumn)    else 1
        countColIdx <- if (!is.null(input$countColumn)) as.integer(input$countColumn) else 2

        useHeader <- isTRUE(input$hasHeader)
        expected  <- count_file_expected(isMultiple, useHeader)

        datalist <- lapply(seq_along(filenames), function(file_index) {
            x <- filenames[[file_index]]
            label <- paste("count file", basename(inFiles$name[[file_index]]))
            fileContent <- read_count_file(x, expected, label, useHeader)

            n <- ncol(fileContent)
            if (n < 2) {
                nasqar_input_problem(
                    "Only one column was found; the file needs a gene identifier column and at least one count column.",
                    expected, x, label
                )
            }

            if (!isMultiple) {
                # Single-sample mode: keep only the chosen ID and count columns
                idIdx    <- min(idColIdx, n)
                countIdx <- min(countColIdx, n)
                fileContent <- fileContent[, c(idIdx, countIdx), drop = FALSE]
            } else {
                # Matrix mode: reorder so the chosen ID column is first
                idIdx <- min(idColIdx, n)
                if (idIdx != 1) {
                    otherCols <- setdiff(seq_len(n), idIdx)
                    fileContent <- fileContent[, c(idIdx, otherCols), drop = FALSE]
                }
            }

            colnames(fileContent)[1] <- "gene.ids"
            if (!isMultiple) {
                colnames(fileContent)[2] <- tools::file_path_sans_ext(
                    inFiles$name[[file_index]]
                )
            }
            # HTSeq summary records are named __no_feature, __ambiguous, etc.
            fileContent <- fileContent[!grepl("^__", fileContent[, 1]), ]

            problem <- nasqar_check_count_table(fileContent)
            if (!is.null(problem)) nasqar_input_problem(problem, expected, x, label)

            # Sort by gene_id incase they are not sorted
            fileContent <- fileContent[order(fileContent[, 1]), ]

            fileContent
        })

        reduced <- merge_count_frames(datalist)



        return(reduced)
    }



    # ---------------------------------------------------------------------- #
    # multmerge_kallisto – import per-sample abundance.h5 files via tximport
    #   inFiles : the data.frame returned by input$kallistoFiles
    #   Reads input$tx2geneFile from the reactive environment (same as multmerge
    #   reads input$idColumn / input$countColumn).
    # ---------------------------------------------------------------------- #
    multmerge_kallisto <- function(inFiles) {
        # Named vector: path on server -> sample name (filename without extension)
        sampleNames <- tools::file_path_sans_ext(inFiles$name)
        files       <- setNames(inFiles$datapath, sampleNames)

        # Load transcript-to-gene mapping (TX_NAME, GENE_ID)
        # – prebuilt: load the pre-generated .Rda for the selected genome/version
        # – custom  : read the user-supplied two-column CSV
        if (isTRUE(input$tx2geneSource == "prebuilt")) {
            rda_path <- paste0("www/tx2gene/", input$kallistoRefGenome, ".Rda")
            if (!file.exists(rda_path)) {
                stop(
                    "Pre-built transcript-to-gene mapping for '", input$kallistoRefGenome, "' is not yet available. ",
                    "Please select 'Upload custom mapping (.csv)' and supply your own tx2gene file, ",
                    "or run www/scripts/generate_tx2gene.R to build the pre-built mappings."
                )
            }
            load(rda_path)   # expects an object named 'tx2gene' in the .Rda
        } else {
            tx2gene <- read.csv(
                input$tx2geneFile$datapath,
                header      = TRUE,
                colClasses  = c("character", "character"),
                strip.white = TRUE
            )
            colnames(tx2gene)[1:2] <- c("TX_NAME", "GENE_ID")
        }

        # Import via tximport (type = "kallisto", TSV format).
        # abundance.tsv columns: target_id, length, eff_length, est_counts, tpm
        # Kallisto indices built from Gencode FASTA files may append metadata
        # after "|" while Ensembl mappings may differ only by version suffix.
        first_targets <- read.delim(
            files[[1]],
            nrows = 100,
            stringsAsFactors = FALSE,
            check.names = FALSE
        )$target_id
        primary_targets <- sub("\\|.*$", "", first_targets)
        mapping_targets <- as.character(tx2gene[[1]])
        exact_matches <- sum(primary_targets %in% mapping_targets)
        version_matches <- sum(
            sub("\\.[0-9]+$", "", primary_targets) %in%
                sub("\\.[0-9]+$", "", mapping_targets)
        )
        ignore_after_bar <- any(grepl("|", first_targets, fixed = TRUE))
        ignore_tx_version <- exact_matches == 0 && version_matches > 0

        txi <- tximport::tximport(
            files,
            type            = "kallisto",
            tx2gene         = tx2gene,
            ignoreTxVersion = ignore_tx_version,
            ignoreAfterBar  = ignore_after_bar,
            countsFromAbundance = "lengthScaledTPM"
        )

        # Export bias-corrected gene-level counts that can be used without a
        # transcript-length offset by matrix-based downstream applications.
        # DESeq2's tximport constructor rounds abundance-derived estimates before
        # constructing the integer count matrix. Apply the same single rounding
        # step here so the downloaded matrix is accepted by matrix-based tools.
        counts_mat <- round(txi$counts)
        df         <- as.data.frame(counts_mat, stringsAsFactors = FALSE)
        df         <- cbind(gene.ids = rownames(df), df)
        rownames(df) <- NULL

        # Sort by gene id (consistent with multmerge behaviour)
        df <- df[order(df[, 1]), ]

        return(df)
    }

    getNamesFromEnsembl <- function(ensNames, progress) {
        # <- Progress$new(session, min=0, max=1)
        progress$set(value = 0.3)
        progress$set(message = "Adding gene names ...")


        # load("geneid2name.Rda")

        # Determine which gene name lookup to use:
        #   1. Custom upload → read user-supplied CSV
        #   2. Pre-built     → load from refGenome .Rda
        if (isTRUE(input$geneNamesSource == "custom")) {
            mappingPath <- input$gtfMappingFile$datapath
            validate(need(
                length(mappingPath) == 1L && nzchar(mappingPath),
                "Upload the custom GENE_ID/GENE_NAME mapping before merging."
            ))
            geneid2name <- read.csv(
                mappingPath,
                header = TRUE,
                colClasses = c("character", "character"),
                strip.white = TRUE
            )
            validate(need(
                ncol(geneid2name) >= 2L,
                "The custom mapping must contain GENE_ID and GENE_NAME columns."
            ))
            geneid2name <- geneid2name[, 1:2, drop = FALSE]
            colnames(geneid2name) <- c("GENE_ID", "GENE_NAME")
        } else {
            load(paste0("www/gene_names/", input$refGenome, ".Rda"))
        }

        #   ids<-bitr(ensNames, fromType = "ENSEMBL", toType = "SYMBOL", OrgDb="org.Ce.eg.db")
        #   ids$ENSEMBL <- ids$ENSEMBL
        # # df<-merge(df, ids[, c("WormBaseId", "SYMBOL")], by="WormBaseId",all.x = TRUE)



        # geneStartStr = as.character(ensNames[1])
        #
        # annoDb <- NULL
        # if(gdata::startsWith(geneStartStr, "ENSDAR",ignore.case=TRUE))
        #   annoDb= org.Dr.eg.db
        # else if(gdata::startsWith(geneStartStr, "ENSMUS",ignore.case=TRUE))
        #   annoDb <- org.Mm.eg.db
        # else if(gdata::startsWith(geneStartStr, "FB",ignore.case=TRUE))
        #   annoDb <- org.Dm.eg.db
        # else
        #   annoDb <- org.Hs.eg.db


        print(paste(format(Sys.time(), "%H:%M:%OS3"), ": Started Renaming ", length(ensNames), " genes"))
        mappingIndex <- match(
            as.character(ensNames),
            as.character(geneid2name$GENE_ID)
        )
        flatList <- as.character(geneid2name$GENE_NAME[mappingIndex])
        print(paste(format(Sys.time(), "%H:%M:%OS3"), ": Finished renaming"))

        progress$set(value = 0.8)

        progress$set(value = 1)
        return(flatList)

        # return(annoDb$SYMBOL)
    }


    output$filesUploaded <- reactive({
        geneNamesReady <- !isTRUE(input$addGeneNames) ||
            !isTRUE(input$geneNamesSource == "custom") ||
            (
                !is.null(input$gtfMappingFile) &&
                length(input$gtfMappingFile$datapath) == 1L &&
                nzchar(input$gtfMappingFile$datapath)
            )

        if (isTRUE(input$inputType == "kallisto")) {
            h5Ready      <- !is.null(input$kallistoFiles)
            tx2geneReady <- isTRUE(input$tx2geneSource == "prebuilt") || !is.null(input$tx2geneFile)
            return(h5Ready && tx2geneReady && geneNamesReady)
        }
        return(!is.null(inputDataReactive()) && geneNamesReady)
    })
    outputOptions(output, "filesUploaded", suspendWhenHidden = FALSE)

    output$filesMerged <- reactive({
        # evaluate the merge first: after a reopen it must still run on Merge files
        merged <- !is.null(analyzeDataReactive())
        return(merged || isTRUE(restored_merged()))
    })
    outputOptions(output, "filesMerged", suspendWhenHidden = FALSE)

    output$columnNamesValid <- reactive({
        if (!is.null(myValues$mergedData)) {
            columnNames <- colnames(myValues$mergedData)[-1]

            valid <- all(grepl("^[[:alnum:]]+[_]*[[:digit:]]*$", columnNames, ignore.case = T))
            return(valid)
        }
        return(T)
    })
    outputOptions(output, "columnNamesValid", suspendWhenHidden = FALSE)


    observe({
        # Check if example selected, or if not then ask to upload a file.
        shiny::validate(
            need((input$data_file_type == "examplecounts") | ((!is.null(input$rdatafile)) | (!is.null(input$datafile))),
                message = "Please select a file"
            )
        )
        inFile <- input$datafile
    })
}

shinyApp(ui = ui, server = server)
