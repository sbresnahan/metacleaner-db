portal_ui <- function(bundle, config) {
  scroll_table <- function(id, server_sort = FALSE) {
    shiny::tags$div(class = paste("table-scroll", if (server_sort) "server-sort"),
      `data-sort-id` = if (server_sort) id else NULL,
      shiny::tableOutput(id))
  }
  shiny::fluidPage(
    shiny::tags$head(
      shiny::tags$title("Plant ITS metabarcoding database"),
      shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      shiny::tags$link(rel = "stylesheet", type = "text/css", href = "portal.css"),
      shiny::tags$script(src = "tables_sort.js")
    ),
    shiny::div(class = "portal-header",
      shiny::div(class = "header-text",
        shiny::p(class = "eyebrow", "PLANT DNA REFERENCES"),
        shiny::h1("Plant ITS metabarcoding database"),
        shiny::p(class = "intro", "Download plant DNA reference sequences, find plant names, and explore changes in example pollen datasets.")
      ),
      shiny::img(src = "metacleaner_logo.png", class = "header-logo", alt = "metacleaner logo")
    ),
    shiny::tabsetPanel(id = "main_tab", selected = "Downloads",
      shiny::tabPanel("Downloads",
        shiny::h2("Choose a database"),
        shiny::p("Curated reference sequences and matching plant-name tables. No additional software is needed to browse this website."),
        shiny::fluidRow(lapply(c("ITS1", "ITS2"), function(m) {
          n <- if (m == "ITS1") "59,665 sequences · 2,806 genus labels" else "37,365 sequences · 1,807 genus labels"
          shiny::column(6, shiny::div(class = "download-card",
            shiny::h3(m), shiny::p(class = "version-label", paste0("MCPlant", m, ".1")),
            shiny::p(n),
            shiny::downloadButton(paste0("download_", tolower(m), "_fasta"), "Sequences (FASTA.gz)", class = "btn-primary"),
            shiny::downloadButton(paste0("download_", tolower(m), "_names"), "Plant names (TSV.gz)")
          ))
        })),
        shiny::p(class = "help-block", "Each download includes all kept records. Sequence IDs connect each FASTA entry to its row in the plant-name table."),
        shiny::h3("Download information"),
        shiny::downloadButton("download_release_manifest", "File list and checksums"),
        shiny::downloadButton("download_guide", "Download guide"),
        shiny::tags$details(
          shiny::tags$summary("Original record history"),
          shiny::p("The complete source record history includes both kept and removed records, with the original decisions."),
          shiny::downloadButton("download_original_audit", "Original record history (TSV.gz)")
        ),
        shiny::h3("Database history and methods"),
        shiny::p(class = "history-note", "Source records were retrieved from NCBI GenBank. The land-plant corpus search completed on 2 December 2026 and contains 653,788 records (freeze bcef599c8004cc35319f9c682169d52c). The non-plant screening corpus completed on 2 December 2026 and contains 3,402,646 records. MCPlantITS1.1 and MCPlantITS2.1 are the kept records from that fixed corpus."),
        shiny::tags$details(
          shiny::tags$summary("Search terms"),
          shiny::p("Land plants:"),
          shiny::pre(class = "search-term", "txid3193[Organism:exp] AND (ITS1[All Fields] OR ITS2[All Fields] OR \"internal transcribed spacer\"[All Fields] OR 5.8S[All Fields] OR 28S[All Fields]) AND 1:20000[SLEN] NOT (wgs[PROP] OR tsa[PROP] OR srcdb_pdb[PROP])"),
          shiny::p("Non-plant screening used txid2759[Organism:exp] NOT txid3193[Organism:exp] with the same marker and length clauses.")
        ),
        shiny::tags$details(
          shiny::tags$summary("PCR primers (5' to 3')"),
          shiny::tags$ul(class = "primer-list",
            shiny::tags$li("ITS1 forward: GGAAGKARAAGTCGTAACAAGG"),
            shiny::tags$li("ITS1 reverse: GCGTTCAAAGAYTCGATGRTTC"),
            shiny::tags$li("ITS2 forward: CAWCGATGAAGAACGYAGC"),
            shiny::tags$li("ITS2 reverse: RGTTTCTTTTCCTCCGCTTA")
          ),
          shiny::p("Barcodes were extracted between these primer binding sites (up to 2 substitutions, exact 3' end match, both strands).")
        ),
        shiny::uiOutput("artifact_links")
      ),
      shiny::tabPanel("Search sequences",
        shiny::h2("Find a reference record"),
        shiny::p("Search plant names or sequence IDs. This searches record information, not DNA alignments. Results include records that were removed from the databases; the Record decision column explains each removal."),
        shiny::div(class = "filter-panel",
          shiny::fluidRow(
            shiny::column(6, shiny::textInput("audit_query", "Plant name or sequence ID", "", placeholder = "For example: Quercus")),
            shiny::column(3, shiny::checkboxGroupInput("markers", "DNA region", c("ITS1", "ITS2"), c("ITS1", "ITS2"), inline = TRUE)),
            shiny::column(3, shiny::selectInput("audit_status", "Records", c("All" = "All", "Kept" = "Retained", "Removed" = "Quarantined"), selected = "All"))
          ),
          shiny::tags$details(shiny::tags$summary("More filters"),
            shiny::selectizeInput("genus", "Exact genus", c("All genera" = ""), options = list(placeholder = "Type a genus")),
            shiny::checkboxGroupInput("reasons", "Record decision", stats::setNames(names(REASONS), unname(REASONS)), names(REASONS)),
            shiny::actionButton("reset_audit", "Reset search")
          )
        ),
        shiny::textOutput("audit_count"),
        shiny::fluidRow(
          shiny::column(4, shiny::selectInput("barcode_order", "Sort by",
            c("Record decision (removed first)" = "decision_first", "Sequence ID" = "barcode_id",
              "Genus" = "genus", "DNA region" = "marker"), selected = "decision_first")),
          shiny::column(4, shiny::numericInput("barcode_page", "Page", 1, min = 1, step = 1)),
          shiny::column(4, shiny::selectInput("page_size", "Rows per page", c(25, 50, 100), 25))
        ),
        scroll_table("barcode_table", server_sort = TRUE),
        shiny::downloadButton("download_barcodes", "Download matching records (TSV)"),
        shiny::tags$details(shiny::tags$summary("Record details"),
          shiny::selectInput("selected_barcode", "Sequence ID on this page", c("No selection" = "")),
          scroll_table("barcode_detail"))
      ),
      shiny::tabPanel("Browse genera",
        shiny::h2("Explore plant genera"),
        shiny::div(class = "filter-panel",
          shiny::fluidRow(
            shiny::column(6, shiny::textInput("genus_query", "Genus name", "")),
            shiny::column(3, shiny::checkboxGroupInput("genus_markers", "DNA region", c("ITS1", "ITS2"), c("ITS1", "ITS2"), inline = TRUE)),
            shiny::column(3, shiny::selectInput("genus_status", "Records", c("All" = "All", "Kept" = "Retained", "Removed" = "Quarantined"), selected = "All"))
          )),
        shiny::plotOutput("genus_plot", height = "500px"),
        shiny::helpText("The 20 largest matching genera, shown separately for each DNA region."),
        shiny::plotOutput("genus_distribution", height = "280px"),
        shiny::numericInput("genus_page", "Page (50 rows)", 1, min = 1, step = 1),
        shiny::textOutput("genus_count"), scroll_table("genus_table", server_sort = TRUE),
        shiny::downloadButton("download_genera", "Download matching genera (TSV)")
      ),
      shiny::tabPanel("Database overview",
        shiny::h2("From original records to curated databases"),
        shiny::checkboxGroupInput("overview_markers", "DNA region", c("ITS1", "ITS2"), c("ITS1", "ITS2"), inline = TRUE),
        shiny::radioButtons("overview_unit", "Show counts by", c("Original records", "Genera"),
          "Original records", inline = TRUE),
        shiny::textOutput("qc_headline"), scroll_table("qc_table"),
        shiny::plotOutput("qc_plot", height = "330px"),
        scroll_table("reason_table"),
        shiny::downloadButton("download_qc", "Download database summary (TSV)")
      ),
      shiny::tabPanel("Read changes",
        shiny::h2("Example pollen datasets"),
        shiny::p("Compare plant-genus assignments before and after database changes using three ITS2 datasets."),
        shiny::p(class = "steps-title", "The database steps are:"),
        shiny::tags$ul(class = "step-list",
          shiny::tags$li("Original"),
          shiny::tags$li("After removing long ambiguous-base tracts"),
          shiny::tags$li("After also removing records with no qualifying reference match"),
          shiny::tags$li("After also removing records whose best matches conflict across genera"),
          shiny::tags$li("After also removing non-plant matches (fully cleaned)")
        ),
        shiny::tags$ul(class = "dataset-intro",
          shiny::tags$li(shiny::strong("Ohio honey bee pollen. "), "Pollen balls collected in Madison County in spring 2013. ",
            shiny::a("Study", href = "https://doi.org/10.3732/apps.1400066", target = "_blank", rel = "noopener noreferrer")),
          shiny::tags$li(shiny::strong("Philadelphia honey bee pollen. "), "Urban pollen collections across the April–October season. ",
            shiny::a("Study", href = "https://doi.org/10.1002/ecs2.3102", target = "_blank", rel = "noopener noreferrer")),
          shiny::tags$li(shiny::strong("Pennsylvania mason bee provisions. "), "Pollen provisions for larvae of the mason bee Osmia cornifrons. ",
            shiny::a("Study", href = "https://doi.org/10.1002/ece3.10640", target = "_blank", rel = "noopener noreferrer"))
        ),
        shiny::p(class = "reading-note", "Read counts do not measure plant abundance."),
        shiny::checkboxGroupInput("datasets", "Datasets", choices = stats::setNames(names(DATASETS), unname(DATASETS)), selected = names(DATASETS)),
        scroll_table("read_totals"),
        shiny::h3("Results after each database step"),
        shiny::tags$details(shiny::tags$summary("What changes at each step?"),
          shiny::tags$ol(
            shiny::tags$li("Remove sequences with long stretches of unknown DNA letters."),
            shiny::tags$li("Also remove records without a suitable reference match."),
            shiny::tags$li("Also remove records whose matches conflict with the named genus."),
            shiny::tags$li("Also remove records matching non-plant references.")
          )),
        shiny::plotOutput("stage_plot", height = "420px"),
        shiny::helpText("Percentages use all reads in each dataset, including reads without a single plant-genus assignment."),
        shiny::h3("Find a plant or result"),
        shiny::textInput("read_query", "Plant genus or result", "", placeholder = "For example: Quercus or No assignment"),
        shiny::checkboxGroupInput("read_stages", "Steps in the table", choices = stats::setNames(names(STAGES), unname(STAGES)),
          selected = c("D0", "D4"), inline = TRUE),
        shiny::numericInput("read_page", "Page (50 rows)", 1, min = 1, step = 1),
        shiny::textOutput("read_count"), scroll_table("assignment_table", server_sort = TRUE),
        shiny::downloadButton("download_assignments", "Download matching assignments (TSV)"),
        shiny::h3("Original and curated databases"),
        shiny::plotOutput("raw_cleaned_plot", height = "820px"),
        shiny::helpText("Up to 10 plant genera per dataset, ranked by combined original and curated read counts. The search applies to this comparison; percentages still use all dataset reads."),
        shiny::numericInput("delta_page", "Comparison page (50 rows)", 1, min = 1, step = 1),
        shiny::textOutput("delta_count"), scroll_table("delta_table", server_sort = TRUE),
        shiny::downloadButton("download_delta", "Download matching before-and-after counts (TSV)"),
        shiny::h3("How assignments change"),
        shiny::div(class = "filter-panel",
          shiny::selectInput("comparison", "Compare database steps", c("Original → curated" = "D0 -> D4",
            "Original → after step 1" = "D0 -> D1", "After step 1 → after step 2" = "D1 -> D2",
            "After step 2 → after step 3" = "D2 -> D3", "After step 3 → curated" = "D3 -> D4")),
          shiny::selectInput("change_filter", "Show", c("All", "Changed only", "Unchanged only")),
          shiny::textInput("transition_query", "Search before or after plant/result", "")
        ),
        shiny::plotOutput("transition_plot", height = "900px"),
        shiny::helpText("Percentages use all dataset reads, even when only some changes are shown."),
        shiny::numericInput("transition_page", "Changes page (50 rows)", 1, min = 1, step = 1),
        shiny::textOutput("transition_count"), scroll_table("transition_table", server_sort = TRUE),
        shiny::downloadButton("download_transitions", "Download matching changes (TSV)")
      ),
      shiny::tabPanel("Citations",
        shiny::h2("Citations"),
        shiny::h3("Example datasets"),
        shiny::tags$ul(class = "citation-list",
          shiny::tags$li("Richardson et al. (2015). Applications in Plant Sciences. doi:10.3732/apps.1400066"),
          shiny::tags$li("Sponsler et al. (2020). Ecosphere. doi:10.1002/ecs2.3102"),
          shiny::tags$li("Crone et al. (2023). Ecology and Evolution. doi:10.1002/ece3.10640")
        ),
        shiny::h3("Database source"),
        shiny::tags$ul(class = "citation-list",
          shiny::tags$li("NCBI GenBank. Benson et al. (2012). Nucleic Acids Research. doi:10.1093/nar/gks1195")
        ),
        shiny::h3("How to cite this resource"),
        shiny::p("Please cite the databases as MCPlantITS1.1 and MCPlantITS2.1. The manuscript and archive DOI are pending; this page will be updated when they are available.")
      )
    )
  )
}
