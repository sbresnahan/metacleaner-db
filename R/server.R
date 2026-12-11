`%or%` <- function(x, y) if (is.null(x)) y else x
make_portal_server <- function(bundle, config) {
  function(input, output, session) {
    barcodes <- bundle$barcodes
    all_datasets <- names(DATASETS)
    shiny::updateSelectizeInput(session, "genus",
      choices = c("All genera" = "", stats::setNames(sort(unique(barcodes$genus)), sort(unique(barcodes$genus)))),
      selected = "", server = TRUE)
    shiny::observeEvent(input$reset_audit, {
      shiny::updateTextInput(session, "audit_query", value = "")
      shiny::updateCheckboxGroupInput(session, "markers", selected = c("ITS1", "ITS2"))
      shiny::updateSelectizeInput(session, "genus", selected = "")
      shiny::updateSelectInput(session, "audit_status", selected = "All")
      shiny::updateCheckboxGroupInput(session, "reasons", selected = names(REASONS))
      shiny::updateNumericInput(session, "barcode_page", value = 1)
    })
    # Independent per-view controls. Nothing in Search silently filters Browse.
    # Column-click sorting: the browser sends the visible column label and
    # direction; the server sorts the entire filtered result set. A click on a
    # column header takes precedence over the "Sort by" dropdown until the
    # dropdown itself is changed.
    column_sort <- shiny::reactiveValues(barcode = NULL)
    shiny::observeEvent(input$barcode_table_sort, {
      s <- input$barcode_table_sort
      if (is.list(s) && !is.null(s$column)) {
        column_sort$barcode <- list(column = s$column, dir = s$dir)
        shiny::updateNumericInput(session, "barcode_page", value = 1)
      }
    })
    shiny::observeEvent(input$barcode_order, column_sort$barcode <- NULL)
    audit_rows <- shiny::reactive(filter_barcodes(barcodes,
      query = input$audit_query %or% "", markers = input$markers %or% character(),
      status = input$audit_status %or% "All", reasons = input$reasons %or% character(),
      genus = input$genus %or% ""))
    barcode_sorted <- shiny::reactive(
      apply_server_sort(audit_rows(), "barcode_table", column_sort$barcode))
    barcode_order_by <- shiny::reactive({
      o <- input$barcode_order %or% "decision_first"
      if (identical(o, "decision_first")) c("status", "barcode_id") else unique(c(o, "barcode_id"))
    })
    barcode_page_data <- shiny::reactive(page_table(barcode_sorted(), input$barcode_page %or% 1,
      as.integer(input$page_size %or% 25),
      if (is.null(column_sort$barcode)) barcode_order_by() else character()))
    shiny::observeEvent(barcode_page_data()$rows$barcode_id, {
      ids <- barcode_page_data()$rows$barcode_id
      current <- shiny::isolate(input$selected_barcode)
      shiny::updateSelectInput(session, "selected_barcode", choices = c("No selection" = "", ids),
        selected = if (!is.null(current) && current %in% ids) current else "")
    })
    selected_record <- shiny::reactive(select_barcode(barcode_page_data()$rows, input$selected_barcode %or% ""))
    genus_rows <- shiny::reactive({
      d <- filter_barcodes(barcodes, markers = input$genus_markers %or% character(),
        status = input$genus_status %or% "All")
      d <- d[literal_match(genus, input$genus_query %or% "")]
      genus_summary(d)
    })
    genus_sorted <- shiny::reactive(
      apply_server_sort(genus_rows(), "genus_table", input$genus_table_sort))
    genus_page_data <- shiny::reactive(page_table(genus_sorted(), input$genus_page %or% 1, 50, character()))
    shiny::observeEvent(input$genus_table_sort,
      shiny::updateNumericInput(session, "genus_page", value = 1))
    selected_datasets <- shiny::reactive(intersect(input$datasets %or% character(), all_datasets))
    # Match the words visitors see, including "No assignment"; keep original cells.
    assignment_rows <- shiny::reactive({
      d <- filter_assignments(bundle$assignments, selected_datasets(), input$read_stages %or% character())
      d[literal_match(public_assignment(assignment), input$read_query %or% "")]
    })
    delta_rows <- shiny::reactive({
      d <- raw_cleaned_delta(bundle$assignments, selected_datasets())
      d[literal_match(public_assignment(assignment), input$read_query %or% "")]
    })
    transition_rows <- shiny::reactive({
      d <- filter_transitions(bundle$transitions, selected_datasets(), input$comparison %or% "D0 -> D4",
        input$change_filter %or% "All")
      d[literal_match(public_assignment(from), input$transition_query %or% "") |
          literal_match(public_assignment(to), input$transition_query %or% "")]
    })
    assignment_sorted <- shiny::reactive(
      apply_server_sort(assignment_rows(), "assignment_table", input$assignment_table_sort))
    delta_sorted <- shiny::reactive(
      apply_server_sort(delta_rows(), "delta_table", input$delta_table_sort))
    transition_sorted <- shiny::reactive(
      apply_server_sort(transition_rows(), "transition_table", input$transition_table_sort))
    assignment_page <- shiny::reactive(page_table(assignment_sorted(), input$read_page %or% 1, 50, character()))
    delta_page <- shiny::reactive(page_table(delta_sorted(), input$delta_page %or% 1, 50, character()))
    transition_page <- shiny::reactive(page_table(transition_sorted(), input$transition_page %or% 1, 50, character()))
    shiny::observeEvent(input$assignment_table_sort,
      shiny::updateNumericInput(session, "read_page", value = 1))
    shiny::observeEvent(input$delta_table_sort,
      shiny::updateNumericInput(session, "delta_page", value = 1))
    shiny::observeEvent(input$transition_table_sort,
      shiny::updateNumericInput(session, "transition_page", value = 1))
    count_label <- function(p, unit) paste(format(p$total, big.mark = ","), unit, "· page", p$page, "of", p$pages)
    output$audit_count <- shiny::renderText({
      d <- audit_rows()
      p <- barcode_page_data()
      paste0(format(p$total, big.mark = ","), " matching records · ",
        format(sum(d$status == "Retained"), big.mark = ","), " kept · ",
        format(sum(d$status == "Quarantined"), big.mark = ","), " removed · page ",
        p$page, " of ", p$pages)
    })
    output$genus_count <- shiny::renderText(count_label(genus_page_data(), "matching genus and DNA-region rows"))
    output$read_count <- shiny::renderText(count_label(assignment_page(), "matching results"))
    output$delta_count <- shiny::renderText(count_label(delta_page(), "matching comparisons"))
    output$transition_count <- shiny::renderText(count_label(transition_page(), "matching changes"))
    output$barcode_table <- shiny::renderTable(public_table(barcode_page_data()$rows), striped = TRUE, spacing = "s")
    output$barcode_detail <- shiny::renderTable({
      d <- selected_record()
      if (nrow(d)) {
        p <- public_table(d)
        p[, `Kept selected reference record` := d$representative & d$status == "Retained"]
        data.frame(Field = names(p), Value = vapply(p, function(x) as.character(x[1]), character(1)))
      }
    }, striped = TRUE, spacing = "s")
    output$genus_table <- shiny::renderTable(public_table(genus_page_data()$rows), striped = TRUE, spacing = "s")
    output$assignment_table <- shiny::renderTable(public_table(assignment_page()$rows), striped = TRUE, spacing = "s", digits = 6)
    output$delta_table <- shiny::renderTable(public_table(delta_page()$rows), striped = TRUE, spacing = "s", digits = 6)
    output$transition_table <- shiny::renderTable(public_table(transition_page()$rows), striped = TRUE, spacing = "s", digits = 6)
    overview_rows <- shiny::reactive(barcodes[marker %in% (input$overview_markers %or% character())])
    qc <- shiny::reactive(qc_summary(overview_rows()))
    decisions <- shiny::reactive(decision_summary(overview_rows(), input$overview_unit %or% "Original records"))
    output$qc_headline <- shiny::renderText(paste(format(nrow(overview_rows()), big.mark = ","), "original records ·",
      format(sum(overview_rows()$status == "Retained"), big.mark = ","), "kept ·",
      format(sum(overview_rows()$status == "Quarantined"), big.mark = ","), "removed"))
    output$qc_table <- shiny::renderTable(public_table(qc()), striped = TRUE, spacing = "s")
    output$reason_table <- shiny::renderTable(public_table(decisions()), striped = TRUE, spacing = "s")
    output$read_totals <- shiny::renderTable(public_table(bundle$read_totals[dataset %in% selected_datasets()]), striped = TRUE, spacing = "s")
    plot_theme <- ggplot2::theme_minimal(base_size = 14, base_family = "Liberation Sans") +
      ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom",
        axis.text = ggplot2::element_text(colour = "black", size = 12),
        axis.title = ggplot2::element_text(colour = "black", size = 13),
        legend.text = ggplot2::element_text(colour = "black", size = 12),
        legend.title = ggplot2::element_text(colour = "black", size = 12),
        strip.text = ggplot2::element_text(colour = "black", face = "bold", size = 13))
    region_colors <- REGION_COLORS
    output$qc_plot <- shiny::renderPlot({
      d <- decisions()
      shiny::validate(shiny::need(nrow(d) > 0L, "Choose a DNA region."))
      value_column <- if (identical(input$overview_unit %or% "Original records", "Genera")) "genera" else "original_records"
      y_label <- if (value_column == "genera") "Genera" else "Original records"
      ggplot2::ggplot(d, ggplot2::aes(x = reason_display, y = .data[[value_column]], fill = marker)) +
        ggplot2::geom_col(position = "dodge") + ggplot2::coord_flip() +
        ggplot2::scale_fill_manual(values = region_colors) +
        ggplot2::labs(x = NULL, y = y_label, fill = "DNA region") + plot_theme
    })
    output$genus_plot <- shiny::renderPlot({
      d <- data.table::copy(genus_rows())
      shiny::validate(shiny::need(nrow(d) > 0L, "No matching records."))
      rank <- d[, .(value = sum(barcodes)), by = genus][order(-value, genus)]
      top <- head(rank$genus, 20)
      d <- d[genus %in% top]
      d[, genus_axis := factor(genus, levels = rev(top))]
      ggplot2::ggplot(d, ggplot2::aes(x = genus_axis, y = barcodes, fill = marker)) +
        ggplot2::geom_col(position = "dodge") + ggplot2::coord_flip() +
        ggplot2::scale_fill_manual(values = region_colors) +
        ggplot2::labs(x = "Genus", y = "Matching records", fill = "DNA region") + plot_theme
    })
    output$genus_distribution <- shiny::renderPlot({
      d <- genus_rows()
      shiny::validate(shiny::need(nrow(d) > 0L, "No matching records."))
      ggplot2::ggplot(d, ggplot2::aes(x = barcodes, fill = marker)) +
        ggplot2::geom_histogram(bins = 30, position = "identity", alpha = .65) + ggplot2::scale_x_log10() +
        ggplot2::scale_fill_manual(values = region_colors) +
        ggplot2::labs(x = "Matching records per genus (log scale)", y = "Genus and DNA-region groups", fill = "DNA region") + plot_theme
    })
    output$stage_plot <- shiny::renderPlot({
      d <- bundle$assignments[dataset %in% selected_datasets(), .(reads = sum(reads)), by = .(dataset, stage, outcome)]
      shiny::validate(shiny::need(nrow(d) > 0L, "Choose a dataset."))
      d[, pct := 100 * reads / sum(reads), by = .(dataset, stage)]
      d[, `:=`(dataset = public_dataset(dataset), stage = factor(stage, levels = names(STAGES), labels = unname(STAGES)),
        outcome = factor(public_outcome(outcome), levels = public_outcome(OUTCOMES)))]
      ggplot2::ggplot(d, ggplot2::aes(x = stage, y = pct, fill = outcome)) +
        ggplot2::geom_col() + ggplot2::facet_wrap(~dataset, ncol = 1) +
        ggplot2::scale_fill_manual(values = OUTCOME_COLORS, drop = FALSE) +
        ggplot2::labs(x = NULL, y = "All dataset reads (%)", fill = "Result") + plot_theme
    })
    output$raw_cleaned_plot <- shiny::renderPlot({
      d <- data.table::copy(delta_rows()[outcome == "Assigned plant genus"])
      shiny::validate(shiny::need(nrow(d) > 0L, "No matching plant genera."))
      d[, rank_count := raw_reads + cleaned_reads]
      data.table::setorder(d, dataset, -rank_count, assignment)
      d <- d[, head(.SD, 10), by = dataset]
      d[, dataset := public_dataset(dataset)]
      d[, axis_id := paste(dataset, assignment, sep = " | ")]
      d[, axis_id := factor(axis_id, levels = rev(unique(axis_id)))]
      z <- data.table::melt(d, id.vars = c("dataset", "axis_id"), measure.vars = c("raw_reads", "cleaned_reads"),
        variable.name = "reference", value.name = "reads")
      ggplot2::ggplot(z, ggplot2::aes(x = axis_id, y = reads, fill = reference)) +
        ggplot2::geom_col(position = "dodge") + ggplot2::coord_flip() +
        ggplot2::facet_wrap(~dataset, scales = "free", ncol = 1) +
        ggplot2::scale_x_discrete(labels = function(x) sub("^[^|]+ \\| ", "", x)) +
        ggplot2::scale_fill_manual(values = DATABASE_COLORS,
          labels = c(raw_reads = "Original", cleaned_reads = "Curated")) +
        ggplot2::labs(x = "Plant genus", y = "Reads", fill = "Database") + plot_theme
    })
    output$transition_plot <- shiny::renderPlot({
      d <- transition_rows()[, .(pct_all_reads = sum(pct_all_reads)), by = .(dataset, change)]
      shiny::validate(shiny::need(nrow(d) > 0L, "No matching changes."))
      d[, `:=`(dataset = public_dataset(dataset), change = public_outcome(change))]
      ggplot2::ggplot(d, ggplot2::aes(x = change, y = pct_all_reads)) +
        ggplot2::geom_col(fill = unname(OKABE_ITO["blue"])) + ggplot2::coord_flip() +
        ggplot2::facet_wrap(~dataset, ncol = 1) +
        ggplot2::labs(x = NULL, y = "All dataset reads (%)") + plot_theme
    })
    output$artifact_links <- shiny::renderUI({
      available <- Filter(function(a) startsWith(artifact_status(a), "Configured"), config$artifacts)
      if (length(available)) shiny::tagList(shiny::h3("More downloads"), lapply(available, function(a)
        shiny::p(shiny::a(a$label, href = a$url, target = "_blank", rel = "noopener noreferrer"), " · ", a$version)))
    })
    downloads <- list(
      download_barcodes = list(name = "matching_sequences", data = audit_rows),
      download_genera = list(name = "matching_genera", data = genus_rows),
      download_assignments = list(name = "pollen_assignments", data = assignment_rows),
      download_transitions = list(name = "pollen_assignment_changes", data = transition_rows),
      download_delta = list(name = "pollen_before_and_after", data = delta_rows),
      download_qc = list(name = "database_summary", data = qc))
    for (id in names(downloads)) local({
      spec <- downloads[[id]]
      output[[id]] <- shiny::downloadHandler(
        filename = function() paste0("plant_ITS_", spec$name, ".tsv"),
        contentType = "text/tab-separated-values; charset=utf-8",
        content = function(file) data.table::fwrite(public_table(spec$data()), file, sep = "\t", quote = TRUE, na = ""))
    })
    files <- c(download_its1_fasta = "MCPlantITS1.1_sequences.fasta.gz",
      download_its1_names = "MCPlantITS1.1_plant_names.tsv.gz",
      download_its2_fasta = "MCPlantITS2.1_sequences.fasta.gz",
      download_its2_names = "MCPlantITS2.1_plant_names.tsv.gz",
      download_release_manifest = "release_manifest.tsv", download_original_audit = "original_record_history.tsv.gz",
      download_guide = "README.txt")
    manifest <- release_manifest()
    stopifnot(all(files %in% c(manifest$File, "release_manifest.tsv")))
    for (id in names(files)) local({
      name <- unname(files[id])
      path <- download_path(name)
      output[[id]] <- shiny::downloadHandler(filename = function() name,
        contentType = if (endsWith(name, ".gz")) "application/gzip" else "text/plain; charset=utf-8",
        content = function(file) {
          if (!file.copy(path, file, overwrite = TRUE)) stop("Download could not be prepared.")
        })
    })
  }
}
