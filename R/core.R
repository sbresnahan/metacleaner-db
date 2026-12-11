# Pure functions shared by the offline application, data builder and tests.
RELEASE <- "MCPlantITS1.1 / MCPlantITS2.1"
REASONS <- c(
  retained = "Kept",
  ambiguous_tract = "Long stretch of unknown DNA letters",
  no_match = "No suitable reference match",
  cross_genus_multi = "Matches point to several genera",
  cross_genus_different = "Match disagrees with the named genus",
  non_plant = "Non-plant match"
)
STAGES <- c(D0 = "Original", D1 = "After step 1", D2 = "After step 2",
            D3 = "After step 3", D4 = "After step 4 (curated)")
DATASETS <- c(SRP044703 = "Ohio honey bee pollen",
              SRP201109 = "Philadelphia honey bee pollen",
              SRP450606 = "Pennsylvania mason bee provisions")
OUTCOMES <- c("Assigned plant genus", "Abstain", "Ambiguous (multiple genera)", "Non-plant hit")

# Okabe-Ito colorblind-safe palette used by every portal plot.
OKABE_ITO <- c(blue = "#0072B2", orange = "#E69F00", green = "#009E73",
  vermillion = "#D55E00", sky = "#56B4E9", grey = "#999999")
REGION_COLORS <- c(ITS1 = "#0072B2", ITS2 = "#E69F00")
DATABASE_COLORS <- c(raw_reads = "#0072B2", cleaned_reads = "#E69F00")
OUTCOME_COLORS <- c("Assigned plant genus" = "#0072B2", "No assignment" = "#999999",
  "Several possible genera" = "#009E73", "Non-plant match" = "#D55E00")

require_columns <- function(x, columns) {
  missing <- setdiff(columns, names(x))
  if (length(missing)) stop("Missing columns: ", paste(missing, collapse = ", "))
  invisible(TRUE)
}

normalize_barcodes <- function(x) {
  x <- data.table::as.data.table(data.table::copy(x))
  require_columns(x, c("barcode_id", "marker", "genus", "species",
                       "quarantine_reason", "rescued", "representative"))
  if (anyNA(x$barcode_id) || any(!nzchar(x$barcode_id)) ||
      anyDuplicated(x$barcode_id)) stop("Barcode IDs must be present and unique.")
  if (anyNA(x$marker) || any(!x$marker %in% c("ITS1", "ITS2"))) stop("Unknown marker.")
  if (anyNA(x$quarantine_reason) ||
      any(!x$quarantine_reason %in% names(REASONS))) stop("Unknown quarantine reason.")
  for (column in c("rescued", "representative")) {
    value <- x[[column]]
    if (!is.logical(value)) {
      if (anyNA(value) || any(!value %in% c("TRUE", "FALSE")))
        stop("Invalid boolean: ", column)
      value <- value == "TRUE"
    }
    if (anyNA(value)) stop("Missing boolean: ", column)
    data.table::set(x, j = column, value = value)
  }
  x[is.na(genus) | !nzchar(genus), genus := "(unresolved genus)"]
  x[, `:=`(status = ifelse(quarantine_reason == "retained", "Retained", "Quarantined"),
           reason_display = unname(REASONS[quarantine_reason]))]
  data.table::setorder(x, barcode_id)
  x[]
}

literal_match <- function(values, query) {
  if (is.null(query) || !length(query) || !nzchar(trimws(query[1]))) return(rep(TRUE, length(values)))
  !is.na(values) & grepl(tolower(trimws(query[1])), tolower(values), fixed = TRUE)
}

filter_barcodes <- function(x, query = "", markers = c("ITS1", "ITS2"),
                            status = "All", reasons = names(REASONS),
                            rescue = "All", representative = "All", genus = "") {
  d <- x[marker %in% markers & quarantine_reason %in% reasons]
  wanted_status <- status
  wanted_rep <- representative
  wanted_genus <- genus
  if (!is.null(status) && status != "All") d <- d[d$status == wanted_status]
  if (!is.null(rescue) && rescue != "All") d <- d[rescued == (rescue == "Yes")]
  if (!is.null(representative) && representative != "All")
    d <- d[d$representative == (wanted_rep == "Yes")]
  if (!is.null(genus) && nzchar(genus)) d <- d[d$genus == wanted_genus]
  if (!is.null(query) && nzchar(trimws(query))) {
    hit <- Reduce(`|`, lapply(d[, .(barcode_id, genus, species, quarantine_reason, reason_display)],
                              literal_match, query = query))
    d <- d[hit]
  }
  data.table::copy(d)
}

qc_summary <- function(x) {
  x[, .(raw_barcodes = .N, retained = sum(status == "Retained"),
        quarantined = sum(status == "Quarantined"),
        rescued_flag = sum(rescued), representative_flag = sum(representative),
        retained_representative_flag = sum(representative & status == "Retained"),
        genus_labels = data.table::uniqueN(genus),
        retained_genus_labels = data.table::uniqueN(genus[status == "Retained"]),
        rescued_but_quarantined = sum(rescued & status == "Quarantined"),
        representative_but_quarantined = sum(representative & status == "Quarantined")),
    by = marker][order(marker)]
}

genus_summary <- function(x) {
  d <- x[, .(barcodes = .N, retained = sum(status == "Retained"),
             quarantined = sum(status == "Quarantined"), rescued_flag = sum(rescued),
             representative_flag = sum(representative),
             retained_representative_flag = sum(representative & status == "Retained")), by = .(genus, marker)]
  d[, quarantine_pct := round(100 * quarantined / barcodes, 4)]
  data.table::setorder(d, -barcodes, genus, marker)
  d[]
}

# Database overview toggle: per decision, count original records or distinct genus labels.
decision_summary <- function(x, unit = c("Original records", "Genera")) {
  unit <- match.arg(unit)
  value <- if (unit == "Genera") "genera" else "original_records"
  d <- x[, list(value = if (unit == "Genera") data.table::uniqueN(genus) else .N),
         by = .(marker, reason_display)]
  data.table::setnames(d, "value", value)
  data.table::setorderv(d, c("marker", "reason_display"))
  d[]
}

# Server-side column sorting -------------------------------------------------
# Visible column label -> data column for each paginated table. Labels must
# match the names public_table() assigns, since the browser sends labels.
SORTABLE_COLUMNS <- list(
  barcode_table = c("Sequence ID" = "barcode_id", "DNA region" = "marker",
    "Genus" = "genus", "Plant name" = "species", "Included in database" = "status",
    "Record decision" = "reason_display"),
  genus_table = c("Genus" = "genus", "DNA region" = "marker",
    "Matching records" = "barcodes", "Kept records" = "retained",
    "Removed records" = "quarantined",
    "Kept selected reference records" = "retained_representative_flag",
    "Removed records (%)" = "quarantine_pct"),
  assignment_table = c("Dataset" = "dataset", "DNA region" = "marker",
    "Database step" = "stage", "Plant or result" = "assignment",
    "Result" = "outcome", "Reads" = "reads", "All dataset reads (%)" = "pct_all_reads"),
  delta_table = c("Dataset" = "dataset", "DNA region" = "marker",
    "Plant or result" = "assignment", "Result" = "outcome",
    "All dataset reads" = "total_reads", "Original reads" = "raw_reads",
    "Curated reads" = "cleaned_reads", "Read difference" = "delta_reads",
    "Original reads (%)" = "raw_pct", "Curated reads (%)" = "cleaned_pct",
    "Difference (percentage points)" = "delta_percentage_points"),
  transition_table = c("Dataset" = "dataset", "DNA region" = "marker",
    "Comparison" = "comparison", "Starting step" = "from_stage",
    "Ending step" = "to_stage", "Before" = "from", "After" = "to",
    "Reads" = "reads", "Change" = "change", "All dataset reads (%)" = "pct_all_reads")
)

# Sort key in the words the visitor sees, so displayed values and sort order agree.
public_sort_key <- function(column, values) {
  if (column == "dataset") return(public_dataset(values))
  if (column %in% c("stage", "from_stage", "to_stage"))
    return(unname(STAGES[as.character(values)]))
  if (column %in% c("assignment", "from", "to")) return(public_assignment(values))
  if (column %in% c("outcome", "change")) return(public_outcome(values))
  if (column == "status") return(ifelse(values == "Retained", "Kept", "Removed"))
  values
}

# Sort a full filtered table by a clicked column label. spec is a list with
# $column (visible label) and $dir ("asc" or "desc"); NULL or unknown labels
# leave the table's default order untouched.
apply_server_sort <- function(d, table_id, spec) {
  mapping <- SORTABLE_COLUMNS[[table_id]]
  if (is.null(mapping) || is.null(spec) || !is.list(spec) ||
      is.null(spec$column) || !spec$column %in% names(mapping)) return(d)
  column <- unname(mapping[spec$column])
  if (!column %in% names(d)) return(d)
  key <- public_sort_key(column, d[[column]])
  numeric <- !is.character(key)
  if (!numeric) key <- tolower(as.character(key))
  d$.sort_key <- key
  descending <- identical(spec$dir, "desc")
  data.table::setorderv(d, ".sort_key", if (descending) -1L else 1L, na.last = TRUE)
  d[, .sort_key := NULL]
  d[]
}

page_table <- function(x, page = 1, per_page = 25, order_by = "barcode_id") {  d <- data.table::copy(x)
  if (nrow(d) && length(order_by)) data.table::setorderv(d, intersect(order_by, names(d)))
  per_page <- suppressWarnings(as.integer(per_page[1]))
  if (is.na(per_page) || per_page < 1L) per_page <- 25L
  per_page <- min(100L, per_page)
  total_pages <- max(1L, ceiling(nrow(d) / per_page))
  page <- suppressWarnings(as.integer(page[1]))
  if (is.na(page)) page <- 1L
  page <- max(1L, min(total_pages, page))
  rows <- if (nrow(d)) d[seq.int((page - 1L) * per_page + 1L, min(page * per_page, nrow(d)))] else d
  list(rows = rows, page = page, pages = total_pages, total = nrow(d), per_page = per_page)
}

select_barcode <- function(x, barcode_id) {
  if (is.null(barcode_id) || length(barcode_id) != 1L || is.na(barcode_id)) return(x[0])
  target_id <- barcode_id
  x[x$barcode_id == target_id]
}

outcome_class <- function(x) {
  ifelse(x == "abstain", "Abstain",
         ifelse(x == "multi", "Ambiguous (multiple genera)",
                ifelse(x %in% c("non_plant", "non-plant"), "Non-plant hit", "Assigned plant genus")))
}

validate_read_input <- function(x) {
  require_columns(x, c("dataset", "marker", names(STAGES), "qseqid", "size"))
  if (!nrow(x) || anyNA(x)) stop("Read input is empty or has missing values.")
  if (!is.numeric(x$size) || any(!is.finite(x$size) | x$size <= 0 | x$size != floor(x$size)))
    stop("Read weights must be finite positive integers.")
  if (any(!nzchar(x$dataset)) || any(!x$marker %in% c("ITS1", "ITS2")))
    stop("Invalid dataset or marker.")
  if (anyDuplicated(x[, .(dataset, marker, qseqid)])) stop("Duplicate dataset/marker/query ID.")
  if (any(vapply(x[, names(STAGES), with = FALSE], function(y) any(!nzchar(y)), logical(1))))
    stop("Empty stage outcome.")
  invisible(TRUE)
}

transition_type <- function(from, to) {
  a <- outcome_class(from); b <- outcome_class(to)
  ifelse(from == to, "Unchanged",
         ifelse(a == "Assigned plant genus" & b == a, "Reassigned plant genus",
                ifelse(a == "Assigned plant genus", paste("Plant genus to", tolower(b)),
                       ifelse(b == "Assigned plant genus",
                              paste(a, "to plant genus"), paste(a, "to", tolower(b))))))
}

summarize_reads <- function(x) {
  validate_read_input(x)
  totals <- x[, .(source_centroid_rows = .N, weighted_reads = sum(as.numeric(size))),
              by = .(dataset, marker)]
  assignments <- data.table::rbindlist(lapply(names(STAGES), function(st) {
    d <- x[, .(reads = sum(as.numeric(size)), centroid_rows = .N),
           by = .(dataset, marker, assignment = get(st))]
    d[, `:=`(stage = st, outcome = outcome_class(assignment))]
    d[, total_reads := sum(reads), by = .(dataset, marker)]
    d[, pct_all_reads := 100 * reads / total_reads]
    d[]
  }))
  pairs <- list(c("D0", "D4"), c("D0", "D1"), c("D1", "D2"), c("D2", "D3"), c("D3", "D4"))
  transitions <- data.table::rbindlist(lapply(pairs, function(p) {
    d <- x[, .(reads = sum(as.numeric(size)), centroid_rows = .N),
           by = .(dataset, marker, from = get(p[1]), to = get(p[2]))]
    d[, `:=`(from_stage = p[1], to_stage = p[2],
             comparison = paste(p, collapse = " -> "), change = transition_type(from, to))]
    d[, total_reads := sum(reads), by = .(dataset, marker)]
    d[, pct_all_reads := 100 * reads / total_reads]
    d[]
  }))
  data.table::setorder(assignments, dataset, marker, stage, -reads, assignment)
  data.table::setorder(transitions, dataset, marker, from_stage, to_stage, -reads, from, to)
  list(read_totals = totals, assignments = assignments, transitions = transitions)
}

filter_assignments <- function(x, datasets, stages = names(STAGES), query = "") {
  x[dataset %in% datasets & stage %in% stages & literal_match(assignment, query)]
}

filter_transitions <- function(x, datasets, comparison = "D0 -> D4", change = "All", query = "") {
  wanted_comparison <- comparison
  d <- x[dataset %in% datasets & x$comparison == wanted_comparison]
  if (!is.null(change) && change == "Changed only") d <- d[from != to]
  if (!is.null(change) && change == "Unchanged only") d <- d[from == to]
  d[literal_match(from, query) | literal_match(to, query)]
}

raw_cleaned_delta <- function(x, datasets) {
  d <- x[dataset %in% datasets & stage %in% c("D0", "D4")]
  if (!nrow(d)) return(data.table::data.table(
    dataset = character(), marker = character(), assignment = character(), outcome = character(),
    raw_reads = numeric(), cleaned_reads = numeric(), delta_reads = numeric(),
    total_reads = numeric(), raw_pct = numeric(), cleaned_pct = numeric(), delta_percentage_points = numeric()))
  wide <- data.table::dcast(d, dataset + marker + assignment + outcome + total_reads ~ stage,
                            value.var = "reads", fill = 0)
  for (st in c("D0", "D4")) if (!st %in% names(wide)) wide[, (st) := 0]
  data.table::setnames(wide, c("D0", "D4"), c("raw_reads", "cleaned_reads"))
  wide[, `:=`(delta_reads = cleaned_reads - raw_reads, raw_pct = 100 * raw_reads / total_reads,
              cleaned_pct = 100 * cleaned_reads / total_reads)]
  wide[, delta_percentage_points := cleaned_pct - raw_pct]
  data.table::setorder(wide, dataset, -raw_reads, assignment)
  wide[]
}

safe_https <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) &&
    grepl("^https://[A-Za-z0-9][A-Za-z0-9.-]*(:[0-9]+)?(/[^[:space:]<>\"']*)?$", x) &&
    !grepl("example\\.(com|org|net)|localhost|127\\.0\\.0\\.1|UNCONFIGURED|CHANGEME", x, ignore.case = TRUE)
}

artifact_status <- function(artifact) {
  required <- c("label", "version", "url", "sha256")
  if (!all(required %in% names(artifact))) return("UNCONFIGURED: missing fields")
  if (!nzchar(trimws(artifact$url))) return("UNCONFIGURED: no URL")
  if (!safe_https(artifact$url)) return("UNCONFIGURED: invalid HTTPS URL")
  if (!nzchar(trimws(artifact$version))) return("UNCONFIGURED: version required")
  if (!grepl("^[a-fA-F0-9]{64}$", artifact$sha256))
    return("UNCONFIGURED: SHA-256 required")
  "Configured (external; not fetched or verified by this app)"
}

load_portal_data <- function(path = "data/portal_data.rds") {
  if (!file.exists(path)) stop("Missing packaged data: ", path, ". See README.md.")
  x <- readRDS(path)
  if (!identical(x$release, RELEASE) || !identical(x$schema_version, 1L))
    stop("Unsupported data bundle release or schema.")
  for (n in c("barcodes", "read_totals", "assignments", "transitions", "input_manifest"))
    x[[n]] <- data.table::as.data.table(x[[n]])
  x$barcodes <- normalize_barcodes(x$barcodes)
  require_columns(x$assignments, c("dataset", "marker", "stage", "assignment", "reads", "outcome", "pct_all_reads"))
  require_columns(x$transitions, c("dataset", "marker", "comparison", "from", "to", "reads", "change", "pct_all_reads"))
  x
}

# Presentation only: internal identifiers and numeric cells remain unchanged.
public_dataset <- function(x) unname(DATASETS[as.character(x)])
public_outcome <- function(x) {
  x <- gsub("Abstain", "No assignment", as.character(x), fixed = TRUE)
  x <- gsub("abstain", "no assignment", x, fixed = TRUE)
  x <- gsub("Ambiguous (multiple genera)", "Several possible genera", x, fixed = TRUE)
  x <- gsub("ambiguous (multiple genera)", "several possible genera", x, fixed = TRUE)
  x <- gsub("Non-plant hit", "Non-plant match", x, fixed = TRUE)
  gsub("non-plant hit", "non-plant match", x, fixed = TRUE)
}
public_assignment <- function(x) {
  x <- as.character(x)
  x[x == "abstain"] <- "No assignment"
  x[x == "multi"] <- "Several possible genera"
  x[x %in% c("non_plant", "non-plant")] <- "Non-plant match"
  x
}
public_table <- function(x) {
  d <- data.table::copy(data.table::as.data.table(x))
  # Source flags stay in the original audit download, not ordinary tables.
  drop <- intersect(names(d), c("rescued", "representative", "rescued_flag",
    "representative_flag", "rescued_but_quarantined", "representative_but_quarantined",
    "quarantine_reason", "source_centroid_rows", "centroid_rows"))
  if (length(drop)) d[, (drop) := NULL]
  if ("dataset" %in% names(d)) d[, dataset := public_dataset(dataset)]
  for (col in intersect(c("stage", "from_stage", "to_stage"), names(d)))
    data.table::set(d, j = col, value = unname(STAGES[as.character(d[[col]])]))
  if ("comparison" %in% names(d)) d[, comparison := vapply(strsplit(comparison, " -> ", fixed = TRUE),
    function(p) paste(unname(STAGES[p]), collapse = " → "), character(1))]
  for (col in intersect(c("assignment", "from", "to"), names(d)))
    data.table::set(d, j = col, value = public_assignment(d[[col]]))
  for (col in intersect(c("outcome", "change"), names(d)))
    data.table::set(d, j = col, value = public_outcome(d[[col]]))
  if ("status" %in% names(d)) d[, status := ifelse(status == "Retained", "Kept", "Removed")]
  labels <- c(barcode_id = "Sequence ID", marker = "DNA region", genus = "Genus", species = "Plant name",
    status = "Included in database", reason_display = "Record decision", raw_barcodes = "Original records",
    barcodes = "Matching records", retained = "Kept records", quarantined = "Removed records",
    retained_representative_flag = "Kept selected reference records", genus_labels = "Original genus labels",
    retained_genus_labels = "Kept genus labels", quarantine_pct = "Removed records (%)",
    dataset = "Dataset", stage = "Database step", outcome = "Result", assignment = "Plant or result",
    reads = "Reads", weighted_reads = "Reads", total_reads = "All dataset reads", pct_all_reads = "All dataset reads (%)",
    from = "Before", to = "After", from_stage = "Starting step", to_stage = "Ending step",
    comparison = "Comparison", change = "Change", raw_reads = "Original reads", cleaned_reads = "Curated reads",
    delta_reads = "Read difference", raw_pct = "Original reads (%)", cleaned_pct = "Curated reads (%)",
    delta_percentage_points = "Difference (percentage points)",
    original_records = "Original records", genera = "Genera")
  # Whole read/record counts print with thousands separators; percentages keep decimals.
  # Format before renaming so the count-column names still match.
  count_columns <- intersect(names(d), c("raw_barcodes", "retained", "quarantined", "barcodes",
    "original_records", "genera", "genus_labels", "retained_genus_labels", "representative_flag",
    "retained_representative_flag",
    "reads", "weighted_reads", "total_reads", "raw_reads", "cleaned_reads", "delta_reads"))
  for (col in count_columns)
    data.table::set(d, j = col, value = format(as.numeric(d[[col]]),
      big.mark = ",", trim = TRUE, scientific = FALSE))
  cols <- intersect(names(d), names(labels))
  data.table::setnames(d, cols, unname(labels[cols]))
  d[]
}

# No user-supplied path is ever joined to the filesystem.
download_path <- function(filename, root = "data/downloads") {
  if (length(filename) != 1L || is.na(filename) || basename(filename) != filename ||
      !grepl("^[A-Za-z0-9_.-]+$", filename)) stop("Invalid download filename.")
  base <- normalizePath(root, mustWork = TRUE)
  path <- normalizePath(file.path(base, filename), mustWork = TRUE)
  if (!startsWith(path, paste0(base, "/"))) stop("Download outside release directory.")
  path
}
release_manifest <- function() {
  d <- data.table::fread(download_path("release_manifest.tsv"))
  require_columns(d, c("Database", "File", "Sequences", "Genus labels", "Bytes", "SHA256"))
  if (anyDuplicated(d$File)) stop("Duplicate download filename.")
  invisible(vapply(d$File, download_path, character(1)))
  d
}
