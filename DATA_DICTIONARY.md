# Application data

## Database files

`data/downloads/MCPlantITS1.1_sequences.fasta.gz` and the corresponding ITS2 file
contain all retained reference records. FASTA IDs join to their matching
`*_plant_names.tsv.gz` rows. The plant-name columns provide sequence ID, DNA
region, genus, source plant name, and taxonomy ID. The manifest specifies exact
file names, sizes, record counts, and checksums.

`original_record_history.tsv.gz` contains the complete source audit: barcode ID,
DNA region, genus/species labels, recorded first quarantine reason, rescue flag,
and representative flag. These are source decisions, not new portal findings.
The kept subset is defined by the retained reason; a representative flag alone
does not establish membership in a released database.

## Compact summaries

`data/portal_data.rds` stores the normalized barcode audit, genus summaries,
quality summaries, read totals, assignments, transitions, source manifest, and
schema/release metadata. Use `str(readRDS("data/portal_data.rds"), max.level = 1)`
to inspect the exact named components.

- Barcode IDs are unique; genus/species strings are source labels.
- `status` distinguishes retained and quarantined source records.
- Each record has one first quarantine reason.
- Historical rescue/representative flags can overlap other categories.
- Assignment rows summarize weighted reads for one dataset, marker, database
  stage, and assignment label.
- Transition rows summarize weighted reads moving between two recorded results
  for a specific dataset and stage comparison.
- Read percentages always use the complete corresponding dataset total, even
  when a displayed plant-name subset is selected.
- Nonassignment, ambiguous, and nonplant results remain distinct.

Internal stages D0–D4 mean original, removal of ambiguous tracts, removal of
unsupported records, removal of conflicting labels, and removal of nonplant
matches. Public controls and downloads use readable stage and dataset labels.
Different sections have their own filters; searches do not silently alter other
sections' totals.

## Search and display

Record text search is case-insensitive literal matching, not a regular expression
or DNA alignment. Tables paginate for display and every rendered table sorts by
clicking a column header (`www/tables_sort.js`; the sort is display-only and
does not change downloads). Download handlers return all matching rows with the
same whole-number formatting shown on screen. Genus plots use the displayed
ranking defined in their short captions. No new classification or species
validation is performed.

## Database overview toggle

`decision_summary()` produces one row per DNA region and record decision. With
'Original records' it counts source records; with 'Genera' it counts distinct
genus labels, including unresolved and hybrid labels as supplied. The two views
answer different questions and are not interchangeable: one removed record can
be the last record for its genus, so genus counts drop faster than record
counts. The toggle changes the plot and the summary table together.
