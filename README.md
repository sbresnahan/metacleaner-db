# Plant ITS metabarcoding database

An R Shiny website for downloading plant ITS references, finding records by plant
name or sequence ID, browsing genera, and exploring three example pollen datasets.
Visitors do not need to run metacleaner to use the website.

## Start locally

Install R and the three runtime packages once:

```r
install.packages(c("shiny", "ggplot2", "data.table"))
```

Open R in this folder and run:

```r
shiny::runApp(".")
```

Or run `Rscript -e 'shiny::runApp(".")'`. Keep the entire folder together.

## Included databases

| Identifier | Sequences | Genus labels |
|---|---:|---:|
| MCPlantITS1.1 | 59,665 | 2,806 |
| MCPlantITS2.1 | 37,365 | 1,807 |

Downloads are already included: compressed FASTA sequences, matching plant-name
tables, a file/checksum manifest, a guide, and the complete original record history.
Each database contains every retained accession, not only unique representatives.
No external download URL is needed for these files.

## Website sections

- **Downloads:** reference files, matching plant names, and database history
  (GenBank retrieval dates, search terms, and PCR primers).
- **Search sequences:** plant-name and sequence-ID record search, not DNA alignment.
- **Browse genera:** searchable summaries and plots.
- **Database overview:** database sizes and cleaning summaries, with a toggle
  between original-record and genus-label counts.
- **Read changes:** Ohio honey bee pollen, Philadelphia honey bee pollen, and
  Pennsylvania mason bee provisions, before and after database changes, with
  plain-English step definitions.
- **Citations:** references for the example datasets and GenBank, plus how to
  cite this resource.

All tables sort by clicking a column header, and plots use a colorblind-friendly
palette. The metacleaner logo appears at the right of the page header.

## Maintainers

See `DEPLOYMENT.md` for hosting, `PROVENANCE.md` for source and identifier policy,
and `DATA_DICTIONARY.md` for data fields. The app uses packaged local data; it
does not contact external services at startup. The landing page (`index.html`,
`landing.js`, `config.js`) is served by GitHub Pages from this repository root;
set the deployed app URL in `config.js` and in `config.R` (`hosted_shiny_url`).
