# Sources and database identifiers

## Reference downloads

The reference source is the existing primer-defined ITS1/ITS2 barcode collection.
`scripts/build_downloads.R` selects exactly records whose recorded
`quarantine_reason` is `retained`. It introduces no new sequence cleaning,
classification, or biological exclusion rule.

- ITS1: 65,034 original records; 59,665 retained records; 2,806 retained genus labels.
- ITS2: 40,434 original records; 37,365 retained records; 1,807 retained genus labels.
- All released FASTA headers and DNA strings match their retained source records.
- Every sequence ID has one matching plant-name row.
- Source genus labels use the existing audit grouping for unresolved higher-rank
  and hybrid names. This affects 212 ITS1 and 4 ITS2 source records; no new
  taxonomic assignment was made during export.

`data/database_sources.tsv` records input hashes and build sources.
`data/downloads/release_manifest.tsv` records output sizes and SHA-256 hashes.
`original_record_history.tsv.gz` preserves the complete original barcode audit,
including its historical flags. The release is not restricted to records carrying
a representative flag.

## Identifier policy

**MCPlantITS1.1** and **MCPlantITS2.1** are local accession.version-style database
identifiers, not NCBI or RefSeq accessions. The stable prefix names the resource
and DNA region. The suffix begins at `.1` and increments when released sequences,
included records, or taxonomic labels change. Wording, styling, and other
website-only changes do not increment the database identifier. Preserve previous
releases and their manifests when issuing a new database version.

## Example pollen datasets

The compact application data preserve the existing read-weighted classifications:

| Public label | Original archive ID | Reads | Primary study |
|---|---|---:|---|
| Ohio honey bee pollen | SRP044703 | 1,216,243 | Richardson et al.; doi:10.3732/apps.1400066 |
| Philadelphia honey bee pollen | SRP201109 | 6,611,743 | Sponsler et al.; doi:10.1002/ecs2.3102 |
| Pennsylvania mason bee provisions | SRP450606 | 196,711 | Crone et al.; doi:10.1002/ece3.10640 |

Ohio comprises spring 2013 pollen balls collected in Madison County; Philadelphia
comprises urban honey bee pollen collections during April–October; Pennsylvania
comprises Osmia cornifrons larval provisions. The portal does not realign reads.
Percentages retain all reads in the corresponding dataset as their denominator.
Read counts do not measure plant abundance; these examples do not independently
validate species identity or classification accuracy.

The RDS summary components are unchanged from their verified source apart from
release metadata. Barcode decisions, read groups, weights, and classifications
are retained. Low-level source identifiers remain internal; public summaries
use the readable labels above.

## Public release

No service has been deployed and no Zenodo DOI has been assigned by this package.
The maintainer must verify data reuse permissions, archive a lasting release,
and configure the actual hosted address before public launch.
