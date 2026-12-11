# Deployment-owned settings. The app does NOT fetch any of these URLs.
# Leave a field blank until a real public versioned release is available.
# Each enabled artifact needs an HTTPS URL, release version and exact SHA-256.
portal_config <- list(
  resource_name = "Plant ITS metabarcoding database",
  version_note = "MCPlantITS1.1 / MCPlantITS2.1",
  hosted_shiny_url = "https://seantbresnahan.shinyapps.io/metacleaner-db/",
  artifacts = list(
    list(label = "ITS1 raw reference FASTA", version = "", url = "", sha256 = ""),
    list(label = "ITS2 raw reference FASTA", version = "", url = "", sha256 = ""),
    list(label = "ITS1 cleaned reference FASTA", version = "", url = "", sha256 = ""),
    list(label = "ITS2 cleaned reference FASTA", version = "", url = "", sha256 = ""),
    list(label = "ITS1 cleaned taxonomy", version = "", url = "", sha256 = ""),
    list(label = "ITS2 cleaned taxonomy", version = "", url = "", sha256 = ""),
    list(label = "Versioned database release manifest", version = "", url = "", sha256 = "")
  )
)
