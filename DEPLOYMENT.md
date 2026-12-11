# Hosting the plant ITS database website

## Runtime

R >= 4.1 and packages `shiny`, `ggplot2`, and `data.table` are required.
The app needs a writable temporary directory; its packaged data may otherwise
be read-only.

Run from the application folder:

```r
shiny::runApp(".", host = "127.0.0.1", port = 3838)
```

For deployment (e.g. shinyapps.io), publish `app.R`, `config.R`, `R/`, `www/`
(including `tables_sort.js` and the logo), and the complete `data/` folder,
including `data/downloads/`. The original build inputs are not needed. No R
dependencies were added; table sorting uses a local script, not a new package.
Use Shiny Server, Posit Connect, shinyapps.io, or another R-capable host with
WebSocket and HTTPS support. Let that host supervise the R process.

## Packaged downloads

The FASTA, plant-name tables, guide, manifest, and record-history file are served
by local Shiny download handlers. Leave their names and relative paths intact.
Verify the release manifest after any transfer. Do not expose the application
source folder as a general static web directory.

## Optional external links

`config.R` may contain real external download links with a version and SHA-256.
Blank or invalid settings are hidden. Only provide verified, public HTTPS URLs;
do not put credentials or private signed URLs in configuration.
The local database downloads work independently of these settings.

The static landing page (`index.html`, `landing.js`, `config.js`, `.nojekyll`)
lives at the repository root so GitHub Pages can serve it. Set `config.js` to
the actual deployed application URL. GitHub Pages can serve this landing page
but cannot run R Shiny itself. A blank URL produces a brief unavailable
message, not a fabricated working link.

## Versions and release checks

MCPlantITS1.1 and MCPlantITS2.1 identify the included database contents. Keep the
core release string, `config.R`, and RDS release metadata consistent. Follow the
identifier policy in `PROVENANCE.md` when changing database contents.

Before public release, test the real HTTPS endpoint, download permissions,
reverse-proxy URL prefix if used, and representative concurrent use.
