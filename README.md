# IEP Seasonal Monitoring Report (`Status-and-Trends`)

Automated R (`{targets}`) data pipeline and **Quarto** website visualizing multi-decade status and trends of hydrology, water quality, lower food web, ecosystem stressors, and fishes in the **San Francisco Bay-Delta Estuary**.

Published site: [IEP Seasonal Monitoring Report](https://interagencyecologicalprogram.github.io/Status-and-Trends/)

---

## Key Features of the Modernized Pipeline & Report

1. **Automated EDI-First Data Ingestion (Zero Hardcoded Years)**:
   - Dynamically resolves the newest Environmental Data Initiative (EDI) package revisions via PASTA REST / `EDIutils` (`R/utils_edi.R`).
   - **Fish Monitoring**: Uses **`deltafish` (`edi.1075`)**—built by [sbashevkin/LTMRdata](https://github.com/sbashevkin/LTMRdata)—live for EDSM, SKT (2004–2023), 20-mm (Delta & Longfin Smelt), STN auto-extension, San Francisco Bay Study (Anchovy, Winter Longfin Smelt, White Sturgeon YCI extension), and DJFMP Beach Seine Pikeminnow, paired with direct live EDI pulls for **DJFMP Chipps Island** (`edi.244`, unmarked Winter-Run Chinook), **YBFMP** (`edi.233`), **EDSM** fresher-date supplements (`edi.415`), and CDFW `FMWTindices.csv`. Frozen/periodic series (reorganized Adult White Sturgeon trammel net and CSTARS hyperspectral aquatic vegetation) are explicitly labeled `static_legacy` / `static_published` in provenance.
   - **Water Quality & Zooplankton**: Uses live EMP DWQ (`edi.458`) + STN Microcystis (`edi.1413`), and live `zooper` (`edi.539`, EMP BPUE with fixed-station core filtering).
   - **Hydrology & Salmon**: Dynamically parses live CDEC `WSIHIST` (Sacramento & San Joaquin Water Year Indices), CNRA Open Data CKAN Dayflow (`OUT` and `X2`), and CBR SacPAS (GrandTab & Red Bluff Diversion Dam). Strictly QA/QC'd published data streams only (no provisional sensor splicing).
2. **Dual-Audience Quarto Website (`report/` → `docs/`)**:
   - **For Managers**: Executive landing page with KPI cards, filterable **Estuary Status Scorecard**, Sacramento & San Joaquin Water Year charts, interactive **Leaflet** regions & stations map, and auto-generated **Seasonal Ecological Synthesis** callouts.
   - **For Scientists**: Interactive `ggiraph` charts with hover tooltips, **dual Long-Term + Recent 15-Year (post-POD) baselines**, IQR uncertainty ribbons, Water Year Type color coding, new **Surface Salinity (PSU)**, **X2**, and **USFWS EDSM** indicators, a **Cross-Seasonal & Flow–Biology Synthesis** page, 1-click CSV data downloads, and an auto-generated **EDI DOI Provenance Table**.

---

## Quick Start

### 1. Optional: Configure Your EDI API Key (Recommended for Live Runs)
To authenticate seamlessly with EDI PASTA for bulk downloads, generate an API key in the [EDI Portal](https://portal.edirepository.org/) and add it to a local `.Renviron` file (gitignored):

```text
EDI_API_KEY="your_edi_api_key_here"
```

In GitHub Actions, store the same key as a repository secret named `EDI_API_KEY`.

### 2. Run the Full Pipeline & Render the Quarto Report

```bash
# Live mode: checks EDI, CNRA, CDEC, and SacPAS for newest revisions, runs QA, renders docs/
Rscript scripts/run_pipeline.R --mode=live

# Offline mode: builds from committed cached snapshots in data/ (fast local testing)
Rscript scripts/run_pipeline.R --mode=offline
```

Or run the declarative `{targets}` workflow directly in R:

```r
targets::tar_make()
```

### 3. Preview Locally with Quarto

```bash
quarto preview report
```

---

## Repository Structure

```text
├── _targets.R                  # Declarative {targets} pipeline
├── config/indicators.yml       # Central registry of EDI IDs, thresholds & metadata
├── R/                          # Modular connectors, stats, QA, captions & plotting
├── report/                     # Quarto website (_quarto.yml, index, seasons, synthesis, metadata)
├── scripts/run_pipeline.R      # Single-command CLI runner (live or offline)
├── data/
│   ├── lookup/                 # Unified station coordinates & region boundaries
│   └── processed/              # Lightweight tidy CSV summaries + provenance.json
├── docs/                       # Rendered static HTML site for GitHub Pages
└── .github/workflows/          # Scheduled quarterly & manual CI/CD automation
```

---

## Contributions

Contributions are welcomed. Please see [Ettiquette.md](Ettiquette.md).
