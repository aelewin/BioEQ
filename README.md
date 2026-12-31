# BioEQ: Bioequivalence Analysis Platform

[![R Version](https://img.shields.io/badge/R-%3E%3D%204.4.0-blue.svg)](https://cran.r-project.org/)
[![License](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)
[![Version](https://img.shields.io/badge/Version-1.1.0-brightgreen.svg)]()

## Overview

BioEQ is a Shiny-based bioequivalence analysis platform providing regulatory-compliant NCA, statistical analysis, and reporting for pharmaceutical studies. It is designed for both scientists who want a point-and-click interface and R users who want direct access to the underlying functions.

---
> **New to R?** Follow the beginner-friendly [Installation Guide](docs/INSTALLATION_GUIDE.md) — it walks through installing R, RStudio, and BioEQ from scratch with no prior experience required.

---

## Application Modules

### Data Upload
Upload concentration-time data or pre-calculated PK parameter datasets. The upload module validates column structure, detects study design, and previews the data before analysis.

![DataUploadDemo](docs/images/Data_Upload.gif)

### Analysis Setup
Configure the full analysis pipeline: study design, NCA calculation method, ANOVA model, and BE assessment type.

- **Study designs**: 2×2×2 crossover, 2×2×3 replicate, 2×2×4 replicate, parallel group (auto-detected or manually set)
- **AUC methods**: Linear trapezoidal, log trapezoidal, mixed linear/log trapezoidal
- **ANOVA models**: Fixed effects (`lm`), mixed effects (`nlme`)
- **BE analysis types**: Average BE (ABE), Reference-Scaled ABE (RSABE), Average BE with Expanding Limits (ABEL)
- **Narrow therapeutic index (ABE)**: EMA tightened limits, AUC 90.00–111.11% (Cmax optional)
- **Carryover assessment**: ICH M13A-compliant detection (crossover designs)
- **Missing data**: BLQ → 0 imputation, middle-point interpolation, terminal LOCF

![DataUploadDemo](docs/images/Analysis_Setup.gif)

### Results
The results dashboard is organized across five tabs:

- **Summary** — BE assessment conclusion for primary PK parameters, missing data summary, and carryover assessment (if applicable)
- **BE Analysis** — Full bioequivalence analysis with 90% CIs and geometric mean ratios
- **PK Comparison** — Individual and mean T/R ratios with Test vs. Reference data
- **Subject Data** — Per-subject NCA parameter table with selectable columns
- **ANOVA Results** — Full ANOVA table with variance components

![DataUploadDemo](docs/images/Results.gif)

### Plots
Interactive and static visualizations of study data.

- Concentration-time profiles (linear and semi-log)
- Test/Reference overlay plots
- Individual and cumulative T/R ratio plots
- Period and sequence effect diagnostics

![DataUploadDemo](docs/images/Plots.gif)

### Exports & Reports
Export results and generate regulatory-ready reports.
- **Data exports**: CSV, Excel
- **Reports**: PDF, HTML, Word (`.docx`)
- **Plots**: High-resolution static graphics
- **R script**: Reproducible analysis code

![Exports and Reports Module Screenshot](docs/images/image-4.png)


### Validation
Built-in black-box validation engine that benchmarks BioEQ results against 59 embedded reference datasets spanning NCA, bioequivalence (parallel, 2×2×2 crossover, and full-replicate designs), and data-handling (missing data, carryover) — no filesystem access or external files needed; validation runs entirely within the app.

- **NCA** — the bear/Phoenix WinNonlin cross-validation profile ([Lee & Lee 2009](https://www.pkpd168.com/bear)) and the full 12-subject Theoph dataset against published Phoenix WinNonlin 6.3/7.0 output ([Kim et al. 2018](https://pmc.ncbi.nlm.nih.gov/articles/PMC6989226/)), plus BioEQ-generated internal consistency checks for AUC integration edge cases and λz best-fit tie-breaking.
- **Bioequivalence** — parallel-design ([Fuglsang et al. 2014](https://pmc.ncbi.nlm.nih.gov/articles/PMC4365103/), 11 datasets), 2×2×2 crossover ([Schütz et al. 2014](https://pubmed.ncbi.nlm.nih.gov/25212768/), 8 datasets), and full-replicate ABEL ([Schütz et al. 2020](https://link.springer.com/article/10.1208/s12248-020-0427-6) / the `replicateBE` package's reference datasets, 30 datasets).
- **Data handling** — BioEQ-generated datasets verifying missing-data imputation (exclude/interpolate/LOCF), ICH M13A carryover detection, and TTT λz point-selection.

![Validation Module Screenshot](docs/images/image-3.png)

### Anomaly Detection
Automated tools for flagging anomalous concentration-time profiles, outlier NCA parameters, and subject-level data quality issues. Includes pairwise profile comparison (duplicate, dilution, over-spike, reordered samples) and trend analysis. Available after the BE analysis is run; uses the uploaded data and the Analysis Setup settings.

![Anomaly Dectection Module Screenshot](docs/images/image-5.png)

### Sample Size
Power and sample size estimation for bioequivalence studies via the `PowerTOST` package, supporting ABE, RSABE (FDA Linearized, ncTOST), and ABEL designs. Results are automatically passed to the Randomization module via the autofill feature.

![Sample Size Module Screenshot](docs/images/image-6.png)

### Randomization
Full treatment sequence randomization for BE studies. Reproducible from seed, auditable, and verifiable.
- **Designs supported**: Parallel (T vs R), 2×2 Crossover, 2×2×3 Replicate (TRT|RTR), 2×2×4 Full Replicate (TRTR|RTRT), 2×3×3 Partial Replicate
- **Generate Schedule**: Configure design, sample size, optional group (block) randomization, RNG seed, optional stratification, and subject ID prefix. Autofill from the Sample Size module in one click.
- **Verify Schedule**: Re-enter parameters from an audit record and optionally upload a CSV to confirm all assignments are identical to the regenerated schedule.
- **Report**: Downloadable plain-text audit record and self-contained HTML pharmacist report. Includes algorithm details (Mersenne-Twister), seed, R version, schedule hash (SHA-256), and all parameters required for regulatory submission.
- **Reproducibility**: Uses base R only (no package version dependencies in the random stream); RNGkind locked to `Mersenne-Twister/Inversion/Rejection` for R ≥ 3.6.

![Randomization Module Screenshot](docs/images/image-8.png)

### Help & Support
User Guide, CSV templates, support contact, self-guided Tutorials — each with a step-by-step guide and a ready-to-use practice dataset — and easy to reference application information.

---

## Quick Start


### Install Dependencies

**Requires R >= 4.4.0.**

```r
# From the BioEQ project root
Rscript install_dependencies.R
```

This installs the 31 packages BioEQ loads directly; their ~103 supporting
dependencies are pulled in automatically. See
[docs/user_guide.md](docs/user_guide.md) section 2 for the complete
categorized package inventory (Base R / Recommended / Intended for Use /
Imports) with the tested version baseline.

### Launch the App

```r
# Recommended: from the BioEQ project root
Rscript launch_app.R

# Or from an R console
shiny::runApp("shiny", host = "127.0.0.1", port = 4000, launch.browser = TRUE)

# Or from the command line
cd /path/to/BioEQ
Rscript -e 'shiny::runApp("shiny", host="127.0.0.1", port=4000, launch.browser=TRUE)'
```

**Access the app at:** http://127.0.0.1:4000

### Instalation Guide
> **New to R?** Follow the beginner-friendly [Installation Guide](docs/INSTALLATION_GUIDE.md) instead — it walks through installing R, RStudio, and BioEQ from scratch with no prior experience required.

---

## Data Format

BioEQ is intentionally flexible about column naming — common variants (`subj`/`id`, `trt`/`drug`,
`conc`, `hr`, etc.) are auto-detected and mapped for you, with a chance to confirm or adjust the
mapping before analysis. Only **Subject** and **Treatment** are ever strictly required; everything
else below is recommended, with the app telling you what's actually needed once it knows which
design and data type you're working with.

### Concentration-Time Data
| Column | Required? | Description |
|---|---|---|
| `Subject` | **Required** | Unique subject identifier |
| `Treatment` | **Required** | Treatment code (`R` = Reference, `T` = Test) |
| `Time` | Recommended | Sampling time (hours) — needed to run NCA |
| `Concentration` | Recommended | Drug concentration (ng/mL or equivalent) — needed to run NCA |
| `Period` | Recommended | Study period number — needed for crossover/replicate designs |
| `Sequence` | Recommended | Treatment sequence (e.g., `RT`, `TR`) — auto-derived if omitted |

Supported file formats: CSV, Excel (`.xlsx`), tab-delimited

### PK Parameters Data
Pre-calculated AUC, Cmax, and Tmax values per subject can be uploaded directly for BE assessment
without running NCA. As with concentration-time data, only **Subject** and **Treatment** are
required; `Period`/`Sequence` are recommended for crossover/replicate designs, and at least one
recognized PK parameter column (AUC0t, AUC0inf, Cmax, Tmax, etc.) is needed.

---

## Analysis Methods

### Non-Compartmental Analysis (NCA)
- AUC<sub>0-t</sub> and AUC<sub>0-∞</sub> via linear, log, or mixed trapezoidal rules
- C<sub>max</sub> and T<sub>max</sub>
- Terminal elimination half-life (λ<sub>z</sub>)
- Apparent clearance (CL/F) and volume of distribution (Vz/F)

### Bioequivalence Assessment
| Method | Design | Reference |
|---|---|---|
| Average BE (ABE) | 2×2×2, parallel | FDA, EMA, ICH M13A |
| RSABE — FDA Linearized (Howe UCB) | 2×2×3, 2×2×4 replicate | FDA Guidance (May 2026), Appendix G, HVD/HVDP |
| RSABE — ncTOST | 2×2×3, 2×2×4 replicate | Tóthfalusi & Endrényi (2016) |
| ABEL | 2×2×3, 2×2×4 replicate | EMA Guideline |

### Statistical Analysis
- ANOVA: fixed effects (`lm`) and mixed effects (`nlme`)
- 90% confidence intervals on geometric mean ratios
- Intra-subject coefficient of variation (CV<sub>wR</sub>)
- Carryover detection per ICH M13A Section 2.2.3.3

---

## Application Structure

```
BioEQ/
├── R/                          # Core analysis functions
│   ├── bioeq_main.R            # Main pipeline orchestration
│   ├── nca_functions.R         # NCA calculations
│   ├── nca_pknca.R             # PKNCA-backed NCA engine
│   ├── be_analysis.R           # ABE / ABEL / study-design routing
│   ├── rsabe_analysis.R        # RSABE methods
│   ├── simple_anova.R          # ANOVA models
│   ├── carryover_detection.R   # ICH M13A carryover detection
│   ├── cumulative_be_analysis.R # Progressive cumulative BE
│   ├── missing_data_handling.R # BLQ/missing data strategies
│   ├── anomaly_detection.R     # Profile/parameter anomaly checks
│   ├── analysis_summary.R      # Console phase log / summary tables
│   ├── plotting.R              # Static & interactive plots
│   ├── randomization.R         # BE randomization engine (base R, reproducible)
│   ├── utils.R                 # Shared utilities
│   └── validation_runner.R     # Black-box validation engine
├── shiny/
│   ├── app.R                   # Application entry point
│   ├── ui/                     # Module UIs (one file per tab)
│   ├── server/                 # Module servers (one file per tab)
│   ├── utils/                  # Dashboard, help-text & report helpers
│   ├── templates/               # Report templates (Rmd)
│   └── www/                    # Static assets (CSS)
├── validation/                 # Validation reference datasets & scripts
├── docs/                       # User guide, installation guide, tutorials, images
│   └── tutorials/              # Self-guided practice datasets + HTML guides
├── scripts/                    # Maintenance scripts (dependency manifest, etc.)
├── DESCRIPTION
├── install_dependencies.R
└── launch_app.R
```

---


---

## License

MIT — see [LICENSE](LICENSE) for details.

## Authors

BioEQ Development Team

## Documentation

- [User Guide](docs/user_guide.md)
- [Shiny App Guide](shiny/README.md)

---

*Version 1.1.0*
