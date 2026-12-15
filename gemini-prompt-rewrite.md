# Role & Objective
Act as a Senior R Developer and Epidemiologist. Build a complete, reproducible, self-contained **Quarto Parameterized Reporting** demonstration project designed to run in **Positron** (R console). 

The purpose of this project is a live management walkthrough at **Queensland Health (Public Health Intelligence Branch)** demonstrating how a single parameterized Quarto pipeline can automatically generate bespoke, publication-grade **HTML** (interactive) and **PDF** (strictly 4-page A4 booklet layout) health indicator profiles for different Hospital and Health Services (HHSs).

---

# 1. Project Architecture & File Structure
Create a clean, modular R project structure. Output the exact directory tree and complete, runnable code for every file:

```text
qld-health-hhs-profiles/
├── _quarto.yml                 # Shared project configuration
├── steering.R                  # Master orchestration script (run from R console)
├── R/
│   ├── 01_generate_data.R      # Creates uniform synthetic datasets in /data
│   ├── 02_helpers.R            # Theme palettes, KPI card builders, & dual-format plot wrappers
│   └── 03_best_buy_modules.R   # Modular functions/child-doc logic for the 4 "Best Buy" sections
├── data/                       # Output folder for generated .rds or .csv synthetic datasets
├── report_template.qmd         # Main parameterized Quarto report
├── styles/
│   ├── custom.scss             # HTML styling (Qld Health palette, callouts, value boxes)
│   └── print_a4.typ (or .css)  # Strict 4-page A4 print layout styling
└── reports/
    ├── HTML/                   # Output directory for rendered HTML reports
    └── PDF/                    # Output directory for rendered PDF reports

2. Coding & Package Standards
R Style: Use modern tidyverse (dplyr, tidyr, purrr, ggplot2, stringr, readr) unless base R is demonstrably cleaner/faster.

Dual-Output Strategy (CRITICAL): Ensure report_template.qmd seamlessly handles both formats without crashing:

Use knitr::is_html_output() inside helper functions so plots render as native interactive plotly (or ggplotly()) charts in HTML, and crisp high-DPI static ggplot2 charts in PDF.

For PDF generation, use Typst (format: typst) so that the strict 4-page A4 grid layout and pastel section themes render reliably without fragile LaTeX hacks. (State which PDF engine you chose and why).

Dynamic Narrative: Write helper functions that dynamically generate epidemiological summary text (e.g., calculating percentage changes, 20-year trends, and whether an HHS is significantly above/below the Queensland state average) rather than hardcoding static text.

3. Synthetic Data Generation (R/01_generate_data.R)
Create realistic, epidemiologically plausible synthetic datasets (2006–2025, 20-year trend) saved to /data for the 4 target HHSs (Metro North, Metro South, Gold Coast, Sunshine Coast) plus a Queensland (State) benchmark. Datasets should contain the data for all HHSs and QLD benchmark, but the report will filter to the selected HHS based on the hhs_name parameter. 

Uniform Schema: Keep column names and data structures as consistent as possible across all files (e.g., hhs_name, year, sex, age_group, seifa_quintile, aria_category, first_nations_status, indicator_category, count, asr_per_100k, lower_ci, upper_ci).

Epidemiological Realism: Ensure patterns reflect real-world Australian public health trends (e.g., Gold Coast & Sunshine Coast having slightly older age profiles; Metro South having higher cultural/socioeconomic diversity; declining smoking rates over 20 years; rising chronic disease/PPH pressures in lower SEIFA quintiles).

Separate Files: 
Datasets should be generated and saved by "type" (demographics, hospitalisations, pph, best_buys_smoking, best_buys_alcohol, best_buys_cancer, best_buys_immunisation).
Generate distinct datasets for:
demographics.rds (Population, % First Nations, % 65+, % Quintile 1–2 SEIFA, ED presentations)

hospitalisations.rds (20-yr ASR by sex, 15-yr age groups)
hosp_causes.rds (Top ICD-10-AM chapters for latest year of admissions)
pph.rds (Potentially Preventable Hospitalisations: Total, Acute, Chronic, Vaccine-preventable)

best_buys_smoking.rds

best_buys_alcohol.rds

best_buys_cancer.rds (Incidence & 5-year relative survival)

best_buys_immunisation.rds (Childhood & adult coverage %)

4. Report Parameters & Page-by-Page Layout (report_template.qmd)
Configure YAML parameters so the report accepts:

hhs_name: Character (e.g., "Metro North")

best_buys: Character vector of length 2 selected from c("smoking", "alcohol", "cancer", "immunisation")
(Alternatively - have the HHS and its domain best buys pre-mapped in some kind of config file in the steering.R script so the user only needs to select the HHS.??)

PDF Layout (Strictly 4 A4 Pages — Booklet Style)
Enforce exact page breaks ({{< pagebreak >}}) and grid layouts so nothing overflows onto a 5th page:

Page 1: Front Matter (Cover Page)

Queensland Health corporate aesthetic (corporate header block, clean typography).

Dynamic Report Title (e.g., "Health & Wellbeing Profile: [HHS Name] Hospital and Health Service"), Report Date, "Prepared by: Public Health Intelligence Branch, Queensland Health", and branch contact block.

Brief executive overview of how to read the profile.

Page 2: Core Acute Care & Hospitalisation Profile (Subtle Pastel Slate/Blue Theme)

Top Strip (6 KPI Value Boxes in a 2×3 grid):

Estimated Resident Population

% First Nations Peoples

% Aged 65+ Years

% Living in Most Disadvantaged Quintiles (SEIFA Q1–Q2)

Total Hospital Episodes (Latest Year)

Emergency Department Presentations (Latest Year)

Middle Section (Top Half of Remaining Page) — All-Cause Hospitalisations:

Dynamic epidemiological summary callout.

Chart 1A: 20-year trend of Age-Standardised Hospitalisation Rates (ASR per 100,000) for Persons, Males, and Females.

Chart 1B (Side-by-side benchmark): Compact horizontal lollipop/dumbbell chart comparing [HHS Name] vs. Queensland Persons ASR in the latest year.

Chart 1C & 1D: 20-year ASR trend by 15-year age brackets (0–14, 15–29, 30–44, 45–59, 60–74, 75+) alongside a horizontal bar chart of Top 5 Leading Causes of Admission (ICD-10-AM chapters).

Bottom Section (Bottom Half of Remaining Page) — Potentially Preventable Hospitalisations (PPH):

Dynamic summary callout on primary care sensitivity.

Chart 2A: 20-year PPH ASR trend disaggregated by category (Total, Acute, Chronic, Vaccine-preventable).

Chart 2B: Compact lollipop/dumbbell benchmark comparing [HHS Name] Total PPH rate against the Queensland average.

Page 3: Modular "Best Buys" Focus Areas (Split into Top Half & Bottom Half)

Dynamically renders the two indicators passed in params$best_buys (or via config see above).

Give the top half a Soft Sage/Mint pastel tint and the bottom half a Soft Warm Sand/Amber pastel tint to visually separate the two modules.

Each half must contain:

Key narrative insight & headline metric callout.

Equity breakdown chart/mini-table showing disparities by SEIFA quintile, ARIA remoteness (where applicable), and First Nations status.

Trend chart + Queensland state average comparison.

Page 4: Back Matter (Technical Notes & Governance)

Data sources (e.g., Queensland Hospital Admitted Patient Data Collection, ABS Estimated Resident Population, Australian Immunisation Register).

Epidemiological methods (Direct age-standardisation to the 2001 Australian Standard Population, 95% confidence intervals, SEIFA IRSD definitions).

Citations, caveats, and corporate footer.

HTML Layout Adaptations
When rendered to HTML:

Include a floating Table of Contents (toc: true, toc-location: left).

Remove strict A4 page-height constraints so interactive charts breathe naturally.

Render all charts as interactive plotly widgets with clean hover tooltips (HHS, Year, Rate, 95% CI).

5. Master Orchestration Script (steering.R)
Write a clean steering.R script executable directly inside Positron's R console that:

Checks/installs required packages (quarto, tidyverse, plotly, scales, patchwork, etc.).

Sources R/01_generate_data.R if /data is empty.

Defines a configuration tibble mapping each of the 4 HHSs to their tailored pair of best_buys (e.g., Metro North -> c("cancer", "smoking"), Metro South -> c("alcohol", "immunisation"), etc.).

Loops over the configuration tibble using purrr::pwalk() and calls quarto::quarto_render() twice per HHS (once for html, once for pdf), cleanly naming and routing files into /reports/HTML/ and /reports/PDF/ without leaving temporary build artifacts in the root folder.