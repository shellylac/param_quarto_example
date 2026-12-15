# Queensland HHS profiles · Quarto demonstration

One parameterised template produces interactive, standalone HTML and a four-page A4 PDF for each of four HHSs. The numbers are synthetic, the HHS names are real, and the profiles are not Queensland Health publications.

## Run from the Positron R console

From the repository root:

```r
source("qld-health-hhs-profiles/steering.R", encoding = "UTF-8")
```

If you opened `qld-health-hhs-profiles` as its own project, use `source("steering.R", encoding = "UTF-8")` instead. The script checks R dependencies, installs missing packages from your configured repositories, and regenerates the fixed-seed data suite if any of its eight files are missing. It needs Quarto CLI 1.8 or later. It first tries Quarto on `PATH` or at `QUARTO_PATH`, then checks common Positron installation locations. If needed, set `QUARTO_PATH` to the full path to the Quarto executable. Typst is provided by Quarto; TinyTeX is not needed.

To load the steering functions without rendering, or to render only one HHS:

```r
options(qh.profiles.autorun = FALSE)
source("qld-health-hhs-profiles/steering.R", encoding = "UTF-8")
render_profiles(hhs = "Metro North", report_date = "2026-12-15")
```

| HHS | First module | Second module |
| --- | --- | --- |
| Metro North | Cancer | Smoking |
| Metro South | Alcohol | Immunisation |
| Gold Coast | Smoking | Alcohol |
| Sunshine Coast | Immunisation | Cancer |

To demonstrate a different pair without editing the template, pass a one-row configuration:

```r
render_profiles(config = tibble::tibble(
  hhs_name = "Metro North",
  best_buys = list(c("immunisation", "alcohol"))
))
```

The template accepts `hhs_name`, two distinct `best_buys`, and an optional ISO-format `report_date`. The default report date is the render date; it does not change the synthetic observation period. Use `regenerate = TRUE` to rebuild the data or `install_missing = FALSE` to prohibit package installation. Rendering takes place in a disposable copy; only finished reports are copied back. The script checks each PDF for four A4 portrait pages and verifies the expected section on each page before publishing it locally.

## Formats and interpretation

- **PDF:** Typst writes fixed-height native page grids and explicit page breaks without a LaTeX installation. Page 1 introduces the profile; page 2 covers acute care and PPH; page 3 holds the selected modules; page 4 explains the methods. Figures are rendered at 360 dpi.
- **HTML:** Open an HTML report in a browser. Use the left-hand contents on desktop and hover over chart data for geography, year, estimate and the 95% interval where available. Place the HTML file on another machine without copying sidecar assets. The cancer and immunisation sections include companion trend charts; the PDF displays the companion measures as short summaries to preserve space.
- **Methods:** Queensland is pooled from the four example HHSs and a synthetic remainder. All-cause and PPH benchmark narratives use a Poisson difference variance that accounts for the HHS being part of the state. Equity comparisons and end-to-end changes are descriptive. No actual communities or services should be evaluated using these outputs.

## Files after a full run

```text
qld-health-hhs-profiles/
├── .gitignore
├── README.md
├── _quarto.yml
├── steering.R
├── R/
│   ├── 01_generate_data.R
│   ├── 02_helpers.R
│   └── 03_best_buy_modules.R
├── data/
│   ├── best_buys_alcohol.rds
│   ├── best_buys_cancer.rds
│   ├── best_buys_immunisation.rds
│   ├── best_buys_smoking.rds
│   ├── demographics.rds
│   ├── hosp_causes.rds
│   ├── hospitalisations.rds
│   └── pph.rds
├── report_template.qmd
├── styles/
│   ├── custom.scss
│   └── print_a4.typ
├── reports/
│   ├── HTML/
│   │   ├── gold-coast-health-wellbeing-profile.html
│   │   ├── metro-north-health-wellbeing-profile.html
│   │   ├── metro-south-health-wellbeing-profile.html
│   │   └── sunshine-coast-health-wellbeing-profile.html
│   └── PDF/
│       ├── gold-coast-health-wellbeing-profile.pdf
│       ├── metro-north-health-wellbeing-profile.pdf
│       ├── metro-south-health-wellbeing-profile.pdf
│       └── sunshine-coast-health-wellbeing-profile.pdf
└── tests/
    └── check_project.R
```

After rendering all four HHSs, run the smoke checks from the repository root:

```r
source("qld-health-hhs-profiles/tests/check_project.R", encoding = "UTF-8")
check_profile_project()
```
