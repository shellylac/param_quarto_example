# Queensland HHS profiles · Quarto demonstration

One parameterised template produces interactive, standalone HTML and a four-page A4 PDF for each of four HHSs. The numbers are synthetic, the HHS names are real, and the profiles are not Queensland Health publications.

## Run from the Positron R console

From the repository root:

```r
source("steering.R", encoding = "UTF-8")
prepare_profiles()

render_html_profiles()  # reports/HTML
render_pdf_profiles()   # reports/PDF
```

Sourcing the script only defines functions. `prepare_profiles()` loads the R dependencies, installs missing packages from your configured repositories, and generates the fixed-seed data suite if any of its eight files are missing. Call it once before rendering. To rebuild the data explicitly, use `prepare_profiles(regenerate = TRUE)`.

The script requires Quarto CLI 1.8 or later. Run `quarto::quarto_version()` in R to check that R can find it. If R cannot find Positron’s bundled Quarto, set `QUARTO_PATH` to the full path to the executable in your R session or user startup file. No separate Quarto installation is needed. Typst is provided by Quarto; TinyTeX is not needed.

Call just the function for the format you need, or use `render_profiles()` to make both. To make a PDF for one HHS after setup:

```r
metro_north <- dplyr::filter(profile_config(), hhs_name == "Metro North")
render_pdf_profiles(metro_north)
```

| HHS | First module | Second module |
| --- | --- | --- |
| Metro North | Cancer | Smoking |
| Metro South | Alcohol | Immunisation |
| Gold Coast | Smoking | Alcohol |
| Sunshine Coast | Immunisation | Cancer |

To demonstrate a different pair without editing the template, pass a one-row configuration:

```r
render_html_profiles(tibble::tibble(
  hhs_name = "Metro North",
  best_buys = list(c("immunisation", "alcohol"))
))
```

Steering passes only `hhs_name` and `best_buys`. The template validates these values and uses the render date by default. Its optional ISO-format `report_date` parameter is still available when rendering the template directly. Rendering takes place in a disposable copy; only finished reports are copied back.

## Formats and interpretation

- **PDF:** Typst writes fixed-height native page grids and explicit page breaks without a LaTeX installation. Page 1 introduces the profile; page 2 covers acute care and PPH; page 3 holds the selected modules; page 4 explains the methods. Figures are rendered at 360 dpi.
- **HTML:** Open an HTML report in a browser. Use the left-hand contents on desktop and hover over chart data for geography, year, estimate and the 95% interval where available. Place the HTML file on another machine without copying sidecar assets. The cancer and immunisation sections include companion trend charts; the PDF displays the companion measures as short summaries to preserve space.
- **Methods:** Queensland is pooled from the four example HHSs and a synthetic remainder. All-cause and PPH benchmark narratives use a Poisson difference variance that accounts for the HHS being part of the state. Equity comparisons and end-to-end changes are descriptive. No actual communities or services should be evaluated using these outputs.

## Reporting project files after a full run

```text
./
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

Check the configuration without rendering, or run the smoke checks after rendering all four HHSs in both formats. The smoke checks verify that each PDF has four A4 portrait pages with the expected sections.

```r
source("tests/check_project.R", encoding = "UTF-8")
check_profile_config(profile_config())
check_profile_project()
```
