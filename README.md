# NEXORA V2.0 | Statistical Analysis Dashboard

**TPQ3783 · Statistical Inference · UPNM**

NEXORA is an R Shiny application for exploring datasets and interpreting statistical results without writing R code. It combines the original dashboard's summaries, charts, t-tests and regression tools with multivariate inference, data checks and guided analysis.

**Team** — Hakim, Syirah, Dalili, Awatif and Naim.

## Install and run
  
1. Extract the complete project archive. Keep the folders together.
2. Open `NEXORA V2.Rproj` in RStudio. Use a current R installation and a web browser.
3. Run the following command once in the RStudio Console to install the packages for all features.

```r
install.packages(c(
  "shiny", "bslib", "ggplot2", "DT", "readr", "readxl",
  "dplyr", "tidyr", "rlang", "htmltools", "pagedown"
))
```

R supplies the standard packages used by the application, including `stats`, `datasets` and `tools`. PDF summary export uses `pagedown` with Chrome or Chromium installed on the machine running the app.

4. Open `app.R` and click **Run App**. Alternatively, run this command in the project directory.

```r
shiny::runApp(".")
```

## Choose a dataset

The dashboard starts empty. In **Upload & Summary**, upload a CSV or XLSX file with column headers, or select **Iris demo** or **Motor Trend demo**. The app sets a 50 MiB upload request limit. For Excel, put the data on the first sheet. Check the imported column types before analysing.

## Dashboard tools

| Tab | What you can do |
|---|---|
| Dashboard | Check the active row count, variable count, missing cells and preview. |
| Upload & Summary | Inspect column types, missingness, numeric summaries and category frequencies. Export a PDF summary. |
| Data Health Centre | Review duplicates, missing cells, possible identifiers, constant columns and extreme measurements. Preview edits, apply them across tabs, restore the original or download the active CSV. |
| Smart Analysis Advisor | Choose a goal and outcomes. Open a suggested analysis with the chosen columns. |
| Data Visualization | Create a histogram, box plot, scatter plot, bar chart or pie chart and save a PNG. |
| Multivariate Visualisation | Explore grouped scatter plots, ellipses and principal components. Download a PNG or a group summary CSV. |
| Hypothesis Testing | Compare a mean with a target or compare two independent groups using a t-test. |
| Multivariate Inference | Run one-sample or two-sample Hotelling’s T² or one-way MANOVA with univariate follow-ups. Export result tables as CSV. |
| Regression & Correlation | Fit simple linear regression, examine diagnostics and estimate Pearson or Spearman correlation. |
| Help | Match a research question to an analysis and review the workflow. |

## Aquaculture example

Manually upload `03_aquaculture_feed_manova.csv`. The original file contains 150 fish, six columns and 50 fish per feed formula. The diets are Standard_Pellet, Algae_Enriched and Probiotic_Blend. Use the original observations for the following example.

1. **Hypothesis Testing** — Select the one-sample t-test, choose `omega3_mg_g`, enter a reference mean of 12.0 mg/g and use the two-sided alternative at α = 0.05. This compares the overall mean across all fish with the commercial target.
2. **Multivariate Inference → One-way MANOVA** — Group by `feed_formula`. Select `body_weight_g`, `fork_length_cm`, `fillet_protein_pct` and `omega3_mg_g`. Set α = 0.05 and click **Run MANOVA**. Review Pillai’s trace, the other three criteria, group means and Holm-adjusted follow-up ANOVAs. Download the CSV.
3. **Multivariate Visualisation** — Select two measured outcomes and group by `feed_formula`. Choose the ellipse type that answers the question. A data ellipse describes the spread of observations. A confidence ellipse describes uncertainty in a group mean. Export the plot as PNG.

## Interpretation and troubleshooting

- Check independence using the study design. For multivariate tests, review approximate multivariate normality, covariance rank and, for pooled group comparisons, similarity of covariance matrices. The input checks cannot establish these assumptions.
- Use two or more distinct numeric outcomes for multivariate inference. For one-sample Hotelling’s T², supply one target per outcome. For two-sample Hotelling’s T², select two different groups. Review usable and excluded row counts before interpreting results.
- A significant MANOVA does not identify the specific pairs of groups that differ. Follow-up ANOVAs examine individual outcomes.
- Investigate flagged extremes before deleting observations. Filling missing cells can reduce variability. Download the working copy before switching datasets or closing the session. CSV files do not preserve R factor types.
- If a group code is numeric, use **Data Health Centre → Treat codes as categories**. Preview and apply the change, then reselect the variables.
- If results disappear after changing settings or data, run the analysis again. If files cannot be found, reopen the project in the folder containing `app.R`.

## Project files

| Path | Purpose |
|---|---|
| `app.R` | Entry point, navigation, shared data, regression and reporting |
| `modules/upload_summary.R` | Upload, demos and descriptive statistics |
| `modules/health.R`, `modules/advisor.R` | Data review, cleaning and method selection |
| `modules/visualization.R`, `modules/ellipse.R` | Standard and multivariate plots |
| `modules/hypothesis.R` | One-sample and independent two-sample t-tests |
| `modules/multivariate.R`, `modules/manova.R` | Hotelling’s T², MANOVA and follow-ups |
| `modules/mv_ui_guard.R` | Shared input validation and conclusions |
| `www/styles.css` | Interface styling |
| `tests/checks.R` | Calculation and validation checks |
| `analysis/dataset_verification_ttest.R` | Independent dataset verification and one-sample t-test analysis |

## Optional checks

Run in the RStudio Console from the project root. An unsuccessful assertion stops the script. These checks cover calculations and validation. Test the user interface separately in a browser.

```r
for (m in c("health", "advisor", "multivariate", "manova", "mv_ui_guard")) {
  source(file.path("modules", paste0(m, ".R")))
}
source("tests/checks.R")
```
