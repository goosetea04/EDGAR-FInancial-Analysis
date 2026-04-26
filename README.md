# SEC EDGAR US-GAAP Financial Statement Analysis (2024)

An end-to-end R project that downloads, cleans, visualizes, and models the full-year 2024 financial statements of US public companies using SEC EDGAR bulk data.

---

## Overview

The SEC's Financial Statement Data Sets publish structured XBRL filings in tab-delimited flat files every quarter. This project aggregates all four 2024 quarters, maps each filer to a broad industry sector via SIC code, engineers standard financial ratios, produces eight publication-quality charts, and applies four data science methods: linear regression, k-means clustering, correlation analysis, and IQR-based anomaly detection.

The pipeline is split into four numbered scripts that source each other in order. A legacy single-file version (`script.R`) is kept for reference but is not the canonical entry point.

---

## Repository Structure

```
.
├── 00_setup.R          # Packages, global ggplot2 theme, shared constants
├── 01_data.R           # Load + merge 4 quarters, clean, join, engineer metrics
├── 02_viz.R            # Eight visualizations (sources 01_data.R)
├── 03_modeling.R       # Regression, clustering, correlation, anomaly detection (sources 01_data.R)
├── script.R            # Legacy monolithic script (reference only)
├── edgar_data/         # Raw EDGAR flat files — NOT committed, must be downloaded (see below)
│   ├── 2024q1/
│   ├── 2024q2/
│   ├── 2024q3/
│   └── 2024q4/
└── edgar_output/       # All generated outputs (created automatically at runtime)
```

---

## Prerequisites

**R version:** 4.2 or later is recommended (native pipe `|>` is used throughout).

Install all required packages in one call:

```r
install.packages(c(
  "tidyverse",
  "data.table",
  "scales",
  "ggrepel",
  "factoextra",
  "corrplot",
  "patchwork",
  "gt",
  "janitor",
  "treemapify",
  "broom"
))
```

---

## Data Acquisition

The `edgar_data/` directory is excluded from version control. You must download the raw files manually before running any script.

1. Go to the SEC EDGAR Financial Statement Data Sets page:
   `https://www.sec.gov/dera/data/financial-statements`
2. Download the ZIP archives for all four quarters: `2024q1.zip`, `2024q2.zip`, `2024q3.zip`, `2024q4.zip`.
3. Extract each archive into the corresponding subdirectory so the layout matches:

```
edgar_data/
  2024q1/
    sub.txt
    num.txt
    pre.txt
    tag.txt
    readme.htm
  2024q2/  ...
  2024q3/  ...
  2024q4/  ...
```

Each quarter contains four tab-delimited files:

| File | Contents |
|------|----------|
| `sub.txt` | Filing metadata (company name, CIK, SIC code, form type, period) |
| `num.txt` | Numeric XBRL tag values (the financial figures) |
| `tag.txt` | US-GAAP tag definitions |
| `pre.txt` | Presentation linkbase (statement structure) |

Only `sub.txt` and `num.txt` are read by this project.

---

## Running the Analysis

Scripts are designed to be sourced in order. Each script sources its dependency automatically.

**Option A: Run the full pipeline in sequence**

```r
source("03_modeling.R")   # sources 01_data.R, which sources 00_setup.R
```

Running `03_modeling.R` alone is sufficient to reproduce every output because the dependency chain is:

```
03_modeling.R
  └── 01_data.R
        └── 00_setup.R
```

`02_viz.R` has the same chain and can be run independently or after `03_modeling.R`.

**Option B: Run visualizations and modeling separately**

```r
source("02_viz.R")        # produces p1 through p8 charts
source("03_modeling.R")   # produces regression, clustering, anomaly, and summary table outputs
```

All outputs are written to `edgar_output/`, which is created automatically if it does not exist.

---

## Outputs

| File | Description |
|------|-------------|
| `p1_revenue_by_sector.png` | Boxplot of annual revenue distribution by sector |
| `p2_revenue_vs_netincome.png` | Scatter of revenue vs net income, colored by sector |
| `p3_margin_by_sector.png` | Violin + boxplot of net profit margin by sector |
| `p4_top20_revenue.png` | Bar chart of the 20 largest US public companies by revenue |
| `p5_sector_treemap.png` | Treemap of company count by sector |
| `p6_roe_vs_roa.png` | Scatter of ROE vs ROA with top-30 companies labeled |
| `p7_quarterly_trends.png` | Patchwork panel: median revenue and margin per sector across Q1-Q4 |
| `p8_top_per_sector.png` | Faceted bar chart of top 5 revenue earners in each sector |
| `p_coef_regression.png` | Coefficient plot for the net income linear regression |
| `p_elbow.png` | Elbow curve for k-means cluster selection |
| `p_clusters.png` | Scatter of revenue vs margin with k-means cluster assignments |
| `p_correlation_matrix.png` | Upper-triangle correlation matrix of eight financial metrics |
| `anomalies.csv` | Companies flagged as outliers on two or more financial metrics |
| `sector_summary_table.html` | Formatted gt table of median metrics by sector |

---

## Analysis Pipeline

### 1. Data Engineering (`01_data.R`)

- Loads all four quarters with `data.table::fread` and merges into two master tables (`sub_all`, `num_all`).
- Filters submissions to US-domiciled 10-K and 10-Q filers with a valid SIC code.
- Maps each SIC code to one of 23 broad industry sectors using a range-based lookup table.
- Extracts 13 key US-GAAP tags (revenue, net income, assets, liabilities, equity, EPS, operating income, cash, gross profit, R&D expense, long-term debt) and harmonizes the three common revenue tag variants into a single `Revenues` field.
- Keeps the most recent filing per company per tag; pivots to wide format.
- Derives: `profit_margin`, `debt_to_equity`, `ROE`, `ROA`, `rd_intensity`.
- Applies two filters: `revenue > $100M` and `|profit_margin| < 200%` to exclude shell companies and data entry errors.
- Builds a separate quarterly panel (`quarterly_panel`) retaining one row per company per quarter for time-series plots.

### 2. Visualizations (`02_viz.R`)

Eight `ggplot2` charts are saved as PNG files (150 dpi). Sectors with fewer than five filers are excluded from distribution plots to prevent misleading visuals. The quarterly trend panel (`p7`) uses only sectors present in all four quarters with at least five filers each quarter.

### 3. Modeling (`03_modeling.R`)

**Linear Regression:** Predicts net income from revenue, total assets, and sector fixed effects. Optional predictors (long-term debt, gross profit) are included only if their column coverage exceeds 50%. Significant coefficients (p < 0.05) are plotted with 95% confidence intervals.

**K-Means Clustering:** Companies are clustered on five scaled features: revenue, profit margin, ROA, ROE, and R&D intensity. The optimal k is selected visually from an elbow plot; k = 4 is used. `set.seed(42)` ensures reproducibility. Clusters are labeled: High Revenue Giants, Profitable Mid-Caps, R&D Heavy / Low Margin, and Struggling / Turnaround.

**Correlation Matrix:** Pearson correlations across eight financial metrics are visualized as an upper-triangle color matrix with coefficient annotations.

**Anomaly Detection:** The IQR method (3x fence) flags companies as outliers on profit margin, ROE, and debt-to-equity independently. Companies flagged on two or more metrics receive an anomaly score >= 2 and are written to `anomalies.csv`.

**Sector Summary Table:** A `gt`-formatted HTML table reports median revenue, net margin, ROA, and R&D intensity for each sector with at least five filers.

---

## Key Design Decisions

- **`data.table::fread`** is used for the bulk flat files because `sub.txt` and `num.txt` each contain millions of rows across four quarters.
- Revenue tags are harmonized at the tag level before pivoting so that companies reporting under ASC 606 (`RevenueFromContractWithCustomerExcludingAssessedTax`) and older filers (`SalesRevenueNet`) appear in the same column.
- The quarterly panel is built separately from the annual snapshot to avoid column conflicts from the `quarter` field that `num_all` carries but `sub_filtered` does not.
- Regression predictors are selected dynamically based on actual data coverage, making the script robust to quarters where optional fields are sparsely reported.

---

## Data Source

SEC EDGAR Financial Statement Data Sets  
U.S. Securities and Exchange Commission  
`https://www.sec.gov/dera/data/financial-statements`

The data is in the public domain. No registration or API key is required.
