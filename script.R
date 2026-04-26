# =============================================================================
# SEC EDGAR US-GAAP Financial Statement Analysis — 2024 Full Year
# Portfolio Project | Data Science & Visualization in R

# SETUP (install packages)
library(tidyverse)
library(data.table)
library(scales)
library(ggrepel)
library(factoextra)
library(corrplot)
library(patchwork)
library(gt)
library(janitor)

theme_set(theme_minimal(base_size = 13) +
            theme(plot.title    = element_text(face = "bold", size = 15),
                  plot.subtitle = element_text(color = "grey40"),
                  plot.caption  = element_text(color = "grey50", size = 9),
                  panel.grid.minor = element_blank()))

# SECTION 1: DATA ENGINEERING — Load & Merge All 4 Quarters

EDGAR_BASE <- "./edgar_data"
OUTPUT_DIR <- "./edgar_output"
dir.create(OUTPUT_DIR, showWarnings = FALSE)

quarters <- c("2024q1", "2024q2", "2024q3", "2024q4")

# --- Load all quarters with a quarter label ---
load_edgar_quarter <- function(quarter) {
  path <- file.path(EDGAR_BASE, quarter)
  
  sub <- fread(file.path(path, "sub.txt"), quote = "", sep = "\t", fill = Inf) |>
    clean_names() |>
    mutate(quarter = quarter)
  
  num <- fread(file.path(path, "num.txt"), quote = "", sep = "\t", fill = Inf) |>
    clean_names() |>
    mutate(quarter = quarter)
  
  list(sub = sub, num = num)
}

all_data <- map(quarters, load_edgar_quarter)

sub_all <- map_dfr(all_data, "sub")
num_all <- map_dfr(all_data, "num")

cat("Submissions loaded:", nrow(sub_all), "\n")
cat("Data points loaded:", nrow(num_all), "\n")

# --- Focus on 10-K and 10-Q annual/quarterly filers ---
sub_filtered <- sub_all |>
  filter(form %in% c("10-K", "10-Q"),
         !is.na(sic),
         countryba == "US") |>
  select(adsh, cik, name, sic, stprba, period, form, quarter) |>
  # Remove duplicates (same filing appearing in multiple quarters)
  distinct(adsh, .keep_all = TRUE)

# --- SIC sector mapping ---
sic_sectors <- tibble(
  sic_range_low  = c(100,  1000, 1500, 2000, 2700, 2800, 3000, 3200,
                     3500, 3670, 3800, 4000, 4800, 5000, 5200, 5900,
                     6000, 6500, 7000, 7200, 7370, 7800, 8000),
  sic_range_high = c(999,  1499, 1999, 2699, 2799, 2999, 3199, 3499,
                     3669, 3799, 3999, 4799, 4999, 5199, 5999, 5999,
                     6499, 6999, 7199, 7369, 7799, 7999, 8999),
  sector = c("Agriculture","Mining","Construction","Food & Apparel",
             "Printing","Chemicals","Rubber & Plastics","Stone & Glass",
             "Industrial Machinery","Electronics","Other Manufacturing",
             "Transportation","Communications & Utilities",
             "Wholesale Trade","Retail Trade","Retail Trade",
             "Finance & Insurance","Real Estate","Hotels & Services",
             "Business Services","Technology","Entertainment","Health Services")
)

assign_sector <- function(sic_code) {
  sic_num <- as.integer(sic_code)
  for (i in seq_len(nrow(sic_sectors))) {
    if (!is.na(sic_num) &&
        sic_num >= sic_sectors$sic_range_low[i] &&
        sic_num <= sic_sectors$sic_range_high[i]) {
      return(sic_sectors$sector[i])
    }
  }
  return("Other")
}

sub_filtered <- sub_filtered |>
  mutate(sic = as.integer(sic),
         sector = map_chr(sic, assign_sector))

# SECTION 2: EXTRACT KEY FINANCIAL METRICS

# Key US-GAAP tags we care about
KEY_TAGS <- c(
  "Revenues",
  "RevenueFromContractWithCustomerExcludingAssessedTax",
  "SalesRevenueNet",
  "NetIncomeLoss",
  "Assets",
  "Liabilities",
  "StockholdersEquity",
  "EarningsPerShareBasic",
  "OperatingIncomeLoss",
  "CashAndCashEquivalentsAtCarryingValue",
  "GrossProfit",
  "ResearchAndDevelopmentExpense",
  "LongTermDebt"
)

# Filter to key tags, annual period (4 for annual, or use period)
financials_raw <- num_all |>
  filter(tag %in% KEY_TAGS,
         uom == "USD",
         qtrs %in% c(0, 4)) |>  # 0 = balance sheet (instant), 4 = annual
  inner_join(sub_filtered |> select(adsh, cik, name, sic, sector, period, form),
             by = "adsh") |>
  # Keep most recent filing per company per tag
  arrange(desc(period)) |>
  distinct(cik, tag, .keep_all = TRUE)

financials_wide <- financials_raw |>
  # Harmonize revenue tags
  mutate(tag = case_when(
    tag %in% c("RevenueFromContractWithCustomerExcludingAssessedTax",
               "SalesRevenueNet") ~ "Revenues",
    TRUE ~ tag
  )) |>
  group_by(cik, name, sector, period, tag) |>
  summarise(value = first(value), .groups = "drop") |>
  pivot_wider(names_from = tag, values_from = value) |>
  clean_names()

financials <- financials_wide |>
  mutate(
    revenue_b        = revenues / 1e9,
    net_income_b     = net_income_loss / 1e9,
    assets_b         = assets / 1e9,
    profit_margin    = net_income_loss / revenues,
    debt_to_equity   = long_term_debt / stockholders_equity,
    roe              = net_income_loss / stockholders_equity,
    roa              = net_income_loss / assets,
    rd_intensity     = research_and_development_expense / revenues
  ) |>
  filter(revenue_b > 0.1,       # remove micro/shell companies
         abs(profit_margin) < 2) # remove extreme outliers

cat("Companies in final dataset:", nrow(financials), "\n")

# SECTION 3: VISUALIZATIONS

p1 <- financials |>
  filter(!is.na(sector), revenue_b < 100) |>
  group_by(sector) |>
  filter(n() >= 5) |>
  ungroup() |>
  mutate(sector = fct_reorder(sector, revenue_b, median)) |>
  ggplot(aes(x = sector, y = revenue_b, fill = sector)) +
  geom_boxplot(outlier.alpha = 0.3, show.legend = FALSE) +
  coord_flip() +
  scale_y_continuous(labels = label_dollar(suffix = "B")) +
  labs(
    title    = "Revenue Distribution by Sector",
    subtitle = "US public companies filing with SEC in 2024",
    x        = NULL,
    y        = "Annual Revenue (USD Billions)",
    caption  = "Source: SEC EDGAR US-GAAP Financial Statement Data, 2024"
  )

# ---- 3B: Profitability Scatter — Revenue vs Net Income ----------------------
p2 <- financials |>
  filter(!is.na(net_income_b), revenue_b < 200, abs(net_income_b) < 50) |>
  ggplot(aes(x = revenue_b, y = net_income_b, color = sector)) +
  geom_point(alpha = 0.5, size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red", linewidth = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black", linewidth = 0.8,
              linetype = "dotted") +
  scale_x_continuous(labels = label_dollar(suffix = "B")) +
  scale_y_continuous(labels = label_dollar(suffix = "B")) +
  labs(
    title    = "Revenue vs Net Income",
    subtitle = "Each point = one US public company (2024)",
    x        = "Annual Revenue ($B)",
    y        = "Net Income ($B)",
    color    = "Sector",
    caption  = "Source: SEC EDGAR 2024"
  ) +
  theme(legend.position = "right")

# ---- 3C: Profit Margin Distribution by Sector (Violin) ---------------------
p3 <- financials |>
  filter(!is.na(profit_margin)) |>
  group_by(sector) |>
  filter(n() >= 5) |>
  ungroup() |>
  mutate(sector = fct_reorder(sector, profit_margin, median)) |>
  ggplot(aes(x = sector, y = profit_margin, fill = sector)) +
  geom_violin(show.legend = FALSE, alpha = 0.7) +
  geom_boxplot(width = 0.15, fill = "white", outlier.shape = NA, show.legend = FALSE) +
  coord_flip() +
  scale_y_continuous(labels = label_percent(), limits = c(-0.5, 0.8)) +
  labs(
    title    = "Profit Margin Distribution by Sector",
    subtitle = "Net Income / Revenue — 2024 US public companies",
    x        = NULL,
    y        = "Net Profit Margin",
    caption  = "Source: SEC EDGAR 2024"
  )

# ---- 3D: Top 20 Companies by Revenue (Bar Chart) ----------------------------
p4 <- financials |>
  filter(!is.na(revenue_b)) |>
  slice_max(revenue_b, n = 20) |>
  mutate(name_short = str_trunc(name, 25),
         name_short = fct_reorder(name_short, revenue_b)) |>
  ggplot(aes(x = name_short, y = revenue_b, fill = sector)) +
  geom_col(show.legend = TRUE) +
  coord_flip() +
  scale_y_continuous(labels = label_dollar(suffix = "B")) +
  labs(
    title   = "Top 20 US Public Companies by Revenue",
    x       = NULL, y = "Annual Revenue ($B)", fill = "Sector",
    caption = "Source: SEC EDGAR 2024"
  )

# ---- 3E: Sector Count Treemap (using ggplot2 + treemapify) -----------------
# install.packages("treemapify")
library(treemapify)

sector_counts <- financials |>
  count(sector) |>
  filter(!is.na(sector), n >= 5)

p5 <- ggplot(sector_counts, aes(area = n, fill = sector,
                                label = paste0(sector, "\n(", n, ")"))) +
  geom_treemap(show.legend = FALSE) +
  geom_treemap_text(color = "white", fontface = "bold", reflow = TRUE) +
  labs(
    title   = "Number of US Public Companies by Sector",
    caption = "Source: SEC EDGAR 2024"
  )

# ---- 3F: ROE vs ROA Scatter with Labels for Top Companies -------------------
top_companies <- financials |>
  slice_max(revenue_b, n = 30)

p6 <- financials |>
  filter(!is.na(roe), !is.na(roa),
         abs(roe) < 2, abs(roa) < 0.5) |>
  ggplot(aes(x = roa, y = roe)) +
  geom_point(aes(color = sector), alpha = 0.4, size = 2) +
  geom_point(data = top_companies |> filter(!is.na(roe), !is.na(roa)),
             color = "black", size = 3) +
  geom_label_repel(data = top_companies |> filter(!is.na(roe), !is.na(roa)),
                   aes(label = str_trunc(name, 15)),
                   size = 2.5, max.overlaps = 15) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_x_continuous(labels = label_percent()) +
  scale_y_continuous(labels = label_percent()) +
  labs(
    title    = "Return on Equity vs Return on Assets",
    subtitle = "Labeled: Top 30 companies by revenue",
    x = "ROA (Net Income / Assets)",
    y = "ROE (Net Income / Equity)",
    color = "Sector",
    caption = "Source: SEC EDGAR 2024"
  )



# ---- Save all plots ---------------------------------------------------------
ggsave(file.path(OUTPUT_DIR, "p1_revenue_by_sector.png"),    p1, width=10, height=7, dpi=150)
ggsave(file.path(OUTPUT_DIR, "p2_revenue_vs_netincome.png"), p2, width=10, height=7, dpi=150)
ggsave(file.path(OUTPUT_DIR, "p3_margin_by_sector.png"),     p3, width=10, height=7, dpi=150)
ggsave(file.path(OUTPUT_DIR, "p4_top20_revenue.png"),        p4, width=10, height=7, dpi=150)
ggsave(file.path(OUTPUT_DIR, "p5_sector_treemap.png"),       p5, width=10, height=7, dpi=150)
ggsave(file.path(OUTPUT_DIR, "p6_roe_vs_roa.png"),           p6, width=11, height=7, dpi=150)

# SECTION 4: DATA SCIENCE

# ---- 4A: Linear Regression — Predict Net Income from Revenue & Assets -------

# Diagnose which columns have data before committing to them
cat("=== Column completeness check ===\n")
financials |>
  select(net_income_loss, revenues, assets, long_term_debt,
         gross_profit, operating_income_loss) |>
  summarise(across(everything(), ~ sum(!is.na(.)))) |>
  print()

# Use only the reliably populated columns — revenues, assets, net_income_loss
reg_data <- financials |>
  select(net_income_loss, revenues, assets, sector) |>
  filter(!is.na(net_income_loss), !is.na(revenues), !is.na(assets)) |>
  filter(revenues > 0, assets > 0) |>
  mutate(sector = factor(sector))

cat("Rows available for regression:", nrow(reg_data), "\n")

# Add optional columns only if they have enough data (>50% coverage)
optional_cols <- c("long_term_debt", "gross_profit")
for (col in optional_cols) {
  coverage <- mean(!is.na(financials[[col]]))
  cat(col, "coverage:", round(coverage * 100, 1), "%\n")
  if (coverage > 0.5) {
    reg_data[[col]] <- financials[[col]][match(rownames(reg_data),
                                               rownames(financials))]
  }
}

# Build formula dynamically from available columns
extra_cols <- intersect(optional_cols, names(reg_data))
formula_str <- paste("net_income_loss ~ revenues + assets",
                     if (length(extra_cols) > 0) paste("+", paste(extra_cols, collapse = " + ")) else "",
                     if (nlevels(reg_data$sector) >= 2) "+ sector" else "")
cat("Model formula:", formula_str, "\n")

model <- lm(as.formula(formula_str), data = reg_data)

summary(model)

# Extract tidy results
model_results <- broom::tidy(model, conf.int = TRUE) |>
  filter(p.value < 0.05) |>
  arrange(p.value)

print(model_results)

# Coefficient plot
p_coef <- model_results |>
  filter(!str_detect(term, "^sector"), term != "(Intercept)") |>
  mutate(term = case_when(
    term == "revenues"          ~ "Revenue",
    term == "assets"            ~ "Total Assets",
    term == "long_term_debt"    ~ "Long-Term Debt",
    term == "gross_profit"      ~ "Gross Profit",
    term == "operating_income_loss" ~ "Operating Income",
    TRUE ~ term
  )) |>
  ggplot(aes(x = estimate, y = reorder(term, estimate))) +
  geom_col(fill = "steelblue") +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.2) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_x_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  labs(
    title    = "Regression: Predictors of Net Income",
    subtitle = "Statistically significant coefficients (p < 0.05)",
    x        = "Coefficient (USD)",
    y        = NULL,
    caption  = "Source: SEC EDGAR 2024 | Linear Regression"
  )

ggsave(file.path(OUTPUT_DIR, "p7_regression_coefficients.png"), p_coef, width=9, height=5, dpi=150)

# ---- 4B: K-Means Clustering — Cluster Companies by Financial Profile --------
cluster_data <- financials |>
  select(cik, name, sector,
         revenue_b, net_income_b, profit_margin, roa, roe, rd_intensity) |>
  drop_na() |>
  filter(revenue_b > 0)

# Scale the features
cluster_features <- cluster_data |>
  select(revenue_b, profit_margin, roa, roe, rd_intensity) |>
  mutate(across(everything(), ~ ifelse(is.infinite(.), NA, .))) |>
  drop_na() |>
  scale()

# Elbow method to find optimal k
set.seed(42)
wss <- map_dbl(1:10, ~ kmeans(cluster_features, centers = ., nstart = 25)$tot.withinss)

elbow_df <- tibble(k = 1:10, wss = wss)
p_elbow <- ggplot(elbow_df, aes(k, wss)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(size = 3, color = "steelblue") +
  scale_x_continuous(breaks = 1:10) +
  labs(title = "Elbow Method — Optimal Number of Clusters",
       x = "Number of Clusters (k)", y = "Total Within-Cluster SS")

ggsave(file.path(OUTPUT_DIR, "p8_elbow.png"), p_elbow, width=7, height=5, dpi=150)

# Fit k=4 clusters
km <- kmeans(cluster_features, centers = 4, nstart = 25)

cluster_results <- cluster_data[complete.cases(
  cluster_data[c("revenue_b","profit_margin","roa","roe","rd_intensity")]
), ] |>
  mutate(cluster = factor(km$cluster))

# Cluster profile summary
cluster_summary <- cluster_results |>
  group_by(cluster) |>
  summarise(
    n_companies     = n(),
    median_revenue  = median(revenue_b),
    median_margin   = median(profit_margin),
    median_roa      = median(roa),
    median_roe      = median(roe),
    median_rd       = median(rd_intensity, na.rm = TRUE),
    top_sector      = names(sort(table(sector), decreasing = TRUE))[1]
  )

print(cluster_summary)

cluster_labels <- c(
  "1" = "High Revenue Giants",
  "2" = "Profitable Mid-Caps",
  "3" = "R&D Heavy / Low Margin",
  "4" = "Struggling / Turnaround"
)

cluster_results <- cluster_results |>
  mutate(cluster_label = cluster_labels[as.character(cluster)])

# Cluster plot — Revenue vs Profit Margin
p_cluster <- cluster_results |>
  filter(revenue_b < 100, abs(profit_margin) < 0.8) |>
  ggplot(aes(x = revenue_b, y = profit_margin,
             color = cluster_label, shape = cluster_label)) +
  geom_point(alpha = 0.5, size = 2.5) +
  scale_x_continuous(labels = label_dollar(suffix = "B")) +
  scale_y_continuous(labels = label_percent()) +
  labs(
    title    = "K-Means Clustering of US Public Companies (k=4)",
    subtitle = "Clustered on Revenue, Margins, ROA, ROE, R&D Intensity",
    x        = "Annual Revenue ($B)",
    y        = "Net Profit Margin",
    color    = "Cluster",
    shape    = "Cluster",
    caption  = "Source: SEC EDGAR 2024"
  )

ggsave(file.path(OUTPUT_DIR, "p9_clusters.png"), p_cluster, width=10, height=7, dpi=150)

# ---- 4C: Correlation Matrix of Financial Metrics ----------------------------
cor_data <- financials |>
  select(revenue_b, net_income_b, profit_margin, roa, roe,
         assets_b, debt_to_equity, rd_intensity) |>
  drop_na() |>
  filter(if_all(everything(), ~ !is.infinite(.)))

cor_matrix <- cor(cor_data)

png(file.path(OUTPUT_DIR, "p10_correlation_matrix.png"), width=800, height=700)
corrplot(cor_matrix,
         method  = "color",
         type    = "upper",
         addCoef.col = "black",
         tl.col  = "black",
         tl.srt  = 45,
         number.cex = 0.8,
         title   = "Correlation Matrix of Financial Metrics (SEC EDGAR 2024)",
         mar = c(0,0,2,0))
dev.off()

# ---- 4D: Anomaly Detection — Flag Financial Outliers -----------------------
# Use IQR method to find unusual companies
flag_outliers <- function(x, k = 3) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR_val <- Q3 - Q1
  x < (Q1 - k * IQR_val) | x > (Q3 + k * IQR_val)
}

anomalies <- financials |>
  mutate(
    flag_margin  = flag_outliers(profit_margin),
    flag_roe     = flag_outliers(roe),
    flag_debt_eq = flag_outliers(debt_to_equity),
    anomaly_score = rowSums(across(starts_with("flag_")), na.rm = TRUE)
  ) |>
  filter(anomaly_score >= 2) |>
  select(name, sector, revenue_b, profit_margin, roe, debt_to_equity,
         anomaly_score) |>
  arrange(desc(anomaly_score))

cat("\n=== Top Anomalous Companies ===\n")
print(head(anomalies, 15))

write_csv(anomalies, file.path(OUTPUT_DIR, "anomalies.csv"))

# SECTION 5: SUMMARY TABLE (gt)

sector_table <- financials |>
  group_by(sector) |>
  summarise(
    companies       = n(),
    med_revenue_b   = median(revenue_b, na.rm = TRUE),
    med_margin      = median(profit_margin, na.rm = TRUE),
    med_roa         = median(roa, na.rm = TRUE),
    med_rd_pct      = median(rd_intensity, na.rm = TRUE),
    .groups         = "drop"
  ) |>
  filter(!is.na(sector), companies >= 5) |>
  arrange(desc(med_revenue_b))

gt_table <- sector_table |>
  gt() |>
  tab_header(
    title    = md("**SEC EDGAR 2024 — Sector Financial Summary**"),
    subtitle = "Median values across all US public companies"
  ) |>
  cols_label(
    sector        = "Sector",
    companies     = "# Companies",
    med_revenue_b = "Median Revenue ($B)",
    med_margin    = "Net Margin",
    med_roa       = "ROA",
    med_rd_pct    = "R&D % Revenue"
  ) |>
  fmt_currency(columns = med_revenue_b, decimals = 2) |>
  fmt_percent(columns = c(med_margin, med_roa, med_rd_pct), decimals = 1) |>
  data_color(columns = med_margin,
             palette = c("red", "white", "forestgreen")) |>
  data_color(columns = med_roa,
             palette = c("red", "white", "steelblue")) |>
  tab_source_note("Source: SEC EDGAR US-GAAP Financial Statement Data, 2024") |>
  opt_row_striping()

gtsave(gt_table, file.path(OUTPUT_DIR, "sector_summary_table.html"))

cat("\n=== Analysis Complete! ===\n")
cat("Outputs saved to:", OUTPUT_DIR, "\n")