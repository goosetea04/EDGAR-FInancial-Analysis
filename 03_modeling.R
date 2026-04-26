# FILE: 03_modeling.R
# PURPOSE: Section 4 data science — linear regression, k-means clustering,
#          correlation matrix, anomaly detection, and gt summary table
# DEPENDS: 01_data.R

source("01_data.R")

# ---- 4A: Linear Regression — Predict Net Income 

cat("=== Column completeness check ===\n")
financials |>
  select(net_income_loss, revenues, assets, long_term_debt,
         gross_profit, operating_income_loss) |>
  summarise(across(everything(), ~ sum(!is.na(.)))) |>
  print()

reg_data <- financials |>
  select(net_income_loss, revenues, assets, sector) |>
  filter(!is.na(net_income_loss), !is.na(revenues), !is.na(assets),
         revenues > 0, assets > 0) |>
  mutate(sector = factor(sector))

cat("Rows available for regression:", nrow(reg_data), "\n")

# Optionally include columns with >50 % coverage
optional_cols <- c("long_term_debt", "gross_profit")
for (col in optional_cols) {
  coverage <- mean(!is.na(financials[[col]]))
  cat(col, "coverage:", round(coverage * 100, 1), "%\n")
  if (coverage > 0.5) {
    reg_data[[col]] <- financials[[col]][match(rownames(reg_data),
                                               rownames(financials))]
  }
}

extra_cols  <- intersect(optional_cols, names(reg_data))
formula_str <- paste(
  "net_income_loss ~ revenues + assets",
  if (length(extra_cols) > 0) paste("+", paste(extra_cols, collapse = " + ")) else "",
  if (nlevels(reg_data$sector) >= 2) "+ sector" else ""
)
cat("Model formula:", formula_str, "\n")

model <- lm(as.formula(formula_str), data = reg_data)
summary(model)

model_results <- broom::tidy(model, conf.int = TRUE) |>
  filter(p.value < 0.05) |>
  arrange(p.value)

print(model_results)

p_coef <- model_results |>
  filter(!str_detect(term, "^sector"), term != "(Intercept)") |>
  mutate(term = case_when(
    term == "revenues"              ~ "Revenue",
    term == "assets"                ~ "Total Assets",
    term == "long_term_debt"        ~ "Long-Term Debt",
    term == "gross_profit"          ~ "Gross Profit",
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

ggsave(file.path(OUTPUT_DIR, "p_coef_regression.png"),
       p_coef, width = 9, height = 5, dpi = 150)

# ---- 4B: K-Means Clustering -------------------------------------------------
cluster_data <- financials |>
  select(cik, name, sector,
         revenue_b, net_income_b, profit_margin, roa, roe, rd_intensity) |>
  drop_na() |>
  filter(revenue_b > 0)

cluster_features <- cluster_data |>
  select(revenue_b, profit_margin, roa, roe, rd_intensity) |>
  mutate(across(everything(), ~ ifelse(is.infinite(.), NA, .))) |>
  drop_na() |>
  scale()

# Elbow method
set.seed(42)
wss <- map_dbl(1:10, ~ kmeans(cluster_features, centers = ., nstart = 25)$tot.withinss)

p_elbow <- tibble(k = 1:10, wss = wss) |>
  ggplot(aes(k, wss)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(size = 3, color = "steelblue") +
  scale_x_continuous(breaks = 1:10) +
  labs(
    title = "Elbow Method — Optimal Number of Clusters",
    x     = "Number of Clusters (k)",
    y     = "Total Within-Cluster SS"
  )

ggsave(file.path(OUTPUT_DIR, "p_elbow.png"), p_elbow, width = 7, height = 5, dpi = 150)

# Fit k = 4
km <- kmeans(cluster_features, centers = 4, nstart = 25)

complete_rows <- complete.cases(
  cluster_data[c("revenue_b", "profit_margin", "roa", "roe", "rd_intensity")]
)

cluster_labels <- c(
  "1" = "High Revenue Giants",
  "2" = "Profitable Mid-Caps",
  "3" = "R&D Heavy / Low Margin",
  "4" = "Struggling / Turnaround"
)

cluster_results <- cluster_data[complete_rows, ] |>
  mutate(
    cluster       = factor(km$cluster),
    cluster_label = cluster_labels[as.character(cluster)]
  )

cluster_summary <- cluster_results |>
  group_by(cluster, cluster_label) |>
  summarise(
    n_companies    = n(),
    median_revenue = median(revenue_b),
    median_margin  = median(profit_margin),
    median_roa     = median(roa),
    median_roe     = median(roe),
    median_rd      = median(rd_intensity, na.rm = TRUE),
    top_sector     = names(sort(table(sector), decreasing = TRUE))[1],
    .groups        = "drop"
  )

cat("\n=== Cluster Summary ===\n")
print(cluster_summary)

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

ggsave(file.path(OUTPUT_DIR, "p_clusters.png"),
       p_cluster, width = 10, height = 7, dpi = 150)

# ---- 4C: Correlation Matrix 
cor_data <- financials |>
  select(revenue_b, net_income_b, profit_margin, roa, roe,
         assets_b, debt_to_equity, rd_intensity) |>
  drop_na() |>
  filter(if_all(everything(), ~ !is.infinite(.)))

cor_matrix <- cor(cor_data)

png(file.path(OUTPUT_DIR, "p_correlation_matrix.png"), width = 800, height = 700)
corrplot(
  cor_matrix,
  method      = "color",
  type        = "upper",
  addCoef.col = "black",
  tl.col      = "black",
  tl.srt      = 45,
  number.cex  = 0.8,
  title       = "Correlation Matrix of Financial Metrics (SEC EDGAR 2024)",
  mar         = c(0, 0, 2, 0)
)
dev.off()

# ---- 4D: Anomaly Detection — Flag Financial Outliers -----------------------
flag_outliers <- function(x, k = 3) {
  Q1      <- quantile(x, 0.25, na.rm = TRUE)
  Q3      <- quantile(x, 0.75, na.rm = TRUE)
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

# ---- Section 5: Summary Table (gt)
sector_table <- financials |>
  group_by(sector) |>
  summarise(
    companies     = n(),
    med_revenue_b = median(revenue_b,     na.rm = TRUE),
    med_margin    = median(profit_margin, na.rm = TRUE),
    med_roa       = median(roa,           na.rm = TRUE),
    med_rd_pct    = median(rd_intensity,  na.rm = TRUE),
    .groups       = "drop"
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

cat("\n=== 03_modeling.R complete! ===\n")
cat("Outputs saved to:", OUTPUT_DIR, "\n")
