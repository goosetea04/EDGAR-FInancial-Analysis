# FILE: 02_viz.R
# PURPOSE: All Section 3 visualisations — existing plots p1–p6, plus
#          p7_quarterly_trends  (time series across quarters)
#          p8_top_per_sector    (top companies per sector)
# DEPENDS: 01_data.R

source("01_data.R")

# ---- p1: Revenue Distribution by Sector (Boxplot) ---------------------------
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

# ---- p2: Revenue vs Net Income (Scatter) ------------------------------------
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

# ---- p3: Profit Margin Distribution by Sector (Violin) ----------------------
p3 <- financials |>
  filter(!is.na(profit_margin)) |>
  group_by(sector) |>
  filter(n() >= 5) |>
  ungroup() |>
  mutate(sector = fct_reorder(sector, profit_margin, median)) |>
  ggplot(aes(x = sector, y = profit_margin, fill = sector)) +
  geom_violin(show.legend = FALSE, alpha = 0.7) +
  geom_boxplot(width = 0.15, fill = "white", outlier.shape = NA,
               show.legend = FALSE) +
  coord_flip() +
  scale_y_continuous(labels = label_percent(), limits = c(-0.5, 0.8)) +
  labs(
    title    = "Profit Margin Distribution by Sector",
    subtitle = "Net Income / Revenue — 2024 US public companies",
    x        = NULL,
    y        = "Net Profit Margin",
    caption  = "Source: SEC EDGAR 2024"
  )

# ---- p4: Top 20 Companies by Revenue (Bar Chart) ----------------------------
p4 <- financials |>
  filter(!is.na(revenue_b)) |>
  slice_max(revenue_b, n = 20) |>
  mutate(
    name_short = str_trunc(name, 25),
    name_short = fct_reorder(name_short, revenue_b)
  ) |>
  ggplot(aes(x = name_short, y = revenue_b, fill = sector)) +
  geom_col(show.legend = TRUE) +
  coord_flip() +
  scale_y_continuous(labels = label_dollar(suffix = "B")) +
  labs(
    title   = "Top 20 US Public Companies by Revenue",
    x       = NULL,
    y       = "Annual Revenue ($B)",
    fill    = "Sector",
    caption = "Source: SEC EDGAR 2024"
  )

# ---- p5: Sector Count Treemap -----------------------------------------------
sector_counts <- financials |>
  count(sector) |>
  filter(!is.na(sector), n >= 5)

p5 <- ggplot(
  sector_counts,
  aes(area = n, fill = sector, label = paste0(sector, "\n(", n, ")"))
) +
  geom_treemap(show.legend = FALSE) +
  geom_treemap_text(color = "white", fontface = "bold", reflow = TRUE) +
  labs(
    title   = "Number of US Public Companies by Sector",
    caption = "Source: SEC EDGAR 2024"
  )

# ---- p6: ROE vs ROA with Labels for Top Companies ---------------------------
top_companies <- financials |>
  slice_max(revenue_b, n = 30)

p6 <- financials |>
  filter(!is.na(roe), !is.na(roa), abs(roe) < 2, abs(roa) < 0.5) |>
  ggplot(aes(x = roa, y = roe)) +
  geom_point(aes(color = sector), alpha = 0.4, size = 2) +
  geom_point(
    data  = top_companies |> filter(!is.na(roe), !is.na(roa)),
    color = "black", size = 3
  ) +
  geom_label_repel(
    data = top_companies |> filter(!is.na(roe), !is.na(roa)),
    aes(label = str_trunc(name, 15)),
    size = 2.5, max.overlaps = 15
  ) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_x_continuous(labels = label_percent()) +
  scale_y_continuous(labels = label_percent()) +
  labs(
    title    = "Return on Equity vs Return on Assets",
    subtitle = "Labeled: Top 30 companies by revenue",
    x        = "ROA (Net Income / Assets)",
    y        = "ROE (Net Income / Equity)",
    color    = "Sector",
    caption  = "Source: SEC EDGAR 2024"
  )

# =============================================================================
# NEW — p7: Time Series / Trends Across Quarters
#
# Shows how median Revenue and median Net Profit Margin evolved quarter by
# quarter for each sector with enough filers in every quarter.
# =============================================================================

# Sectors present in all 4 quarters with at least 5 companies each
stable_sectors <- quarterly_panel |>
  filter(!is.na(sector), !is.na(revenue_b)) |>
  group_by(sector, quarter_label) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(sector) |>
  filter(n() == 4, all(n >= 5)) |>   # must appear in every quarter
  pull(sector) |>
  unique()

quarterly_summary <- quarterly_panel |>
  filter(sector %in% stable_sectors, !is.na(profit_margin)) |>
  group_by(sector, quarter_label) |>
  summarise(
    median_revenue_b = median(revenue_b,     na.rm = TRUE),
    median_margin    = median(profit_margin, na.rm = TRUE),
    n_companies      = n(),
    .groups          = "drop"
  )

# 7A — Median Revenue trend per sector
p7a <- quarterly_summary |>
  ggplot(aes(x = quarter_label, y = median_revenue_b,
             color = sector, group = sector)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  scale_y_continuous(labels = label_dollar(suffix = "B")) +
  scale_x_discrete(labels = c("Q1", "Q2", "Q3", "Q4")) +
  labs(
    title    = "Median Revenue by Sector — Quarterly Trend (2024)",
    subtitle = "Sectors with ≥5 filers in every quarter",
    x        = "Quarter",
    y        = "Median Revenue ($B)",
    color    = "Sector",
    caption  = "Source: SEC EDGAR 2024"
  ) +
  theme(legend.position = "right")

# 7B — Median Profit Margin trend per sector
p7b <- quarterly_summary |>
  ggplot(aes(x = quarter_label, y = median_margin,
             color = sector, group = sector)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  scale_y_continuous(labels = label_percent()) +
  scale_x_discrete(labels = c("Q1", "Q2", "Q3", "Q4")) +
  labs(
    title    = "Median Net Profit Margin by Sector — Quarterly Trend (2024)",
    subtitle = "Sectors with ≥5 filers in every quarter",
    x        = "Quarter",
    y        = "Median Net Profit Margin",
    color    = "Sector",
    caption  = "Source: SEC EDGAR 2024"
  ) +
  theme(legend.position = "right")

# Combined patchwork panel
p7 <- p7a / p7b +
  plot_annotation(
    title   = "Quarterly Trends Across Sectors — 2024",
    caption = "Source: SEC EDGAR US-GAAP Financial Statement Data, 2024"
  )

# =============================================================================
# NEW — p8: Top 5 Companies by Revenue per Sector (Faceted Bar Chart)
#
# Shows the top 5 revenue earners within each sector so viewers can quickly
# spot the dominant players in their sector of interest.
# =============================================================================

# Sectors with at least 5 companies
sectors_with_enough <- financials |>
  count(sector) |>
  filter(n >= 5) |>
  pull(sector)

top5_per_sector <- financials |>
  filter(sector %in% sectors_with_enough, !is.na(revenue_b)) |>
  group_by(sector) |>
  slice_max(revenue_b, n = 5, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    name_short = str_trunc(name, 22),
    # Embed sector in label so bars sort independently within each facet
    name_key   = factor(paste(sector, name_short, sep = "___"),
                        levels = paste(sector, name_short, sep = "___")[
                          order(sector, revenue_b)
                        ])
  )

p8 <- top5_per_sector |>
  ggplot(aes(x = name_key, y = revenue_b, fill = sector)) +
  geom_col(show.legend = FALSE) +
  scale_x_discrete(labels = ~ sub("^.*___", "", .)) +
  scale_y_continuous(labels = label_dollar(suffix = "B")) +
  facet_wrap(~sector, scales = "free", ncol = 4) +
  coord_flip() +
  labs(
    title    = "Top 5 Companies by Revenue — Per Sector",
    subtitle = "2024 US public companies; sectors with ≥5 filers shown",
    x        = NULL,
    y        = "Annual Revenue ($B)",
    caption  = "Source: SEC EDGAR 2024"
  ) +
  theme(
    strip.text       = element_text(face = "bold", size = 9),
    axis.text.y      = element_text(size = 7),
    panel.spacing    = unit(0.8, "lines")
  )

# ---- Save all plots ---------------------------------------------------------
plots <- list(
  p1_revenue_by_sector      = p1,
  p2_revenue_vs_netincome   = p2,
  p3_margin_by_sector       = p3,
  p4_top20_revenue          = p4,
  p5_sector_treemap         = p5,
  p6_roe_vs_roa             = p6,
  p7_quarterly_trends       = p7,
  p8_top_per_sector         = p8
)

# Standard dimensions; p7 and p8 get extra height
plot_dims <- list(
  p7_quarterly_trends  = c(w = 11, h = 12),
  p8_top_per_sector    = c(w = 14, h = 12)
)

default_dims <- c(w = 10, h = 7)

iwalk(plots, function(plot_obj, plot_name) {
  dims <- plot_dims[[plot_name]] %||% default_dims
  ggsave(
    filename = file.path(OUTPUT_DIR, paste0(plot_name, ".png")),
    plot     = plot_obj,
    width    = dims["w"],
    height   = dims["h"],
    dpi      = 150
  )
  cat("Saved:", plot_name, "\n")
})

cat("02_viz.R complete — all plots saved to", OUTPUT_DIR, "\n")