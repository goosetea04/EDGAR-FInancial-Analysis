# =============================================================================
# SEC EDGAR US-GAAP Financial Statement Analysis — 2024 Full Year
# Portfolio Project | Data Science & Visualization in R
#
# FILE: 01_data.R
# PURPOSE: Load all 4 quarters, clean, join, engineer financial metrics
# DEPENDS: 00_setup.R
# =============================================================================

source("00_setup.R")

# ---- Helper: assign sector from SIC code ------------------------------------
assign_sector <- function(sic_code) {
  sic_num <- as.integer(sic_code)
  for (i in seq_len(nrow(SIC_SECTORS))) {
    if (!is.na(sic_num) &&
        sic_num >= SIC_SECTORS$sic_range_low[i] &&
        sic_num <= SIC_SECTORS$sic_range_high[i]) {
      return(SIC_SECTORS$sector[i])
    }
  }
  return("Other")
}

# ---- Section 1: Load & merge all 4 quarters ---------------------------------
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

all_data <- map(QUARTERS, load_edgar_quarter)

sub_all <- map_dfr(all_data, "sub")
num_all <- map_dfr(all_data, "num")

cat("Submissions loaded:", nrow(sub_all), "\n")
cat("Data points loaded:", nrow(num_all), "\n")

# ---- Section 2A: Filter submissions -----------------------------------------
sub_filtered <- sub_all |>
  filter(
    form %in% c("10-K", "10-Q"),
    !is.na(sic),
    countryba == "US"
  ) |>
  select(adsh, cik, name, sic, stprba, period, form, quarter) |>
  distinct(adsh, .keep_all = TRUE) |>
  mutate(
    sic    = as.integer(sic),
    sector = map_chr(sic, assign_sector)
  )

# ---- Section 2B: Extract key financial metrics (annual snapshot) ------------
financials_raw <- num_all |>
  filter(
    tag  %in% KEY_TAGS,
    uom  == "USD",
    qtrs %in% c(0, 4)
  ) |>
  inner_join(
    sub_filtered |> select(adsh, cik, name, sic, sector, period, form),
    by = "adsh"
  ) |>
  arrange(desc(period)) |>
  distinct(cik, tag, .keep_all = TRUE)

financials_wide <- financials_raw |>
  mutate(tag = case_when(
    tag %in% c(
      "RevenueFromContractWithCustomerExcludingAssessedTax",
      "SalesRevenueNet"
    ) ~ "Revenues",
    TRUE ~ tag
  )) |>
  group_by(cik, name, sector, period, tag) |>
  summarise(value = first(value), .groups = "drop") |>
  pivot_wider(names_from = tag, values_from = value) |>
  clean_names()

# ---- Section 2C: Derived metrics & filtering --------------------------------
financials <- financials_wide |>
  mutate(
    revenue_b      = revenues / 1e9,
    net_income_b   = net_income_loss / 1e9,
    assets_b       = assets / 1e9,
    profit_margin  = net_income_loss / revenues,
    debt_to_equity = long_term_debt / stockholders_equity,
    roe            = net_income_loss / stockholders_equity,
    roa            = net_income_loss / assets,
    rd_intensity   = research_and_development_expense / revenues
  ) |>
  filter(
    revenue_b > 0.1,
    abs(profit_margin) < 2
  )

cat("Companies in final dataset:", nrow(financials), "\n")

# ---- Section 2D: Quarter-level panel for time-series visualisations ---------
#
# Unlike `financials` (one row per company, most-recent period), this panel
# keeps one row per company × quarter so we can track changes over time.
# The `quarter` label lives in num_all (added at load time), so we join
# sub_filtered WITHOUT its quarter column to avoid the missing-column error.

quarterly_panel <- num_all |>
  filter(
    tag  %in% KEY_TAGS,
    uom  == "USD",
    qtrs %in% c(0, 4)
  ) |>
  inner_join(
    # Drop sub_filtered's quarter col — we use num_all's quarter instead
    sub_filtered |> select(adsh, cik, name, sic, sector, period, form),
    by = "adsh"
  ) |>
  mutate(tag = case_when(
    tag %in% c(
      "RevenueFromContractWithCustomerExcludingAssessedTax",
      "SalesRevenueNet"
    ) ~ "Revenues",
    TRUE ~ tag
  )) |>
  group_by(cik, name, sector, quarter, period, tag) |>
  summarise(value = first(value), .groups = "drop") |>
  pivot_wider(names_from = tag, values_from = value) |>
  clean_names() |>
  mutate(
    revenue_b     = revenues / 1e9,
    net_income_b  = net_income_loss / 1e9,
    profit_margin = net_income_loss / revenues,
    roa           = net_income_loss / assets,
    quarter_label = factor(quarter, levels = QUARTERS)   # ordered Q1→Q4
  ) |>
  filter(revenue_b > 0.1, abs(profit_margin) < 2)

cat("Rows in quarterly panel:", nrow(quarterly_panel), "\n")
cat("01_data.R loaded successfully.\n")