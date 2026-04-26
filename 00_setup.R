# =============================================================================
# SEC EDGAR US-GAAP Financial Statement Analysis — 2024 Full Year
# Portfolio Project | Data Science & Visualization in R
#
# FILE: 00_setup.R
# PURPOSE: Load packages, set global theme, define shared constants
# =============================================================================

# ---- Packages ----------------------------------------------------------------
library(tidyverse)
library(data.table)
library(scales)
library(ggrepel)
library(factoextra)
library(corrplot)
library(patchwork)
library(gt)
library(janitor)
library(treemapify)

# ---- Global ggplot2 theme ---------------------------------------------------
theme_set(
  theme_minimal(base_size = 13) +
    theme(
      plot.title       = element_text(face = "bold", size = 15),
      plot.subtitle    = element_text(color = "grey40"),
      plot.caption     = element_text(color = "grey50", size = 9),
      panel.grid.minor = element_blank()
    )
)

# ---- Shared constants -------------------------------------------------------
EDGAR_BASE <- "./edgar_data"
OUTPUT_DIR <- "./edgar_output"
dir.create(OUTPUT_DIR, showWarnings = FALSE)

QUARTERS <- c("2024q1", "2024q2", "2024q3", "2024q4")

# US-GAAP tags of interest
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

# SIC-to-sector lookup table
SIC_SECTORS <- tibble(
  sic_range_low  = c(100,  1000, 1500, 2000, 2700, 2800, 3000, 3200,
                     3500, 3670, 3800, 4000, 4800, 5000, 5200, 5900,
                     6000, 6500, 7000, 7200, 7370, 7800, 8000),
  sic_range_high = c(999,  1499, 1999, 2699, 2799, 2999, 3199, 3499,
                     3669, 3799, 3999, 4799, 4999, 5199, 5999, 5999,
                     6499, 6999, 7199, 7369, 7799, 7999, 8999),
  sector = c(
    "Agriculture", "Mining", "Construction", "Food & Apparel",
    "Printing", "Chemicals", "Rubber & Plastics", "Stone & Glass",
    "Industrial Machinery", "Electronics", "Other Manufacturing",
    "Transportation", "Communications & Utilities",
    "Wholesale Trade", "Retail Trade", "Retail Trade",
    "Finance & Insurance", "Real Estate", "Hotels & Services",
    "Business Services", "Technology", "Entertainment", "Health Services"
  )
)

cat("00_setup.R loaded successfully.\n")
