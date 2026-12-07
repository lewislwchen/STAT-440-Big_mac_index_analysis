# STAT 440 Final Portfolio — Big Mac Index
# ETL script
# Output: app/data/bigmac_clean.csv, bigmac_country_summary.csv, bigmac_clean.json
# Run from the project root (open the .Rproj file first), so the relative paths below work on any computer

library(tidyverse)
library(jsonlite)

# 1. EXTRACT
# The Economist's open data (MIT licence), full index incl. GDP-adjusted
url <- "https://raw.githubusercontent.com/TheEconomist/big-mac-data/master/output-data/big-mac-full-index.csv"
bigmac_raw <- read_csv(url, show_col_types = FALSE)

str(bigmac_raw)
dim(bigmac_raw)          # rows x columns

# 2. TRANSFORM

# 2a. Fix inconsistent country names (same ISO code, two spellings)
bigmac_raw %>% distinct(iso_a3, name) %>% count(iso_a3) %>% filter(n > 1)   # → ARE

# 2b. Region lookup (56 countries / areas)
regions <- tribble(
  ~region,                    ~iso_a3,
  "Asia",                     c("AZE", "CHN", "HKG", "IDN", "IND", "JPN", "KOR", "LKA",
                                "MYS", "PAK", "PHL", "SGP", "THA", "TWN", "VNM"),
  "Middle East & Africa",     c("ARE", "BHR", "EGY", "ISR", "JOR", "KWT", "LBN", "OMN",
                                "QAT", "SAU", "ZAF"),
  "Europe",                   c("CHE", "CZE", "DNK", "EUZ", "GBR", "HUN", "MDA", "NOR",
                                "POL", "ROU", "RUS", "SWE", "TUR", "UKR"),
  "Americas",                 c("ARG", "BRA", "CAN", "CHL", "COL", "CRI", "GTM", "HND",
                                "MEX", "NIC", "PER", "URY", "USA", "VEN"),
  "Oceania",                  c("AUS", "NZL")
) %>%
  unnest(iso_a3)

bigmac <- bigmac_raw %>%
  mutate(
    date    = ymd(date),
    year    = year(date),
    name    = if_else(iso_a3 == "ARE", "United Arab Emirates", name),
    name    = if_else(iso_a3 == "GBR", "United Kingdom", name)
  ) %>%
  left_join(regions, by = "iso_a3") %>%
  select(date, year, iso_a3, name, region, currency_code,
         local_price, dollar_ex, dollar_price, GDP_bigmac,
         ends_with("_raw"), ends_with("_adjusted"))   # 5 base currencies: USD, EUR, GBP, JPY, CNY

stopifnot(!anyNA(bigmac$region))     # every country got a region

# 2c. Feature engineering
bigmac <- bigmac %>%
  arrange(iso_a3, date) %>%
  group_by(iso_a3) %>%
  mutate(
    first_date        = min(date),
    # Burger inflation: local price relative to the country's first observation
    local_price_index = local_price / first(local_price),
    # Change in dollar price split into local inflation vs exchange-rate change
    dollar_price_index = dollar_price / first(dollar_price),
    fx_index           = dollar_ex / first(dollar_ex),
    # Half-year change in local price (for "fastest risers")
    local_price_chg    = local_price / lag(local_price) - 1
  ) %>%
  ungroup() %>%
  mutate(
    valuation = case_when(
      USD_raw > 0.10  ~ "Overvalued (>10%)",
      USD_raw < -0.10 ~ "Undervalued (>10%)",
      .default        = "Within 10%"
    ),
    usd_raw_pct      = round(100 * USD_raw, 1),
    usd_adjusted_pct = round(100 * USD_adjusted, 1)
  )

# 2d. One row per country: burger inflation since first observation
country_summary <- bigmac %>%
  group_by(iso_a3, name, region, currency_code) %>%
  summarize(
    first_date        = min(date),
    last_date         = max(date),
    n_releases        = n(),
    first_local_price = first(local_price),
    last_local_price  = last(local_price),
    price_multiple    = last_local_price / first_local_price,
    years             = as.numeric(last_date - first_date) / 365.25,
    cagr_pct          = round(100 * (price_multiple^(1 / years) - 1), 1),
    last_dollar_price = last(dollar_price),
    last_usd_raw_pct  = last(usd_raw_pct),
    .groups = "drop"
  ) %>%
  arrange(desc(price_multiple))

# 3. LOAD
# Clean files go into app/data/, next to app.R, so the app and the data travel together
out_dir <- file.path("app", "data")

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(bigmac, file.path(out_dir, "bigmac_clean.csv"))
write_csv(country_summary, file.path(out_dir, "bigmac_country_summary.csv"))
write_json(bigmac, file.path(out_dir, "bigmac_clean.json"))

# Quick checks
bigmac %>% filter(date == max(date)) %>% count(valuation)
country_summary %>% filter(first_date == ymd("2000-04-01")) %>%
  select(name, first_local_price, last_local_price, price_multiple, cagr_pct) %>%
  print(n = 30)

