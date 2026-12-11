library(tidyverse)

shiny_ready <- readRDS("data_clean/shiny_ready_prices.rds")

# 1. Facility Metadata: Health System, Coordinates (for ZIP distance), & CMS Star Ratings
hospital_meta <- tribble(
  ~hospital_display,                                ~health_system,             ~lat,    ~lon,      ~cms_star_rating,
  "Stanford Health Care Tri-Valley (Pleasanton)",   "Stanford Health Care",     37.6889, -121.8837,                4,
  "San Ramon Regional Medical Center",              "Tenet / UCSF Affiliate",   37.7634, -121.9547,                4,
  "Eden Medical Center (Castro Valley)",            "Sutter Health",            37.6997, -122.0833,                4,
  "John Muir Health - Walnut Creek",                "John Muir Health",         37.9042, -122.0378,                4,
  "Highland Hospital (Alameda Health)",             "Alameda Health System",    37.7988, -122.2307,                2,
  "Alta Bates Summit Medical Center (Oakland)",     "Sutter Health",            37.8213, -122.2633,                3,
  "UCSF Benioff Children's Hospital (Oakland)",     "UCSF Health",              37.8364, -122.2673,               NA,
  "John Muir Health - Concord",                     "John Muir Health",         37.9866, -122.0352,                3,
  "Kaiser Permanente - San Francisco",              "Kaiser Permanente",        37.7828, -122.4437,                5,
  "UCSF Medical Center (SF)",                       "UCSF Health",              37.7631, -122.4578,                5,
  "CPMC Van Ness Campus (SF)",                      "Sutter Health",            37.7859, -122.4214,                4,
  "Zuckerberg SF General Hospital",                 "SF Dept. of Public Health",37.7556, -122.4048,                2,
  "Saint Francis Memorial Hospital (SF)",           "UCSF Health",              37.7893, -122.4167,                3,
  "St. Mary's Medical Center (SF)",                 "UCSF Health",              37.7739, -122.4547,                3
)

# Attach hospital-level cash price so we can detect Cash-vs.-Insurance Arbitrage on every row
hosp_cash_lookup <- shiny_ready %>%
  filter(payment_method == "Self-Pay / Cash (Uninsured)") %>%
  group_by(hospital_display, cpt_code) %>%
  summarise(hospital_cash_price = min(effective_price, na.rm = TRUE), .groups = "drop")

enriched_df <- shiny_ready %>%
  left_join(hospital_meta, by = "hospital_display") %>%
  left_join(hosp_cash_lookup, by = c("hospital_display", "cpt_code")) %>%
  mutate(
    health_system = coalesce(health_system, "Independent / Other"),
    star_label = if_else(is.na(cms_star_rating), "Pediatric Specialty (Unrated)", paste0(cms_star_rating, " / 5 Stars"))
  )

# ---------------------------------------------------------
# 2. Compute Insurance-Adjusted Price Disparity Score (IAPDS)
# ---------------------------------------------------------
# Measures:
# (A) Within-Hospital Insurer Dispersion: CV across insurers at the same hospital
# (B) Cross-Hospital Relative Markup: Hospital median rate vs. Bay Area procedure median
# (C) Quality-Adjusted Markup: High price paired with lower CMS Star Rating
ins_dispersion <- enriched_df %>%
  filter(payment_method == "Insurance (In-Network)") %>%
  group_by(hospital_display, health_system, cms_star_rating, star_label, cpt_code, procedure_name) %>%
  summarise(
    n_plans_quoted  = n(),
    min_ins_rate    = min(effective_price, na.rm = TRUE),
    median_ins_rate = median(effective_price, na.rm = TRUE),
    max_ins_rate    = max(effective_price, na.rm = TRUE),
    ins_max_min_ratio = round(max_ins_rate / min_ins_rate, 2),
    within_hosp_cv  = if_else(n() > 1, sd(effective_price, na.rm = TRUE) / mean(effective_price, na.rm = TRUE), 0),
    .groups = "drop"
  ) %>%
  group_by(cpt_code) %>%
  mutate(
    proc_median_rate = median(median_ins_rate, na.rm = TRUE),
    relative_price_idx = median_ins_rate / proc_median_rate,
    # Normalize components to 0-100 scale
    disp_score  = pmin(100, (within_hosp_cv / max(within_hosp_cv, 0.01, na.rm = TRUE)) * 100),
    price_score = pmin(100, (relative_price_idx / max(relative_price_idx, 0.01, na.rm = TRUE)) * 100),
    qual_penalty = if_else(is.na(cms_star_rating), 50, ((5 - cms_star_rating) / 3) * 100),
    # Composite IAPDS (0 = low disparity & fair value, 100 = extreme insurer disparity & high markup)
    iapds_score = round(0.45 * disp_score + 0.35 * price_score + 0.20 * qual_penalty, 1)
  ) %>%
  ungroup()

saveRDS(enriched_df, "data_clean/shiny_enriched_prices.rds")
saveRDS(ins_dispersion, "data_clean/shiny_iapds_metrics.rds")

cat("\n=== IAPDS & ARBITRAGE METRICS SAVED ===\n")
cat("Top 10 Highest IAPDS (Most Inconsistent / High-Disparity Hospital-Procedure Pairs):\n")
ins_dispersion %>%
  arrange(desc(iapds_score)) %>%
  select(hospital_display, procedure_name, n_plans_quoted, ins_max_min_ratio, within_hosp_cv, iapds_score) %>%
  print(n = 10)

