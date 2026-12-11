library(tidyverse)

raw_clean <- readRDS("data_clean/bay_area_prices_clean.rds")

clean_hospital_info <- function(df) {
  df %>%
    mutate(
      hospital_display = case_when(
        str_detect(hospital_name, "Alameda Health") ~ "Highland Hospital (Alameda Health)",
        str_detect(hospital_name, "Alta Bates") ~ "Alta Bates Summit Medical Center (Oakland)",
        str_detect(hospital_name, "California Pacific") ~ "CPMC Van Ness Campus (SF)",
        str_detect(hospital_name, "Eden Medical") ~ "Eden Medical Center (Castro Valley)",
        str_detect(hospital_name, "Concord") ~ "John Muir Health - Concord",
        str_detect(hospital_name, "Walnut Creek") ~ "John Muir Health - Walnut Creek",
        str_detect(hospital_name, "KAISER") ~ "Kaiser Permanente - San Francisco",
        str_detect(hospital_name, "ZUCKERBERG") ~ "Zuckerberg SF General Hospital",
        str_detect(hospital_name, "SAN RAMON") ~ "San Ramon Regional Medical Center",
        str_detect(hospital_name, "Saint Francis") ~ "Saint Francis Memorial Hospital (SF)",
        str_detect(hospital_name, "St. Mary") ~ "St. Mary's Medical Center (SF)",
        str_detect(hospital_name, "Stanford") ~ "Stanford Health Care Tri-Valley (Pleasanton)",
        str_detect(hospital_name, "Ucsf Medical") ~ "UCSF Medical Center (SF)",
        str_detect(hospital_name, "Benioff") ~ "UCSF Benioff Children's Hospital (Oakland)",
        TRUE ~ hospital_name
      ),
      city = case_when(
        str_detect(hospital_display, "Oakland") ~ "Oakland",
        str_detect(hospital_display, "SF|San Francisco") ~ "San Francisco",
        str_detect(hospital_display, "Castro Valley") ~ "Castro Valley",
        str_detect(hospital_display, "Concord") ~ "Concord",
        str_detect(hospital_display, "Walnut Creek") ~ "Walnut Creek",
        str_detect(hospital_display, "San Ramon") ~ "San Ramon",
        str_detect(hospital_display, "Pleasanton") ~ "Pleasanton",
        TRUE ~ "Bay Area"
      )
    )
}

normalize_payer <- function(payer) {
  clean_p <- trimws(gsub("\\s*\\[.*?\\]", "", coalesce(payer, "")))
  p <- str_to_lower(clean_p)
  
  case_when(
    p == "" ~ "Cash / Uninsured",
    str_detect(p, "aetna") ~ "Aetna",
    str_detect(p, "anthem|blue cross") ~ "Anthem Blue Cross",
    str_detect(p, "blue shield") ~ "Blue Shield of California",
    str_detect(p, "cigna") ~ "Cigna",
    str_detect(p, "united|uhc|\\bumr\\b") ~ "UnitedHealthcare / UMR",
    str_detect(p, "health net|healthnet") ~ "Health Net",
    str_detect(p, "kaiser") ~ "Kaiser Permanente",
    str_detect(p, "humana") ~ "Humana",
    str_detect(p, "oscar") ~ "Oscar Health",
    str_detect(p, "brown.*toland") ~ "Brown & Toland Physicians",
    str_detect(p, "canopy") ~ "Canopy Health",
    str_detect(p, "chinese community") ~ "Chinese Community Health Plan",
    str_detect(p, "western health") ~ "Western Health Advantage",
    str_detect(p, "sutter preferred") ~ "Sutter Health Plus / Preferred",
    str_detect(p, "multiplan") ~ "MultiPlan",
    str_detect(p, "first health") ~ "First Health",
    str_detect(p, "tricare") ~ "TRICARE (Military)",
    str_detect(p, "veterans") ~ "Veterans Affairs (VA)",
    str_detect(p, "medi-cal|medicaid|alameda alliance|san francisco health plan|\\bsfhp\\b|contra costa health|partnership health|health plan san mateo|california health & wellness") ~ "Medi-Cal / Managed Medicaid",
    str_detect(p, "medicare|mcare|medigap|scan|alignment|caremore|essence") ~ "Medicare / Medicare Advantage",
    str_detect(p, "jail|correction|donor network|hospice|workers' comp|generic") ~ "EXCLUDE_NON_CONSUMER",
    TRUE ~ str_to_title(clean_p)
  )
}

tag_population <- function(hosp, desc) {
  h <- str_to_lower(coalesce(hosp, ""))
  d <- str_to_lower(coalesce(desc, ""))
  case_when(
    str_detect(h, "benioff|children") ~ "Pediatric Only",
    str_detect(d, "\\bped\\b|pediatric|child") ~ "Pediatric",
    str_detect(d, "\\badult\\b") ~ "Adult",
    TRUE ~ "Both (Adult & Pediatric)"
  )
}

# Fix #1: Separate Facility/Global charges from Radiologist/Professional-only fees (modifier 26)
classify_fee_type <- function(bclass, mods, desc) {
  b <- str_to_lower(coalesce(bclass, ""))
  m <- str_to_upper(coalesce(mods, ""))
  d <- str_to_lower(coalesce(desc, ""))
  case_when(
    b == "professional" | str_detect(m, "\\b26\\b") | str_detect(d, "prof fee|professional component") ~
      "Professional / Doctor Reading Fee Only (Mod 26)",
    TRUE ~
      "Hospital Facility / Global Charge (Apples-to-Apples)"
  )
}

cleaned_base <- raw_clean %>%
  clean_hospital_info() %>%
  filter(is.na(setting) | setting == "" | str_to_lower(setting) != "inpatient") %>%
  mutate(fee_category = classify_fee_type(billing_class, modifiers, raw_description))

# A) Insurance rows — Fix #2: Use negotiated_dollar, falling back to CMS historical median_amount
insurance_rows <- cleaned_base %>%
  mutate(
    effective_price = coalesce(negotiated_dollar, median_amount),
    rate_basis = case_when(
      !is.na(negotiated_dollar) & negotiated_dollar > 1 ~ "Exact Negotiated Rate",
      !is.na(median_amount) & median_amount > 1 ~ "Historical Median Allowed (% Contract)",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(effective_price), effective_price > 1, !is.na(rate_basis)) %>%
  filter(is.na(gross_charge) | effective_price <= gross_charge * 1.5) %>%
  mutate(
    payment_method = "Insurance (In-Network)",
    payer_group = normalize_payer(payer_name),
    plan_label = coalesce(na_if(plan_name, ""), payer_name, "Standard Plan")
  ) %>%
  filter(payer_group != "EXCLUDE_NON_CONSUMER")

# B) Self-Pay / Discounted Cash rows
cash_rows <- cleaned_base %>%
  group_by(hospital_display, city, hospital_address, fee_category, cpt_code, procedure_name, raw_description) %>%
  summarise(
    effective_price = median(discounted_cash, na.rm = TRUE),
    gross_charge = median(gross_charge, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(!is.na(effective_price), effective_price > 1) %>%
  mutate(
    payment_method = "Self-Pay / Cash (Uninsured)",
    payer_group = "Uninsured / Self-Pay",
    plan_label = "Hospital Discounted Cash Price",
    rate_basis = "Published Cash Discount"
  )

# C) Gross Chargemaster rows
gross_rows <- cleaned_base %>%
  group_by(hospital_display, city, hospital_address, fee_category, cpt_code, procedure_name, raw_description) %>%
  summarise(
    effective_price = median(gross_charge, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(!is.na(effective_price), effective_price > 1) %>%
  mutate(
    payment_method = "Gross Chargemaster (List Price)",
    payer_group = "Uninsured / List Price",
    plan_label = "Undiscounted Chargemaster Price",
    rate_basis = "Chargemaster Gross Price",
    gross_charge = effective_price
  )

shiny_ready <- bind_rows(insurance_rows, cash_rows, gross_rows) %>%
  mutate(patient_group = tag_population(hospital_display, raw_description)) %>%
  select(
    hospital_display, city, hospital_address, patient_group, fee_category,
    cpt_code, procedure_name, raw_description,
    payment_method, payer_group, plan_label, rate_basis, effective_price, gross_charge
  )

saveRDS(shiny_ready, "data_clean/shiny_ready_prices.rds")
cat("Saved upgraded shiny_ready_prices.rds with", nrow(shiny_ready), "records!\n")
print(table(shiny_ready$fee_category))
print(table(shiny_ready$rate_basis))