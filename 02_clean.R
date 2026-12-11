library(data.table)
library(jsonlite)
library(tidyverse)

target_cpts <- c("73721", "70551", "71046", "85025", "80053", "45378", "80048", "80061")

cpt_lookup <- tibble(
  cpt_code = c("73721", "70551", "71046", "85025", "80053", "45378", "80048", "80061"),
  procedure_name = c(
    "Knee MRI (without contrast)",
    "Brain MRI (without contrast)",
    "Chest X-Ray (2 views)",
    "Complete Blood Count (CBC)",
    "Comprehensive Metabolic Panel (CMP)",
    "Diagnostic Colonoscopy",
    "Basic Metabolic Panel (BMP)",
    "Lipid Panel (Cholesterol)"
  )
)

pull_col <- function(df, col_name, default = NA_character_) {
  if (col_name %in% names(df)) df[[col_name]] else rep(default, nrow(df))
}

parse_cms_csv <- function(filepath) {
  message("Parsing CSV: ", basename(filepath))
  
  meta <- fread(filepath, nrows = 1, skip = 1, header = FALSE)
  raw_hosp  <- trimws(as.character(meta[[1]]))
  raw_loc   <- trimws(as.character(meta[[4]]))
  hosp_addr <- trimws(as.character(meta[[5]]))
  
  hosp_name <- if_else(
    grepl("John Muir Health", raw_hosp, ignore.case = TRUE) && nzchar(raw_loc),
    raw_loc,
    raw_hosp
  )
  
  dt <- fread(filepath, skip = 2, colClasses = "character")
  
  clean_names <- gsub("\\s*\\|\\s*", "|", trimws(names(dt)))
  clean_names <- gsub("^standard_charge\\|Min$", "standard_charge|min", clean_names)
  clean_names <- gsub("^standard_charge\\|Max$", "standard_charge|max", clean_names)
  setnames(dt, clean_names)
  
  code_cols <- intersect(names(dt), c("code|1", "code|2", "code|3", "code|4"))
  
  dt_filtered <- dt %>%
    filter(if_any(all_of(code_cols), ~ trimws(.x) %in% target_cpts)) %>%
    mutate(
      cpt_code = coalesce(
        if_else(trimws(pull_col(., "code|1")) %in% target_cpts, trimws(pull_col(., "code|1")), NA_character_),
        if_else(trimws(pull_col(., "code|2")) %in% target_cpts, trimws(pull_col(., "code|2")), NA_character_),
        if_else(trimws(pull_col(., "code|3")) %in% target_cpts, trimws(pull_col(., "code|3")), NA_character_),
        if_else(trimws(pull_col(., "code|4")) %in% target_cpts, trimws(pull_col(., "code|4")), NA_character_)
      )
    )
  
  if (nrow(dt_filtered) == 0) return(tibble())
  
  raw_mods <- coalesce(
    na_if(trimws(pull_col(dt_filtered, "modifiers")), ""),
    na_if(trimws(pull_col(dt_filtered, "modifier")), "")
  )
  dt_filtered$clean_modifiers <- raw_mods
  
  wide_dollar_cols <- grep("^standard_charge\\|\\[.*\\]\\|negotiated_dollar$", names(dt_filtered), value = TRUE)
  
  if (length(wide_dollar_cols) > 0) {
    # Wide CSV (Kaiser SF) — pivot both negotiated_dollar and median_amount
    wide_median_cols <- grep("^median_amount\\|\\[.*\\]$", names(dt_filtered), value = TRUE)
    
    base_df <- dt_filtered %>%
      transmute(
        hospital_name = hosp_name,
        hospital_address = hosp_addr,
        cpt_code,
        raw_description = pull_col(., "description"),
        billing_class = pull_col(., "billing_class"),
        setting = pull_col(., "setting"),
        modifiers = clean_modifiers,
        gross_charge = as.numeric(pull_col(., "standard_charge|gross")),
        discounted_cash = as.numeric(pull_col(., "standard_charge|discounted_cash")),
        min_negotiated = as.numeric(pull_col(., "standard_charge|min")),
        max_negotiated = as.numeric(pull_col(., "standard_charge|max")),
        source_file = basename(filepath),
        across(all_of(c(wide_dollar_cols, wide_median_cols)), as.numeric)
      )
    
    dollars_long <- base_df %>%
      select(-all_of(wide_median_cols)) %>%
      pivot_longer(cols = all_of(wide_dollar_cols), names_to = "wide_col", values_to = "negotiated_dollar") %>%
      mutate(
        payer_name = str_match(wide_col, "^standard_charge\\|\\[(.*?)\\]\\|\\[(.*?)\\]")[, 2],
        plan_name  = str_match(wide_col, "^standard_charge\\|\\[(.*?)\\]\\|\\[(.*?)\\]")[, 3]
      ) %>%
      select(-wide_col)
    
    if (length(wide_median_cols) > 0) {
      medians_long <- base_df %>%
        select(hospital_name, cpt_code, raw_description, all_of(wide_median_cols)) %>%
        pivot_longer(cols = all_of(wide_median_cols), names_to = "med_col", values_to = "median_amount") %>%
        mutate(
          payer_name = str_match(med_col, "^median_amount\\|\\[(.*?)\\]\\|\\[(.*?)\\]")[, 2],
          plan_name  = str_match(med_col, "^median_amount\\|\\[(.*?)\\]\\|\\[(.*?)\\]")[, 3]
        ) %>%
        select(-med_col) %>%
        distinct()
      
      dollars_long <- left_join(dollars_long, medians_long,
                                by = c("hospital_name", "cpt_code", "raw_description", "payer_name", "plan_name"))
    } else {
      dollars_long$median_amount <- NA_real_
    }
    
    dollars_long %>% mutate(methodology = NA_character_)
    
  } else {
    # Tall CSV
    dt_filtered %>%
      transmute(
        hospital_name = hosp_name,
        hospital_address = hosp_addr,
        cpt_code,
        raw_description = pull_col(., "description"),
        billing_class = pull_col(., "billing_class"),
        setting = pull_col(., "setting"),
        modifiers = clean_modifiers,
        payer_name = na_if(trimws(pull_col(., "payer_name")), ""),
        plan_name = na_if(trimws(pull_col(., "plan_name")), ""),
        gross_charge = as.numeric(pull_col(., "standard_charge|gross")),
        discounted_cash = as.numeric(pull_col(., "standard_charge|discounted_cash")),
        negotiated_dollar = as.numeric(pull_col(., "standard_charge|negotiated_dollar")),
        median_amount = as.numeric(pull_col(., "median_amount")),
        min_negotiated = as.numeric(pull_col(., "standard_charge|min")),
        max_negotiated = as.numeric(pull_col(., "standard_charge|max")),
        methodology = pull_col(., "standard_charge|methodology"),
        source_file = basename(filepath)
      )
  }
}

# 2. JSON Parser
parse_cms_json <- function(filepath) {
  message("Parsing JSON: ", basename(filepath))
  
  raw_json <- fromJSON(filepath, flatten = FALSE)
  hosp_name <- paste(raw_json$hospital_name, collapse = " | ")
  hosp_addr <- paste(raw_json$hospital_address, collapse = " | ")
  
  sci <- as_tibble(raw_json$standard_charge_information)
  
  matched_rows <- sci %>%
    mutate(
      matched_cpt = map_chr(code_information, function(df) {
        if (is.null(df) || nrow(df) == 0) return(NA_character_)
        hits <- intersect(trimws(as.character(df$code)), target_cpts)
        if (length(hits) > 0) hits[1] else NA_character_
      })
    ) %>%
    filter(!is.na(matched_cpt))
  
  if (nrow(matched_rows) == 0) return(tibble())
  
  unpacked <- matched_rows %>%
    select(matched_cpt, description, standard_charges) %>%
    unnest(standard_charges)
  
  for (col in c("gross_charge", "discounted_cash", "minimum", "maximum")) {
    if (!col %in% names(unpacked)) unpacked[[col]] <- NA_real_
  }
  
  if ("payers_information" %in% names(unpacked)) {
    payer_rows <- unpacked %>%
      mutate(has_payers = map_lgl(payers_information, ~ !is.null(.x) && length(.x) > 0))
    
    with_payers <- payer_rows %>%
      filter(has_payers) %>%
      unnest(payers_information, names_repair = "unique")
    
    without_payers <- payer_rows %>%
      filter(!has_payers) %>%
      select(-payers_information)
    
    combined_unpacked <- bind_rows(with_payers, without_payers)
  } else {
    combined_unpacked <- unpacked
  }
  
  # Collapse list-type modifiers column if present in JSON
  if ("modifiers" %in% names(combined_unpacked)) {
    combined_unpacked$modifiers <- map_chr(combined_unpacked$modifiers, ~ paste(.x, collapse = ","))
  } else {
    combined_unpacked$modifiers <- NA_character_
  }
  
  combined_unpacked %>%
    transmute(
      hospital_name = hosp_name,
      hospital_address = hosp_addr,
      cpt_code = matched_cpt,
      raw_description = description,
      billing_class = as.character(pull_col(., "billing_class")),
      setting = as.character(pull_col(., "setting")),
      modifiers = na_if(trimws(modifiers), ""),
      payer_name = as.character(pull_col(., "payer_name")),
      plan_name = as.character(pull_col(., "plan_name")),
      gross_charge = as.numeric(pull_col(., "gross_charge", NA_real_)),
      discounted_cash = as.numeric(pull_col(., "discounted_cash", NA_real_)),
      negotiated_dollar = as.numeric(pull_col(., "standard_charge_dollar", NA_real_)),
      median_amount = as.numeric(pull_col(., "median_amount", NA_real_)),
      min_negotiated = as.numeric(pull_col(., "minimum", NA_real_)),
      max_negotiated = as.numeric(pull_col(., "maximum", NA_real_)),
      methodology = as.character(pull_col(., "methodology")),
      source_file = basename(filepath)
    )
}

all_files <- list.files("data_raw", full.names = TRUE)

combined_prices <- map_dfr(all_files, function(f) {
  ext <- tolower(tools::file_ext(f))
  if (ext == "csv") parse_cms_csv(f)
  else if (ext == "json") parse_cms_json(f)
  else tibble()
}) %>%
  left_join(cpt_lookup, by = "cpt_code")

saveRDS(combined_prices, "data_clean/bay_area_prices_clean.rds")
cat("Updated bay_area_prices_clean.rds with", nrow(combined_prices), "rows.\n")

