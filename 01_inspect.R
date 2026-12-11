required_pkgs <- c("data.table", "jsonlite", "tidyverse", "janitor")
new_pkgs <- required_pkgs[!(required_pkgs %in% installed.packages()[, "Package"])]
if (length(new_pkgs)) install.packages(new_pkgs)

library(data.table)
library(jsonlite)
library(tidyverse)

#CPT codes
target_cpts <- c("73721", "70551", "71046", "85025", "80053")

raw_files <- list.files("data_raw", full.names = TRUE)

inspect_mrf <- function(filepath) {
  fname <- basename(filepath)
  fsize_mb <- round(file.info(filepath)$size / (1024^2), 1)
  ext <- tolower(tools::file_ext(filepath))
  
  cat("\n========================================\n")
  cat("FILE:", fname, "| SIZE:", fsize_mb, "MB | EXT:", ext, "\n")
  cat("========================================\n")
  
  if (ext %in% c("csv", "tsv", "txt")) {
    top_lines <- readLines(filepath, n = 5, warn = FALSE)
    cat("First 3 raw lines:\n")
    cat(paste0("  [Line ", seq_along(top_lines[1:3]), "] ", substr(top_lines[1:3], 1, 140)), sep = "\n")
    
    skip_rows <- ifelse(grepl("hospital_name|last_updated_on", top_lines[1], ignore.case = TRUE), 2, 0)
    preview_dt <- fread(filepath, nrows = 5, skip = skip_rows)
    
    cat("\nDetected Columns (skip =", skip_rows, "):\n")
    print(names(preview_dt))
    
  } else if (ext == "json") {
    raw_txt <- paste(readLines(filepath, n = 30, warn = FALSE), collapse = "\n")
    cat("JSON Top Structure Preview:\n")
    cat(substr(raw_txt, 1, 800), "\n...\n")
  } else {
    cat("Other file type detected (e.g., zip/xlsx). Unzip or inspect manually.\n")
  }
}

walk(raw_files, inspect_mrf)

