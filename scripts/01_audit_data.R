############################################################
# 01_audit_data.R
# ----------------------------------------------------------
# 目的：只读审计原始数据（Research Harness Phase 2）
# 不修改任何数据文件
# 输出：logs/audit_20260601.log
############################################################

library(haven)
library(dplyr)
library(tidyr)
library(readr)
library(purrr)

BASE <- getwd()
log_file <- file.path(BASE, "logs", "audit_20260601.log")

sink(log_file, split = TRUE)
cat("========================================\n")
cat("DATA AUDIT LOG\n")
cat("Date: 2026-06-01\n")
cat("Project: CHARLS Urbanization-Frailty\n")
cat("========================================\n\n")

# ========== Step 1: File Inventory ==========
cat("=== Step 1: File Inventory ===\n\n")

raw_dir <- file.path(BASE, "data/raw")

# 1a. Community data
cat("--- File: community_2011.dta ---\n")
comm <- read_dta(file.path(raw_dir, "community_2011.dta"))
cat(sprintf("  Format: Stata DTA\n"))
cat(sprintf("  Rows: %d\n", nrow(comm)))
cat(sprintf("  Columns: %d\n", ncol(comm)))
cat(sprintf("  Size: %.1f MB\n", file.size(file.path(raw_dir, "community_2011.dta")) / 1e6))
cat("\n")

# 1b. Harmonized CHARLS data
cat("--- File: H_CHARLS_D_Data.dta ---\n")
ind <- read_dta(file.path(raw_dir, "H_CHARLS_D_Data.dta"))
cat(sprintf("  Format: Stata DTA\n"))
cat(sprintf("  Rows: %d\n", nrow(ind)))
cat(sprintf("  Columns: %d\n", ncol(ind)))
cat(sprintf("  Size: %.1f MB\n", file.size(file.path(raw_dir, "H_CHARLS_D_Data.dta")) / 1e6))
cat("\n")

# 1c. PSU data
cat("--- File: PSU_2011.dta ---\n")
psu <- read_dta(file.path(raw_dir, "PSU_2011.dta"))
cat(sprintf("  Format: Stata DTA\n"))
cat(sprintf("  Rows: %d\n", nrow(psu)))
cat(sprintf("  Columns: %d\n", ncol(psu)))
cat(sprintf("  Size: %.1f MB\n", file.size(file.path(raw_dir, "PSU_2011.dta")) / 1e6))
cat("\n")

# 1d. City list
cat("--- File: charls_city_list.csv ---\n")
city <- read_csv(file.path(raw_dir, "charls_city_list.csv"), show_col_types = FALSE)
cat(sprintf("  Format: CSV\n"))
cat(sprintf("  Rows: %d\n", nrow(city)))
cat(sprintf("  Columns: %d\n", ncol(city)))
cat(sprintf("  Size: %.1f MB\n", file.size(file.path(raw_dir, "charls_city_list.csv")) / 1e6))
cat("\n")

# ========== Step 2: Community Variable Inventory ==========
cat("=== Step 2: Variable Inventory ===\n\n")

cat("--- community_2011.dta Variables ---\n")

# Urbanization candidate variables (from BMC Medicine paper approach)
urban_candidates <- c("jc001", "jc002", "jc006", "jd001", "jd002", "jd003", "jd009",
                      "jb003", "jf001s1", "jf002_1_", "jf002_1_1_",
                      "ja003_1", "ja011", "ja014", "jb001")

existing_urban <- intersect(urban_candidates, names(comm))
cat(sprintf("Urbanization variables found: %d / %d\n\n", length(existing_urban), length(urban_candidates)))

urban_table <- data.frame(
  variable = existing_urban,
  label = sapply(existing_urban, function(v) {
    lbl <- attr(comm[[v]], "label")
    ifelse(is.null(lbl), "NO LABEL", as.character(lbl))
  }),
  type = sapply(existing_urban, function(v) class(comm[[v]])[1]),
  n_miss = sapply(existing_urban, function(v) sum(is.na(comm[[v]]))),
  pct_miss = round(sapply(existing_urban, function(v) mean(is.na(comm[[v]])) * 100), 1),
  n_unique = sapply(existing_urban, function(v) length(unique(na.omit(comm[[v]])))),
  min_val = sapply(existing_urban, function(v) {
    if (is.numeric(comm[[v]])) round(min(comm[[v]], na.rm = TRUE), 2) else NA
  }),
  max_val = sapply(existing_urban, function(v) {
    if (is.numeric(comm[[v]])) round(max(comm[[v]], na.rm = TRUE), 2) else NA
  }),
  stringsAsFactors = FALSE
)

print(urban_table, row.names = FALSE)
cat("\n")

# ========== Step 3: Individual Data Key Variables ==========
cat("--- H_CHARLS_D_Data.dta Key Variables ---\n")

key_vars <- c("ID", "communityID", "h1rural",
  "r1agey", "ragender", "raeduc_c", "r1mstat",
  "r1dressa", "r1batha", "r1eata", "r1beda", "r1toilta", "r1urina",
  "r1shopa", "r1mealsa", "r1medsa", "r1moneya",
  "r1hibpe", "r1diabe", "r1hearte", "r1stroke", "r1lunge", "r1arthre",
  "r1cesd10", "r1mbmi", "r1smoken", "r1drinkl", "r1work",
  "r1shlt", "r1hlthlm_c", "r1adla_c")

existing_key <- intersect(key_vars, names(ind))
missing_key <- setdiff(key_vars, names(ind))

cat(sprintf("Key variables found: %d / %d\n", length(existing_key), length(key_vars)))
if (length(missing_key) > 0) {
  cat(sprintf("Missing: %s\n\n", paste(missing_key, collapse = ", ")))
}

# Summary table for key variables
key_summary <- data.frame(
  variable = existing_key,
  type = sapply(existing_key, function(v) class(ind[[v]])[1]),
  n_miss = sapply(existing_key, function(v) sum(is.na(ind[[v]]))),
  pct_miss = round(sapply(existing_key, function(v) mean(is.na(ind[[v]])) * 100), 1),
  n_unique = sapply(existing_key, function(v) length(unique(na.omit(ind[[v]])))),
  stringsAsFactors = FALSE
)

# Sample values
key_summary$sample_vals <- sapply(existing_key, function(v) {
  vals <- unique(na.omit(head(ind[[v]], 20)))
  paste(head(vals, 5), collapse = ", ")
})

print(key_summary, row.names = FALSE)
cat("\n")

# ========== Step 4: ID Consistency ==========
cat("=== Step 4: ID Consistency Check ===\n\n")

# Check communityID match
cat("--- communityID overlap ---\n")
comm_ids <- unique(comm[["communityID"]])
ind_ids <- unique(ind[["communityID"]])
n_overlap <- length(intersect(comm_ids, ind_ids))
cat(sprintf("  Communities in individual data: %d\n", length(ind_ids)))
cat(sprintf("  Communities in community data: %d\n", length(comm_ids)))
cat(sprintf("  Overlapping: %d (%.1f%% of individual, %.1f%% of community)\n",
    n_overlap,
    n_overlap / length(ind_ids) * 100,
    n_overlap / length(comm_ids) * 100))
cat("\n")

# Check ID uniqueness
cat("--- ID uniqueness in individual data ---\n")
n_ids <- length(unique(ind[["ID"]]))
n_rows <- nrow(ind)
cat(sprintf("  Unique IDs: %d / %d rows\n", n_ids, n_rows))
cat(sprintf("  Duplicate rows per ID: %.2f\n", n_rows / n_ids))

# Check for wave/year variables
cat("\n--- Wave/year variables ---\n")
wave_vars <- names(ind)[grepl("wave|year|Wave|Year", names(ind), ignore.case = TRUE)]
if (length(wave_vars) > 0) {
  cat(sprintf("  Found: %s\n", paste(wave_vars, collapse = ", ")))
} else {
  cat("  Harmonized CHARLS D appears to be cross-sectional (2011 baseline)\n")
  cat("  Wave identification may require multiple H_CHARLS files\n")
}

# ========== Step 5: FI Items Availability ==========
cat("\n=== Step 5: Frailty Index Item Availability ===\n\n")

fi_items <- c("r1dressa", "r1batha", "r1eata", "r1beda", "r1toilta",
              "r1shopa", "r1mealsa", "r1medsa", "r1moneya",
              "r1hibpe", "r1diabe", "r1hearte", "r1stroke", "r1lunge", "r1arthre",
              "r1cesd10")

existing_fi <- intersect(fi_items, names(ind))
missing_fi <- setdiff(fi_items, names(ind))

cat(sprintf("FI items found: %d / %d\n", length(existing_fi), length(fi_items)))
if (length(missing_fi) > 0) {
  cat(sprintf("Missing FI items: %s\n\n", paste(missing_fi, collapse = ", ")))
}

fi_table <- data.frame(
  variable = existing_fi,
  n_miss = sapply(existing_fi, function(v) sum(is.na(ind[[v]]))),
  pct_miss = round(sapply(existing_fi, function(v) mean(is.na(ind[[v]])) * 100), 1),
  values = sapply(existing_fi, function(v) {
    vals <- sort(unique(na.omit(ind[[v]])))
    paste(head(vals, 8), collapse = ", ")
  }),
  stringsAsFactors = FALSE
)
print(fi_table, row.names = FALSE)
cat("\n")

# ========== Step 6: Urban/Rural Distribution ==========
cat("=== Step 6: Urban/Rural Distribution (h1rural) ===\n\n")
if ("h1rural" %in% names(ind)) {
  tbl <- table(ind$h1rural, useNA = "ifany")
  print(tbl)
  cat(sprintf("\n  Urban: %.1f%%\n", prop.table(tbl)[1] * 100))
}

# ========== Step 7: City Coverage ==========
cat("\n=== Step 7: City Coverage ===\n\n")
cat(sprintf("  Cities: %d\n", nrow(city)))
cat(sprintf("  Provinces: %d\n", length(unique(city$province_eng))))
cat(sprintf("  Urban communities per city: mean=%.1f, range=%d-%d\n",
    mean(city$n_urban), min(city$n_urban), max(city$n_urban)))

# ========== Summary ==========
cat("\n========================================\n")
cat("AUDIT SUMMARY\n")
cat("========================================\n")
cat(sprintf("Files audited: 4\n"))
cat(sprintf("Community urbanization variables: %d / %d\n", length(existing_urban), length(urban_candidates)))
cat(sprintf("Individual key variables: %d / %d\n", length(existing_key), length(key_vars)))
cat(sprintf("FI items: %d / %d\n", length(existing_fi), length(fi_items)))
cat(sprintf("Community overlap: %.1f%%\n", n_overlap / length(ind_ids) * 100))
cat(sprintf("Merge feasibility: %s\n", ifelse(n_overlap > 0, "FEASIBLE", "INFEASIBLE")))
cat("========================================\n")

sink()
cat(sprintf("\n✅ Audit log: %s\n", log_file))
