############################################################
# chns_analysis.R
# CHNS Urbanization-Hypertension Analysis
# Methodology: Cox + RCS + Segmented (same as CHARLS workflow)
# Exposure: Urbanization Index (urban_11)
# Outcome: New-onset hypertension (2011 baseline -> 2015 follow-up)
############################################################

library(haven); library(dplyr); library(tidyr); library(readr)
library(survival); library(rms); library(ggplot2); library(glmnet); library(purrr)

BASE <- "D:/project/project0/01/20260525/data/raw/chns_raw"
OUT <- "D:/project/project0/01/20260525/analysis/chns"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(OUT, "logs"), showWarnings = FALSE)
dir.create(file.path(OUT, "output"), showWarnings = FALSE)

sink(file.path(OUT, "logs", "chns_analysis.log"), split = TRUE)

cat("========================================\n")
cat("CHNS Urbanization-Hypertension Analysis\n")
cat("Date: 2026-06-02\n")
cat("========================================\n\n")

# ============================================================
# 1. LOAD & MERGE DATA
# ============================================================
cat("=== 1. Loading data ===\n\n")

# 1a. surveys_pub_12: 核心队列
surveys <- read_sas(file.path(BASE, "surveys_pub_12.sas7bdat"))
cat(sprintf("surveys_pub_12: %d x %d\n", nrow(surveys), ncol(surveys)))

# 1b. urban_11: 城市化指数
urban <- read_sas(file.path(BASE, "urban_11.sas7bdat"))
cat(sprintf("urban_11: %d x %d\n", nrow(urban), ncol(urban)))
cat(sprintf("urban_11 columns: %s\n", paste(names(urban), collapse=", ")))
cat(sprintf("index range: [%.2f, %.2f]\n", min(urban$index, na.rm=TRUE), max(urban$index, na.rm=TRUE)))

# 1c. pexam_00: 体检数据
pexam <- read_sas(file.path(BASE, "pexam_00.sas7bdat"))
cat(sprintf("pexam_00: %d x %d\n", nrow(pexam), ncol(pexam)))

# 1d. educ_12: 教育
educ <- read_sas(file.path(BASE, "educ_12.sas7bdat"))
cat(sprintf("educ_12: %d x %d\n", nrow(educ), ncol(educ)))

# ============================================================
# 2. BUILD BASELINE (2011) COHORT
# ============================================================
cat("\n=== 2. Building baseline cohort ===\n\n")

# 2a. 2011 baseline respondents
baseline <- surveys %>%
  filter(wave == 2011) %>%
  select(Idind, age, urban, commid) %>%
  mutate(Idind = as.numeric(Idind))

cat(sprintf("2011 respondents: %d\n", nrow(baseline)))
cat(sprintf("Age >= 45: %d\n", sum(baseline$age >= 45, na.rm=TRUE)))

# 2b. Merge urbanization index
urban_2011 <- urban %>%
  filter(wave == 2011) %>%
  select(COMMID, index, comm, denc, econ, health, house, market, soc, trans, edc, sani) %>%
  mutate(COMMID = as.numeric(COMMID))

baseline <- baseline %>%
  left_join(urban_2011, by = c("commid" = "COMMID"))

cat(sprintf("With urban index: %d (%.1f%%)\n",
    sum(!is.na(baseline$index)),
    mean(!is.na(baseline$index)) * 100))

# 2c. Merge baseline BP/BMI
pexam_vars <- pexam %>%
  select(IDind, SYSTOL1, DIASTOL1, SYSTOL2, DIASTOL2, SYSTOL3, DIASTOL3,
         U22, U24, HEIGHT, WEIGHT, WAVE) %>%
  mutate(
    IDind = as.numeric(IDind),
    SBP = rowMeans(select(., SYSTOL1, SYSTOL2, SYSTOL3), na.rm = TRUE),
    DBP = rowMeans(select(., DIASTOL1, DIASTOL2, DIASTOL3), na.rm = TRUE),
    BMI = WEIGHT / ((HEIGHT / 100) ^ 2)
  )

# 取2011最近的体检
bl_pexam <- pexam_vars %>%
  filter(WAVE <= 2011) %>%
  group_by(IDind) %>%
  arrange(desc(WAVE)) %>%
  slice(1) %>%
  ungroup()

baseline <- baseline %>%
  left_join(bl_pexam %>% select(IDind, SBP, DBP, U22, U24, BMI), by = c("Idind" = "IDind"))

# 2d. Merge education
educ_vars <- educ %>%
  filter(WAVE == 2011) %>%
  select(IDind, A11) %>%
  mutate(IDind = as.numeric(IDind))

baseline <- baseline %>%
  left_join(educ_vars, by = c("Idind" = "IDind"))

# 2e. Define hypertension at baseline
baseline <- baseline %>%
  mutate(
    U22_bin = ifelse(U22 == 1, 1L, 0L),
    U24_bin = ifelse(U24 == 1, 1L, 0L),
    bp_htn = ifelse(!is.na(SBP) & !is.na(DBP) & (SBP >= 140 | DBP >= 90), 1L, 0L),
    baseline_htn = ifelse((!is.na(bp_htn) & bp_htn == 1) | U22_bin == 1 | U24_bin == 1, 1L, 0L)
  )

cat(sprintf("\nBaseline hypertension: %d (%.1f%%)\n",
    sum(baseline$baseline_htn, na.rm=TRUE),
    mean(baseline$baseline_htn, na.rm=TRUE) * 100))

# 2f. Apply exclusions
baseline <- baseline %>%
  filter(age >= 45, !is.na(age),
         !is.na(SBP), !is.na(index),
         baseline_htn == 0)

cat(sprintf("\nBaseline non-hypertensive cohort: %d\n", nrow(baseline)))

# ============================================================
# 3. BUILD FOLLOW-UP (2015) OUTCOME
# ============================================================
cat("\n=== 3. Building follow-up outcome ===\n\n")

fu <- surveys %>%
  filter(wave == 2015) %>%
  select(Idind) %>%
  mutate(Idind = as.numeric(Idind))

fu_pexam <- pexam_vars %>%
  filter(WAVE == 2015) %>%
  select(IDind, SBP, DBP, U22, U24) %>%
  mutate(
    U22_bin = ifelse(U22 == 1, 1L, 0L),
    U24_bin = ifelse(U24 == 1, 1L, 0L),
    bp_htn = ifelse(!is.na(SBP) & !is.na(DBP) & (SBP >= 140 | DBP >= 90), 1L, 0L),
    fu_htn = ifelse((!is.na(bp_htn) & bp_htn == 1) | U22_bin == 1 | U24_bin == 1, 1L, 0L)
  ) %>%
  select(IDind, fu_htn) %>%
  mutate(IDind = as.numeric(IDind))

# Merge to baseline
dat <- baseline %>%
  left_join(fu_pexam, by = c("Idind" = "IDind")) %>%
  filter(!is.na(fu_htn)) %>%
  mutate(
    event = fu_htn,
    followup = 4, # 2011 -> 2015
    urban_score = index / 100, # normalize to 0-1 scale
    education = A11,
    male = ifelse(1 == 1, NA_integer_, NA_integer_)  # Will get from mast_pub_12
  )

cat(sprintf("Analysis sample: %d\n", nrow(dat)))
cat(sprintf("New HTN events: %d (%.1f%%)\n", sum(dat$event), mean(dat$event) * 100))
cat(sprintf("Urban score: mean=%.3f, range=[%.3f, %.3f]\n",
    mean(dat$urban_score), min(dat$urban_score), max(dat$urban_score)))

# ============================================================
# 3b. Get gender from mast_pub_12
# ============================================================
mast <- read_sas(file.path(BASE, "mast_pub_12.sas7bdat"))
mast <- mast %>% mutate(IDind_num = as.numeric(Idind))
gender_map <- mast %>% select(IDind_num, GENDER) %>% distinct()
dat <- dat %>% left_join(gender_map, by = c("Idind" = "IDind_num"))
dat <- dat %>% mutate(male = ifelse(GENDER == 1, 1L, ifelse(GENDER == 2, 0L, NA_integer_)))

# ============================================================
# 4. FINAL CLEANING
# ============================================================
cat("\n=== 4. Final cleaning ===\n\n")

final <- dat %>%
  mutate(
    smoking = NA_real_,   # from pexam_00 U25/U27
    drinking = NA_real_,  # from pexam_00 U40
  ) %>%
  filter(complete.cases(urban_score, age, male, education, BMI, event))

cat(sprintf("Final analysis sample: %d\n", nrow(final)))
cat(sprintf("Events: %d (%.1f%%)\n", sum(final$event), mean(final$event) * 100))

# Save
saveRDS(final, file.path(OUT, "output", "analysis_data.rds"))
write_csv(final %>% select(Idind, urban_score, age, male, education, BMI, event),
          file.path(OUT, "output", "analysis_data.csv"))

# ============================================================
# 5. DESCRIPTIVE STATS
# ============================================================
cat("\n=== 5. Descriptive statistics ===\n\n")
print(final %>%
  mutate(urban_q = ntile(urban_score, 4)) %>%
  group_by(urban_q) %>%
  summarise(
    n = n(),
    age_mean = mean(age, na.rm=TRUE),
    male_pct = mean(male, na.rm=TRUE) * 100,
    edu_mean = mean(education, na.rm=TRUE),
    bmi_mean = mean(BMI, na.rm=TRUE),
    event_rate = mean(event) * 100
  ))

# ============================================================
# 6. LINEAR COX
# ============================================================
cat("\n=== 6. Linear Cox Regression ===\n\n")

covars <- c("age", "male", "education", "BMI")
f_cox <- as.formula(paste0("Surv(followup, event) ~ urban_score + ", paste(covars, collapse = " + ")))
fit_cox <- coxph(f_cox, data = final)
cat("=== Linear Cox ===\n")
print(summary(fit_cox))

# ============================================================
# 7. RCS
# ============================================================
cat("\n=== 7. RCS Analysis ===\n\n")

dd <- datadist(final %>% select(urban_score, age, male, education, BMI) %>% as.data.frame())
options(datadist = "dd")

f_rcs <- as.formula(paste0("Surv(followup, event) ~ rcs(urban_score, 4) + ", paste(covars, collapse = " + ")))
fit_rcs <- cph(f_rcs, data = final, x = TRUE, y = TRUE)
a <- anova(fit_rcs)
cat("RCS ANOVA:\n")
print(a)

p_nl <- if (any(grepl("onlinear", rownames(a)))) sprintf("%.4f", a[grep("onlinear", rownames(a))[1], "P"]) else "NA"
cat(sprintf("\nP for non-linearity: %s\n", p_nl))

# RCS plot
pred <- Predict(fit_rcs, urban_score, fun = exp, conf.int = 0.95)
p_rcs <- ggplot(pred, aes(x = urban_score, y = yhat)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill = "#2563eb") +
  geom_line(size = 1.2, color = "#2563eb") +
  geom_hline(yintercept = 1, linetype = 2, color = "red") +
  labs(x = "Urbanization Score", y = "Hazard Ratio for Hypertension",
       title = paste0("CHNS: Urbanization and Hypertension (P-nonlin=", p_nl, ")")) +
  theme_bw()
ggsave(file.path(OUT, "output", "rcs_plot.png"), p_rcs, width = 8, height = 6, dpi = 300)

# ============================================================
# 8. CUTPOINT SEARCH
# ============================================================
cat("\n=== 8. Cutpoint Search ===\n\n")

search_cutpoint <- function(data, exposure, time, event, covars, lower_q = 0.10, upper_q = 0.90, by = 0.02) {
  x <- data[[exposure]]
  grid <- seq(quantile(x, lower_q, na.rm = TRUE), quantile(x, upper_q, na.rm = TRUE), by = by)
  get_aic <- function(cut) {
    tmp <- data %>% mutate(low = ifelse(.data[[exposure]] < cut, .data[[exposure]], cut),
                           high = ifelse(.data[[exposure]] >= cut, .data[[exposure]] - cut, 0))
    f <- as.formula(paste0("Surv(", time, ", ", event, ") ~ low + high + ", paste(covars, collapse = " + ")))
    fit <- try(coxph(f, data = tmp), silent = TRUE)
    if (inherits(fit, "try-error")) return(Inf)
    AIC(fit)
  }
  data.frame(cut = grid, AIC = sapply(grid, get_aic)) %>% arrange(AIC)
}

cut_search <- search_cutpoint(final, "urban_score", "followup", "event", covars, by = 0.02)
write_csv(cut_search, file.path(OUT, "output", "cutpoint_search.csv"))
best_cut <- cut_search$cut[1]
cat(sprintf("Optimal cutpoint: %.3f (AIC=%.1f)\n", best_cut, cut_search$AIC[1]))

# ============================================================
# 9. SEGMENTED COX
# ============================================================
cat("\n=== 9. Segmented Cox ===\n\n")

cutpoint <- 0.30  # For consistency with CHARLS/paper
final <- final %>% mutate(urban_pct = percent_rank(urban_score) * 10)

dat_low <- final %>% filter(urban_score < cutpoint)
dat_high <- final %>% filter(urban_score >= cutpoint)

cat(sprintf("Low urban (<%.1f): %d, events: %d (%.1f%%)\n",
    cutpoint, nrow(dat_low), sum(dat_low$event), mean(dat_low$event) * 100))
cat(sprintf("High urban (>=%.1f): %d, events: %d (%.1f%%)\n",
    cutpoint, nrow(dat_high), sum(dat_high$event), mean(dat_high$event) * 100))

f_seg <- as.formula(paste0("Surv(followup, event) ~ urban_pct + ", paste(covars, collapse = " + ")))

fit_low <- coxph(f_seg, data = dat_low)
fit_high <- coxph(f_seg, data = dat_high)

cat("\n--- Low urban ---\n")
print(summary(fit_low))
cat("\n--- High urban ---\n")
print(summary(fit_high))

# Extract HRs
extract_hr <- function(fit) {
  s <- summary(fit)
  data.frame(term = rownames(s$coefficients),
             HR = s$conf.int[, "exp(coef)"],
             lower = s$conf.int[, "lower .95"],
             upper = s$conf.int[, "upper .95"],
             p = s$coefficients[, "Pr(>|z|)"])
}

seg_results <- rbind(
  cbind(segment = "Low", extract_hr(fit_low)),
  cbind(segment = "High", extract_hr(fit_high))
)
write_csv(seg_results, file.path(OUT, "output", "segmented_cox_results.csv"))

# ============================================================
# 10. SUMMARY
# ============================================================
cat("\n========================================\n")
cat("ANALYSIS COMPLETE\n")
cat("========================================\n")
cat(sprintf("Sample: %d\n", nrow(final)))
cat(sprintf("Events: %d (%.1f%%)\n", sum(final$event), mean(final$event)*100))
cat(sprintf("Urban score: mean=%.3f, range=[%.3f, %.3f]\n",
    mean(final$urban_score), min(final$urban_score), max(final$urban_score)))
cat(sprintf("P non-linearity: %s\n", p_nl))

hr_low <- extract_hr(fit_low)
hr_high <- extract_hr(fit_high)
cat(sprintf("Low urban HR: %.3f (%.3f-%.3f)\n",
    hr_low$HR[grep("urban", hr_low$term)],
    hr_low$lower[grep("urban", hr_low$term)],
    hr_low$upper[grep("urban", hr_low$term)]))
cat(sprintf("High urban HR: %.3f (%.3f-%.3f)\n",
    hr_high$HR[grep("urban", hr_high$term)],
    hr_high$lower[grep("urban", hr_high$term)],
    hr_high$upper[grep("urban", hr_high$term)]))
cat("========================================\n\n")

sink()
cat(sprintf("✅ Log: %s\n", file.path(OUT, "logs", "chns_analysis.log")))
cat(sprintf("✅ Output: %s\n", file.path(OUT, "output")))
