############################################################
# analysis/run_all.R
# ----------------------------------------------------------
# 目的：执行完整分析流程（Research Harness Phase 5）
# 对应 analysis_plan.md Tasks 1-9
#
# 输入：
#   data/processed/analysis_data.rds (基线数据)
#   data/raw/H_CHARLS_D_Data.dta (随访FI)
# 输出：
#   analysis/各任务/output/ 中的结果
############################################################

library(haven); library(dplyr); library(tidyr); library(readr)
library(purrr); library(tibble); library(survival)
library(rms); library(ggplot2); library(glmnet); library(forcats)

BASE <- getwd()
PROC <- file.path(BASE, "data/processed")
RAW  <- file.path(BASE, "data/raw")
OUT_BASE <- file.path(BASE, "analysis")

dir.create(OUT_BASE, showWarnings = FALSE)

# ---- 工具函数 ----
extract_cox_hr <- function(fit) {
  s <- summary(fit)
  data.frame(term = rownames(s$coefficients), beta = s$coefficients[, "coef"],
             HR = s$conf.int[, "exp(coef)"], lower = s$conf.int[, "lower .95"],
             upper = s$conf.int[, "upper .95"], p = s$coefficients[, "Pr(>|z|)"],
             row.names = NULL)
}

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

# ============================================================
# Load Data
# ============================================================
cat("=== Loading baseline data ===\n")
base <- readRDS(file.path(PROC, "analysis_data.rds"))
cat(sprintf("Baseline: %d individuals\n", nrow(base)))

ind <- read_dta(file.path(RAW, "H_CHARLS_D_Data.dta"))
cat("Full individual data loaded\n")

# ============================================================
# TASK 2: Follow-up FI & Survival Data
# ============================================================
cat("\n=== Task 2: Building follow-up Frailty Index ===\n")

# 提取随访个体
follow <- ind %>% filter(ID %in% base$ID)

# r4 FI items (Wave 4 ≈ 2018, 7-year follow-up)
r4_fi_items <- c("r4dressa", "r4batha", "r4eata", "r4beda", "r4toilta",
                 "r4shopa", "r4mealsa", "r4medsa", "r4moneya",
                 "r4hibpe", "r4diabe", "r4hearte", "r4stroke", "r4lunge", "r4arthre")

existing_r4 <- intersect(r4_fi_items, names(follow))
cat(sprintf("r4 FI items found: %d / %d\n", length(existing_r4), length(r4_fi_items)))

# 检查 r4cesd10
has_r4cesd <- "r4cesd10" %in% names(follow)
cat(sprintf("r4cesd10 available: %s\n", has_r4cesd))

# 构建随访 FI
fi_mat <- as.data.frame(follow[, existing_r4])
for (v in names(fi_mat)) {
  x <- as.numeric(fi_mat[[v]])
  # ADL/IADL (1-4: 1=no difficulty, 4=cannot do): deficit if >= 2
  # Chronic (1=yes, 0=no): deficit if == 1
  if (v %in% c("r4dressa", "r4batha", "r4eata", "r4beda", "r4toilta",
               "r4shopa", "r4mealsa", "r4medsa", "r4moneya")) {
    fi_mat[[v]] <- ifelse(is.na(x), NA, ifelse(x >= 2, 1, 0))
  } else {
    fi_mat[[v]] <- ifelse(is.na(x), NA, ifelse(x == 1, 1, 0))
  }
}

# Add CES-D if available
if (has_r4cesd) {
  cesd_val <- as.numeric(follow[["r4cesd10"]])
  fi_mat$cesd_deficit <- ifelse(is.na(cesd_val), NA, pmin(cesd_val / 30, 1))
}

# 计算 FI
fi_items_all <- names(fi_mat)
fi_row <- rowMeans(fi_mat, na.rm = TRUE)
n_fi_items <- rowSums(!is.na(fi_mat))

follow$fi_w4_100 <- fi_row * 100
follow$n_fi_w4 <- n_fi_items
follow$frailty_w4 <- ifelse(!is.na(follow$fi_w4_100) & follow$fi_w4_100 >= 25 & follow$n_fi_w4 >= 10, 1L, 0L)

cat(sprintf("Follow-up FI: mean=%.1f, frailty=%.1f%% (n=%d)\n",
    mean(follow$fi_w4_100, na.rm = TRUE),
    mean(follow$frailty_w4, na.rm = TRUE) * 100,
    sum(!is.na(follow$frailty_w4))))

# 合并到基线数据
surv_data <- base %>%
  left_join(follow %>% select(ID, fi_w4_100, frailty_w4, n_fi_w4), by = "ID") %>%
  mutate(
    event = ifelse(!is.na(frailty_w4), frailty_w4, NA_integer_),
    followup = 7  # 2011 → 2018
  ) %>%
  filter(!is.na(event))

cat(sprintf("Survival dataset: %d, events: %d (%.1f%%)\n",
    nrow(surv_data), sum(surv_data$event), mean(surv_data$event) * 100))

# ---- 构建协变量 ----
surv_data <- surv_data %>%
  mutate(
    age = as.numeric(age),
    male = ifelse(as.numeric(sex) == 1, 1L, 0L),
    education = as.numeric(education),
    married = ifelse(as.numeric(married) == 1, 1L, 0L),
    smoking = ifelse(as.numeric(smoking) > 0, 1L, 0L),
    drinking = ifelse(as.numeric(drinking) > 0, 1L, 0L),
    bmi = as.numeric(bmi),
    hypertension = ifelse(as.numeric(hypertension) == 1, 1L, 0L),
    diabetes = ifelse(as.numeric(diabetes) == 1, 1L, 0L)
  )

base_covars <- c("age", "male", "education", "married", "smoking", "drinking", "bmi", "work")

# work from h1rural or individual data
# Check if work status exists in cleaned data
if ("work" %in% names(surv_data)) {
  surv_data$work <- ifelse(as.numeric(surv_data$work) == 1, 1L, 0L)
} else {
  # From individual data
  work_vals <- as.numeric(ind$r1work[match(surv_data$ID, ind$ID)])
  surv_data$work <- ifelse(work_vals == 1, 1L, 0L)
}

# Complete cases
surv_complete <- surv_data %>%
  filter(complete.cases(select(., all_of(c("urban_score", "event", "followup", base_covars)))))

cat(sprintf("Complete cases: %d\n", nrow(surv_complete)))
cat(sprintf("Urban_score: mean=%.3f, range=[%.3f, %.3f]\n",
    mean(surv_complete$urban_score),
    min(surv_complete$urban_score),
    max(surv_complete$urban_score)))

saveRDS(surv_complete, file.path(PROC, "survival_analysis.rds"))
cat("✅ Survival data saved\n")

# Save for Table 1
dir.create(file.path(OUT_BASE, "descriptive", "output"), recursive = TRUE, showWarnings = FALSE)
write_csv(surv_complete %>%
    select(urban_score, age, male, education, married, smoking, drinking, bmi, work, event),
  file.path(OUT_BASE, "descriptive", "output", "analysis_sample.csv"))
cat("✅ Analysis sample saved for Table 1\n")

# ============================================================
# TASK 3: Linear Cox
# ============================================================
cat("\n=== Task 3: Linear Cox Regression ===\n")

dir.create(file.path(OUT_BASE, "cox", "output"), recursive = TRUE, showWarnings = FALSE)
sink(file.path(OUT_BASE, "cox", "logs", "cox_linear.log"), split = TRUE)

f_cox <- as.formula(paste0("Surv(followup, event) ~ urban_score + ", paste(base_covars, collapse = " + ")))
fit_cox <- coxph(f_cox, data = surv_complete)
cat("=== Linear Cox Regression ===\n")
print(summary(fit_cox))

cox_res <- extract_cox_hr(fit_cox)
write_csv(cox_res, file.path(OUT_BASE, "cox", "output", "cox_linear_results.csv"))
cat(sprintf("\nurban_score HR = %.3f (%.3f-%.3f), p = %.4f\n",
    cox_res$HR[cox_res$term == "urban_score"],
    cox_res$lower[cox_res$term == "urban_score"],
    cox_res$upper[cox_res$term == "urban_score"],
    cox_res$p[cox_res$term == "urban_score"]))
sink()

# ============================================================
# TASK 4: RCS
# ============================================================
cat("\n=== Task 4: RCS Analysis ===\n")

dir.create(file.path(OUT_BASE, "rcs", "output"), recursive = TRUE, showWarnings = FALSE)
sink(file.path(OUT_BASE, "rcs", "logs", "rcs.log"), split = TRUE)

dd <- datadist(surv_complete %>% select(urban_score, all_of(base_covars)))
options(datadist = "dd")

f_rcs <- as.formula(paste0("Surv(followup, event) ~ rcs(urban_score, 4) + ", paste(base_covars, collapse = " + ")))
fit_rcs <- cph(f_rcs, data = surv_complete, x = TRUE, y = TRUE, surv = TRUE)

rcs_anova <- anova(fit_rcs)
cat("=== RCS ANOVA ===\n")
print(rcs_anova)
write.csv(as.data.frame(rcs_anova), file.path(OUT_BASE, "rcs", "output", "rcs_anova.csv"))

# P for non-linearity
nl_test <- rcs_anova[" Nonlinear", ]
p_nl <- if (!is.null(nl_test) && length(nl_test) > 0) nl_test["P"] else NA
cat(sprintf("\nP for non-linearity: %s\n", ifelse(is.na(p_nl), "NA", sprintf("%.4f", p_nl))))

# RCS plot
pred_rcs <- Predict(fit_rcs, urban_score, fun = exp, conf.int = 0.95)
p_rcs <- ggplot(pred_rcs, aes(x = urban_score, y = yhat)) +
  geom_line(linewidth = 1, color = "#2563eb") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill = "#2563eb") +
  geom_hline(yintercept = 1, linetype = 2, color = "red") +
  labs(x = "Urbanization score", y = "Hazard Ratio for frailty",
       title = sprintf("RCS: Urbanization and Frailty (p-nonlin=%s)",
                       ifelse(is.na(p_nl), "NA", sprintf("%.4f", p_nl)))) +
  theme_bw()
ggsave(file.path(OUT_BASE, "rcs", "output", "rcs_plot.png"), p_rcs, width = 7, height = 5, dpi = 300)
cat("RCS plot saved\n")
sink()

# ============================================================
# TASK 5: Cutpoint Search
# ============================================================
cat("\n=== Task 5: Cutpoint Search ===\n")

sink(file.path(OUT_BASE, "rcs", "logs", "cutpoint.log"), split = TRUE)

cut_search <- search_cutpoint(surv_complete, "urban_score", "followup", "event", base_covars, by = 0.02)
write_csv(cut_search, file.path(OUT_BASE, "rcs", "output", "cutpoint_search.csv"))
best_cut <- cut_search$cut[1]
cat(sprintf("Optimal cutpoint: %.3f (AIC=%.1f)\n", best_cut, cut_search$AIC[1]))

# Plot cutpoint search
p_cut <- ggplot(cut_search, aes(x = cut, y = AIC)) +
  geom_line(color = "#2563eb") +
  geom_vline(xintercept = best_cut, linetype = 2, color = "red") +
  labs(x = "Cutpoint", y = "AIC",
       title = sprintf("Cutpoint search: optimal at %.3f", best_cut)) +
  theme_bw()
ggsave(file.path(OUT_BASE, "rcs", "output", "cutpoint_plot.png"), p_cut, width = 7, height = 4, dpi = 300)
sink()

# ============================================================
# TASK 6: Segmented Cox
# ============================================================
cat("\n=== Task 6: Segmented Cox Regression ===\n")

dir.create(file.path(OUT_BASE, "segmented", "output"), recursive = TRUE, showWarnings = FALSE)
sink(file.path(OUT_BASE, "segmented", "logs", "segmented_cox.log"), split = TRUE)

# 使用文献中的 0.3 作为拐点（即使最优拐点略有不同，便于比较）
cutpoint <- 0.30
# 也尝试数据驱动的最优拐点
cutpoint_data <- best_cut

surv_complete <- surv_complete %>%
  mutate(
    urban_pct = percent_rank(urban_score) * 10,
    urban_group = ifelse(urban_score < cutpoint, "<0.3", ">=0.3")
  )

dat_low  <- surv_complete %>% filter(urban_score < cutpoint)
dat_high <- surv_complete %>% filter(urban_score >= cutpoint)

cat(sprintf("Low urban (<%.1f): %d, events: %d (%.1f%%)\n",
    cutpoint, nrow(dat_low), sum(dat_low$event), mean(dat_low$event) * 100))
cat(sprintf("High urban (>=%.1f): %d, events: %d (%.1f%%)\n",
    cutpoint, nrow(dat_high), sum(dat_high$event), mean(dat_high$event) * 100))

# 分段 Cox — per 10-percentile increase
cat("\n--- Low urbanization segment ---\n")
fit_low <- coxph(Surv(followup, event) ~ urban_pct + age + male + education + married +
                   smoking + drinking + bmi + work, data = dat_low)
print(extract_cox_hr(fit_low))
write_csv(extract_cox_hr(fit_low), file.path(OUT_BASE, "segmented", "output", "segmented_cox_low.csv"))

cat("\n--- High urbanization segment ---\n")
fit_high <- coxph(Surv(followup, event) ~ urban_pct + age + male + education + married +
                    smoking + drinking + bmi + work, data = dat_high)
print(extract_cox_hr(fit_high))
write_csv(extract_cox_hr(fit_high), file.path(OUT_BASE, "segmented", "output", "segmented_cox_high.csv"))

# 标准化 urban_score (per SD increase)
cat("\n--- Low segment: per SD increase ---\n")
fit_low_sd <- update(fit_low, . ~ . - urban_pct + scale(urban_score))
print(extract_cox_hr(fit_low_sd))

cat("\n--- High segment: per SD increase ---\n")
fit_high_sd <- update(fit_high, . ~ . - urban_pct + scale(urban_score))
print(extract_cox_hr(fit_high_sd))

sink()

# ============================================================
# TASK 7: Subgroup Analyses
# ============================================================
cat("\n=== Task 7: Subgroup Analyses ===\n")

dir.create(file.path(OUT_BASE, "subgroup", "output"), recursive = TRUE, showWarnings = FALSE)
sink(file.path(OUT_BASE, "subgroup", "logs", "subgroup.log"), split = TRUE)

run_subgroup <- function(data, subgroup_var, subgroup_label, covars, cutpoint) {
  data <- data %>% filter(!is.na(.data[[subgroup_var]]))
  groups <- unique(data[[subgroup_var]])

  results <- data.frame()
  for (g in groups) {
    sub <- data %>% filter(.data[[subgroup_var]] == g)
    for (segment in c("low", "high")) {
      if (segment == "low") sub_seg <- sub %>% filter(urban_score < cutpoint)
      else sub_seg <- sub %>% filter(urban_score >= cutpoint)

      if (nrow(sub_seg) < 50 || sum(sub_seg$event) < 10) next

      covars_sub <- setdiff(covars, subgroup_var)
      f <- as.formula(paste0("Surv(followup, event) ~ urban_pct + ", paste(covars_sub, collapse = " + ")))
      fit <- try(coxph(f, data = sub_seg), silent = TRUE)
      if (inherits(fit, "try-error")) next

      res <- extract_cox_hr(fit)
      urban_row <- res[grep("urban", res$term), ]
      results <- rbind(results, data.frame(
        subgroup = subgroup_label,
        level = g,
        segment = segment,
        n = nrow(sub_seg),
        events = sum(sub_seg$event),
        HR = urban_row$HR,
        lower = urban_row$lower,
        upper = urban_row$upper,
        p = urban_row$p
      ))
    }
  }
  results
}

subgroup_results <- rbind(
  run_subgroup(surv_complete, "male", "Sex", base_covars, cutpoint),
  run_subgroup(surv_complete %>% mutate(age_group = ifelse(age < 60, "<60", ">=60")),
               "age_group", "Age group", base_covars, cutpoint),
  run_subgroup(surv_complete, "work", "Work status", base_covars, cutpoint)
)

cat("=== Subgroup Results ===\n")
print(subgroup_results)
write_csv(subgroup_results, file.path(OUT_BASE, "subgroup", "output", "subgroup_results.csv"))

# Forest plot
if (nrow(subgroup_results) > 0) {
  p_forest <- ggplot(subgroup_results, aes(x = HR, y = paste(subgroup, level, segment, sep = " | "))) +
    geom_point(size = 2) +
    geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.2) +
    geom_vline(xintercept = 1, linetype = 2, color = "red") +
    scale_x_log10() +
    labs(x = "HR (95% CI)", y = NULL, title = "Subgroup Analysis") +
    theme_bw()
  ggsave(file.path(OUT_BASE, "subgroup", "output", "forest_plot.png"), p_forest, width = 8, height = 5, dpi = 300)
}
sink()

# ============================================================
# TASK 8: LASSO
# ============================================================
cat("\n=== Task 8: LASSO Selection ===\n")

dir.create(file.path(OUT_BASE, "lasso", "output"), recursive = TRUE, showWarnings = FALSE)
sink(file.path(OUT_BASE, "lasso", "logs", "lasso.log"), split = TRUE)

# Get urbanization component variables from community data
comm <- read_dta(file.path(RAW, "community_2011.dta"))
urban_vars <- c("jc001", "jc002", "jc006", "jd001", "jd002", "jd003", "jd009",
                "jb003", "jf001s1", "jf002_1_", "ja003_1", "ja011", "ja014", "jb001")

# Map community vars to individuals (via city_code = first 4 digits of communityID)
comm$city_code <- substr(comm$communityID, 1, 4)
city_vars <- comm %>%
  group_by(city_code) %>%
  summarise(across(all_of(urban_vars), ~ mean(as.numeric(.), na.rm = TRUE)), .groups = "drop")

# Merge to survival data
ind_city <- ind %>% filter(ID %in% surv_complete$ID)
ind_city$city_code <- substr(ind_city$communityID, 1, 4)

lasso_dat <- surv_complete %>%
  select(ID, urban_score, event, all_of(base_covars)) %>%
  left_join(ind_city %>% select(ID, city_code), by = "ID") %>%
  left_join(city_vars, by = "city_code") %>%
  filter(complete.cases(event))

# Replace remaining NAs with 0 for LASSO
for (v in urban_vars) {
  lasso_dat[[v]][is.na(lasso_dat[[v]])] <- 0
}

run_lasso <- function(data, label) {
  if (nrow(data) < 50 || sum(data$event) < 10) {
    cat(sprintf("\n%s: insufficient sample\n", label))
    return(data.frame(variable = character(), coef = numeric(), group = character()))
  }

  x <- as.matrix(data[, urban_vars])
  y <- data$event

  cv_fit <- cv.glmnet(x, y, family = "binomial", alpha = 1, nfolds = min(10, sum(y)))
  c <- as.matrix(coef(cv_fit, s = "lambda.min"))
  selected <- c[c[, 1] != 0 & rownames(c) != "(Intercept)", , drop = FALSE]

  if (nrow(selected) == 0) {
    cat(sprintf("\n%s: no variables selected\n", label))
    return(data.frame(variable = character(), coef = numeric(), group = character()))
  }

  cat(sprintf("\n--- %s ---\n", label))
  print(selected)
  data.frame(variable = rownames(selected), coef = selected[, 1], group = label)
}

lasso_low  <- run_lasso(lasso_dat %>% filter(urban_score < cutpoint), "Low urbanization")
lasso_high <- run_lasso(lasso_dat %>% filter(urban_score >= cutpoint), "High urbanization")

lasso_all <- rbind(lasso_low, lasso_high)
if (nrow(lasso_all) > 0) {
  write_csv(lasso_all, file.path(OUT_BASE, "lasso", "output", "lasso_coefficients.csv"))

  p_lasso <- ggplot(lasso_all, aes(x = reorder(variable, coef), y = coef, fill = group)) +
    geom_col(position = "dodge") +
    coord_flip() +
    labs(x = NULL, y = "LASSO coefficient", title = "Selected urbanization components by segment") +
    theme_bw()
  ggsave(file.path(OUT_BASE, "lasso", "output", "lasso_plot.png"), p_lasso, width = 8, height = 5, dpi = 300)
  cat("\nLASSO plot saved\n")
}
sink()

# ============================================================
# TASK 9: Sensitivity
# ============================================================
cat("\n=== Task 9: Sensitivity Analyses ===\n")

dir.create(file.path(OUT_BASE, "sensitivity", "output"), recursive = TRUE, showWarnings = FALSE)
sink(file.path(OUT_BASE, "sensitivity", "logs", "sensitivity.log"), split = TRUE)

# Sensitivity 1: FI ≥ 30 instead of ≥ 25
follow$frailty_w4_30 <- ifelse(!is.na(follow$fi_w4_100) & follow$fi_w4_100 >= 30 & follow$n_fi_w4 >= 10, 1L, 0L)
sens1 <- surv_complete %>%
  left_join(follow %>% select(ID, frailty_w4_30), by = "ID") %>%
  filter(!is.na(frailty_w4_30)) %>%
  mutate(event_sens = frailty_w4_30)

f_sens <- as.formula(paste0("Surv(followup, event_sens) ~ urban_pct + ", paste(base_covars, collapse = " + ")))
cat("--- Sensitivity 1: FI ≥ 30 ---\n")
cat(sprintf("Sample: %d, events: %d\n", nrow(sens1), sum(sens1$event_sens)))

# Low/high for sens1
sens_low <- sens1 %>% filter(urban_score < cutpoint)
sens_high <- sens1 %>% filter(urban_score >= cutpoint)
if (nrow(sens_low) > 50) fit_s1_low <- coxph(f_sens, data = sens_low)
if (nrow(sens_high) > 50) fit_s1_high <- coxph(f_sens, data = sens_high)

sens_results <- rbind(
  data.frame(analysis = "Sensitivity: FI>=30", segment = "Low",
             extract_cox_hr(fit_s1_low)[grep("urban", extract_cox_hr(fit_s1_low)$term), ]),
  data.frame(analysis = "Sensitivity: FI>=30", segment = "High",
             extract_cox_hr(fit_s1_high)[grep("urban", extract_cox_hr(fit_s1_high)$term), ])
)
print(sens_results)

# Sensitivity 2: Primary analysis result
sens_results <- rbind(sens_results,
  data.frame(analysis = "Primary", segment = "Low",
             extract_cox_hr(fit_low)[grep("urban", extract_cox_hr(fit_low)$term), ]),
  data.frame(analysis = "Primary", segment = "High",
             extract_cox_hr(fit_high)[grep("urban", extract_cox_hr(fit_high)$term), ])
)

write_csv(sens_results, file.path(OUT_BASE, "sensitivity", "output", "sensitivity_results.csv"))
cat("\nSensitivity results saved\n")
sink()

# ============================================================
# SUMMARY
# ============================================================
cat("\n==============================\n")
cat("ANALYSIS COMPLETE\n")
cat("==============================\n")
cat(sprintf("Sample size: %d\n", nrow(surv_complete)))
cat(sprintf("Events: %d (%.1f%%)\n", sum(surv_complete$event), mean(surv_complete$event) * 100))
cat(sprintf("Urban score: mean=%.3f, range=[%.3f, %.3f]\n",
    mean(surv_complete$urban_score), min(surv_complete$urban_score), max(surv_complete$urban_score)))
cat(sprintf("Cutpoint: %.3f\n", cutpoint))
cat(sprintf("P non-linearity: %s\n", ifelse(is.na(p_nl), "NA", sprintf("%.4f", p_nl))))
cat(sprintf("Low segment HR (per 10%%): %.3f (%.3f-%.3f)\n",
    extract_cox_hr(fit_low)$HR[grep("urban", extract_cox_hr(fit_low)$term)],
    extract_cox_hr(fit_low)$lower[grep("urban", extract_cox_hr(fit_low)$term)],
    extract_cox_hr(fit_low)$upper[grep("urban", extract_cox_hr(fit_low)$term)]))
cat(sprintf("High segment HR (per 10%%): %.3f (%.3f-%.3f)\n",
    extract_cox_hr(fit_high)$HR[grep("urban", extract_cox_hr(fit_high)$term)],
    extract_cox_hr(fit_high)$lower[grep("urban", extract_cox_hr(fit_high)$term)],
    extract_cox_hr(fit_high)$upper[grep("urban", extract_cox_hr(fit_high)$term)]))
cat("==============================\n")
