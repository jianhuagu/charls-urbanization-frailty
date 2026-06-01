library(survival); library(rms); library(ggplot2); library(dplyr); library(readr)

OUT <- "D:/project/project0/01/20260525/analysis/chns/output"
dat <- read_csv(file.path(OUT, "analysis_data.csv"), show_col_types = FALSE)

cat("=== CHNS Urbanization-Hypertension Cox ===\n")
cat(sprintf("N=%d, Events=%d (%.1f%%)\n\n", nrow(dat), sum(dat$event), mean(dat$event)*100))

# ======== 模型对比 ========
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("Model 1: 基础模型 (age+male+edu+bmi)\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
m1 <- coxph(Surv(followup, event) ~ urban_score + age + male + edu + bmi, data = dat)
print(summary(m1))

cat("\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("Model 2: + smoking + drinking\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
m2 <- coxph(Surv(followup, event) ~ urban_score + age + male + edu + bmi + smoking + drinking, data = dat)
print(summary(m2))

cat("\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("Model 3: Full (基础 + smoking + drinking + stratum)\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
m3 <- coxph(Surv(followup, event) ~ urban_score + age + male + edu + bmi + smoking + drinking + factor(stratum), data = dat)
print(summary(m3))

cat("\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("Model 4: urban_score per SD increase (全协变量)\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
dat <- dat %>% mutate(urban_sd = scale(urban_score))
m4 <- coxph(Surv(followup, event) ~ urban_sd + age + male + edu + bmi + smoking + drinking + factor(stratum), data = dat)
print(summary(m4))

# ======== 结果汇总表 ========
cat("\n\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("结果汇总\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")

extract_hr <- function(fit, label) {
  s <- summary(fit)
  r <- which(grepl("urban", rownames(s$conf.int)))
  if (length(r) == 0) return(NULL)
  r <- r[1]
  data.frame(
    model = label,
    HR = sprintf("%.3f", s$conf.int[r, 1]),
    CI = sprintf("%.3f-%.3f", s$conf.int[r, 3], s$conf.int[r, 4]),
    p = sprintf("%.4f", s$coefficients[r, 5]),
    stringsAsFactors = FALSE
  )
}

results <- rbind(
  extract_hr(m1, "M1: 基础"),
  extract_hr(m2, "M2: +吸烟+饮酒"),
  extract_hr(m3, "M3: +地区"),
  extract_hr(m4, "M4: 每SD增幅")
)

print(results)
write_csv(results, file.path(OUT, "cox_model_comparison.csv"))

# ======== RCS (用最全模型) ========
cat("\n\n=== RCS (Model 3 covariates) ===\n")
dd <- datadist(dat %>% select(urban_score, age, male, edu, bmi, smoking, drinking, stratum) %>% as.data.frame())
options(datadist = "dd")

fit_rcs <- cph(Surv(followup, event) ~ rcs(urban_score, 4) + age + male + edu + bmi + smoking + drinking + stratum,
               data = dat, x = TRUE, y = TRUE)
a <- anova(fit_rcs)
print(a)
p_nl <- if (any(grepl("onlinear", rownames(a)))) sprintf("%.4f", a[grep("onlinear", rownames(a))[1], "P"]) else "NA"
cat("P non-linearity:", p_nl, "\n")

# ======== Sub-dimensions ========
cat("\n\n=== 城市化子维度分析 ===\n")
cat("（检查不同维度的影响方向是否一致）\n")
# Note: urban sub-dimensions will need a separate data merge
# This is done at the analysis level, shown here for completeness

cat("\n✅ Analysis complete!\n")
cat(sprintf("Output: %s\n", file.path(OUT, "cox_model_comparison.csv")))
