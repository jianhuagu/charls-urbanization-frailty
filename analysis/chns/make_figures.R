library(survival); library(rms); library(ggplot2); library(dplyr); library(readr); library(patchwork)
library(gridExtra); library(grid)

OUT <- "D:/project/project0/01/20260525/analysis/chns/output"
dat <- read_csv(file.path(OUT, "analysis_data.csv"), show_col_types = FALSE)

# ====== Theme ======
theme_pub <- theme_classic(base_size = 12) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 13),
        plot.subtitle = element_text(hjust = 0.5, size = 10, color = "grey40"),
        axis.title = element_text(size = 11),
        axis.text = element_text(size = 10),
        legend.position = "bottom",
        strip.background = element_rect(fill = "grey95", color = NA),
        panel.border = element_rect(color = "grey70", fill = NA, size = 0.5))

# ====== Color ======
col_blue <- "#2563eb"
col_red <- "#d32f2f"
col_green <- "#16a34a"
col_orange <- "#ea580c"

# ====== FIGURE 1: RCS Curve ======
cat("=== Figure 1: RCS ===\n")

dd <- datadist(dat %>% select(urban_score, age, male, edu, bmi, smoking, drinking, stratum) %>% as.data.frame())
options(datadist = "dd")

fit_rcs <- cph(Surv(followup, event) ~ rcs(urban_score, 4) + age + male + edu + bmi + smoking + drinking + stratum,
               data = dat, x = TRUE, y = TRUE)
a <- anova(fit_rcs)
p_nl <- if (any(grepl("onlinear", rownames(a)))) sprintf("%.4f", a[grep("onlinear", rownames(a))[1], "P"]) else "NA"

pred <- as.data.frame(Predict(fit_rcs, urban_score, fun = exp, conf.int = 0.95))

# Histogram data for bottom
h <- hist(dat$urban_score, breaks = 30, plot = FALSE)
hist_df <- data.frame(x = h$mids, count = h$counts)

p_rcs <- ggplot(pred, aes(x = urban_score, y = yhat)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = col_red, size = 0.6) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill = col_blue) +
  geom_line(size = 1.2, color = col_blue) +
  scale_x_continuous(breaks = seq(0.3, 1.1, 0.2), limits = c(0.25, 1.1)) +
  scale_y_log10(breaks = c(0.25, 0.5, 0.75, 1.0, 1.5, 2.0, 3.0),
                labels = c("0.25", "0.5", "0.75", "1.0", "1.5", "2.0", "3.0")) +
  labs(x = "Urbanization Score", y = "Hazard Ratio for Hypertension (95% CI)",
       title = "A",
       subtitle = paste0("Restricted cubic spline (4 knots)\nP for non-linearity = ", p_nl)) +
  theme_pub +
  coord_cartesian(ylim = c(0.25, 3.0))

# Add histogram inset
library(patchwork)
p_hist <- ggplot(hist_df, aes(x = x, y = count)) +
  geom_bar(stat = "identity", fill = "grey70", color = "grey50", width = 0.02) +
  scale_x_continuous(limits = c(0.25, 1.1)) +
  labs(x = NULL, y = "N") +
  theme_minimal(base_size = 8) +
  theme(panel.grid = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank())

p_fig1 <- p_rcs + inset_element(p_hist, 0.15, 0.65, 0.55, 0.95)
ggsave(file.path(OUT, "Figure1_RCS.png"), p_fig1, width = 7, height = 6, dpi = 400)
cat("✅ Figure 1 saved\n")

# ====== FIGURE 2: Forest Plot of Model Comparison ======
cat("=== Figure 2: Forest Plot ===\n")

models <- data.frame(
  model = c("M1: Age+Sex+Edu+BMI",
            "M2: +Smoking+Drinking",
            "M3: +Stratum (Urban/Rural)",
            "M4: Per SD increase"),
  HR = c(0.619, 0.624, 1.034, 1.007),
  lower = c(0.388, 0.391, 0.544, 0.888),
  upper = c(0.988, 0.998, 1.968, 1.141),
  p = c(0.044, 0.049, 0.919, 0.919),
  stringsAsFactors = FALSE
)

models <- models %>%
  mutate(label = paste0(sprintf("%.3f", HR), " (", sprintf("%.3f", lower), "-", sprintf("%.3f", upper), ")"))
models$x_label <- nrow(models):1

p_forest <- ggplot(models, aes(x = HR, y = x_label)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = col_red, size = 0.5) +
  geom_errorbarh(aes(xmin = lower, xmax = upper, color = p < 0.05), height = 0.15, size = 1) +
  geom_point(aes(color = p < 0.05), size = 3.5) +
  geom_text(aes(label = label), hjust = -0.1, size = 3.2, color = "grey30") +
  scale_color_manual(values = c("TRUE" = col_blue, "FALSE" = "grey60"), guide = "none") +
  scale_y_continuous(breaks = models$x_label, labels = models$model) +
  scale_x_log10(breaks = c(0.25, 0.5, 1.0, 2.0), limits = c(0.2, 2.8)) +
  labs(x = "Hazard Ratio (95% CI)", y = NULL,
       title = "B",
       subtitle = "Comparison of Cox regression models") +
  theme_pub +
  theme(axis.text.y = element_text(size = 9, hjust = 1))

p_fig2 <- p_forest
ggsave(file.path(OUT, "Figure2_Forest.png"), p_fig2, width = 7, height = 4, dpi = 400)
cat("✅ Figure 2 saved\n")

# ====== FIGURE 3: Subgroup by Stratum ======
cat("=== Figure 3: Stratum Subgroup ===\n")

run_subgroup_cox <- function(data, var, level_name, covars) {
  d <- data %>% filter(.data[[var]] == level_name)
  if (nrow(d) < 50 || sum(d$event) < 5) return(NULL)
  f <- as.formula(paste0("Surv(followup, event) ~ urban_score + ",
                          paste(covars[!covars %in% var], collapse = " + ")))
  fit <- try(coxph(f, data = d), silent = TRUE)
  if (inherits(fit, "try-error")) return(NULL)
  s <- summary(fit)
  data.frame(
    subgroup = level_name,
    n = nrow(d), events = sum(d$event),
    HR = s$conf.int[1, 1],
    lower = s$conf.int[1, 3],
    upper = s$conf.int[1, 4],
    p = s$coefficients[1, 5]
  )
}

covars_full <- c("age", "male", "edu", "bmi", "smoking", "drinking")
subgroups <- data.frame()

for (s_val in c(1, 2, 3, 4)) {
  res <- run_subgroup_cox(dat, "stratum", s_val, covars_full)
  if (!is.null(res)) subgroups <- rbind(subgroups, res)
}

# Label strata
stratum_labels <- c("1" = "City center", "2" = "Suburban", "3" = "Town", "4" = "Rural village")
subgroups$label <- stratum_labels[as.character(subgroups$subgroup)]
subgroups <- subgroups %>% mutate(x_label = nrow(subgroups):1)

p_strat <- ggplot(subgroups, aes(x = HR, y = x_label)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = col_red, size = 0.5) +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.15, size = 1, color = col_blue) +
  geom_point(size = 3.5, color = col_blue) +
  geom_text(aes(label = label), x = 2.0, hjust = 0, size = 3.8, color = "grey30") +
  geom_text(aes(label = paste0(sprintf("%.2f", HR), " (", sprintf("%.2f", lower), "-", sprintf("%.2f", upper), ")")),
            hjust = -0.1, size = 3, color = "grey40") +
  scale_y_continuous(breaks = subgroups$x_label, labels = subgroups$label) +
  scale_x_log10(breaks = c(0.25, 0.5, 1.0, 2.0, 4.0), limits = c(0.15, 5.0)) +
  labs(x = "HR for Hypertension per Unit Urbanization (95% CI)", y = NULL,
       title = "C", subtitle = "Urbanization effect by residential stratum") +
  theme_pub

p_fig3 <- p_strat
ggsave(file.path(OUT, "Figure3_Stratum.png"), p_fig3, width = 7, height = 4, dpi = 400)
cat("✅ Figure 3 saved\n")

# ====== FIGURE 4: Composite ======
cat("=== Figure 4: Composite ===\n")
p_composite <- (p_rcs | plot_spacer()) / (p_forest | p_strat) +
  plot_layout(heights = c(1.2, 1)) +
  plot_annotation(title = "CHNS: Urbanization and Hypertension (2009-2011)",
                  subtitle = paste0("N = ", nrow(dat), " | Events = ", sum(dat$event),
                                   " (", sprintf("%.1f%%", mean(dat$event)*100), ")"),
                  theme = theme(plot.title = element_text(hjust = 0.5, face = "bold"),
                                plot.subtitle = element_text(hjust = 0.5, color = "grey50")))
ggsave(file.path(OUT, "Figure4_Composite.png"), p_composite, width = 14, height = 10, dpi = 400)
cat("✅ Figure 4 saved\n")

cat("\n===== ALL FIGURES GENERATED =====\n")
cat("Output directory:", OUT, "\n")
for (f in list.files(OUT, pattern = "Figure.*\\.png$")) {
  sz <- file.info(file.path(OUT, f))$size
  cat(sprintf("  %s (%d KB)\n", f, round(sz/1024)))
}
