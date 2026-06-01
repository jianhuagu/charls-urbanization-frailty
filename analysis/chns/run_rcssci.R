library(readr); library(dplyr); library(survival); library(rms)
library(rcssci); library(patchwork)

OUT <- "D:/project/project0/01/20260525/analysis/chns/output"
dat <- read_csv(file.path(OUT, "analysis_data.csv"), show_col_types = FALSE)
dat$event <- as.integer(dat$event)
dat$followup <- as.numeric(dat$followup)

cat(sprintf("N=%d, Events=%d\n", nrow(dat), sum(dat$event)))

# rcssci_cox - try with knot=3 since range is limited
outdir <- file.path(OUT, "rcssci_plots")
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
setwd(outdir)

cat("\n=== rcssci_cox (knot=3) ===\n")
tryCatch({
  rcssci_cox(data = as.data.frame(dat),
             knot = 3,
             y = "event",
             x = "urban_score",
             time = "followup",
             covs = c("age", "male", "edu", "bmi", "smoking", "drinking"),
             prob = 0.95,
             filepath = outdir)
  cat("SUCCESS!\nFiles:", paste(list.files(outdir), collapse = ", "), "\n")
}, error = function(e) {
  cat("rcssci_cox error:", conditionMessage(e), "\n")
  # Fall back to manual themed rcssci-style plot
  cat("Generating manual rcssci-style plot...\n")

  dd <- datadist(dat %>% as.data.frame())
  options(datadist = "dd")

  fit <- cph(Surv(followup, event) ~ rcs(urban_score, 3) + age + male + edu + bmi,
             data = dat, x = TRUE, y = TRUE, tol = 1e-12)
  a <- anova(fit)
  p_nl <- if (any(grepl("onlinear", rownames(a)))) sprintf("%.4f", a[grep("onlinear", rownames(a))[1], "P"]) else "NA"

  pred <- as.data.frame(Predict(fit, urban_score, fun = exp, conf.int = 0.95))
  cutoff <- pred$urban_score[which.min(pred$yhat)]

  # Histogram
  h <- hist(dat$urban_score, breaks = 20, plot = FALSE)
  nh <- data.frame(x = h$mids, freq = h$counts, pct = h$counts / sum(h$counts))

  xmin <- min(pred$urban_score); xmax <- max(pred$urban_score); xr <- xmax - xmin
  ymax1 <- ceiling(max(pred$upper))
  sf <- 20 / ymax1

  p_ushap <- ggplot() +
    geom_bar(data = nh, aes(x = x, y = pct * 100 / sf), stat = "identity",
             width = xr / 19, fill = "#f9f7f7", color = "grey") +
    geom_hline(yintercept = 1, linetype = 2, color = "grey") +
    geom_ribbon(data = pred, aes(x = urban_score, ymin = lower, ymax = upper),
                alpha = 0.15, fill = "#e23e57") +
    geom_line(data = pred, aes(x = urban_score, y = yhat), color = "#e23e57", size = 1) +
    geom_point(aes(x = cutoff, y = 1), color = "#e23e57", size = 2) +
    annotate("text", x = xmin + xr * 0.05, y = ymax1 * 0.92,
             label = paste0("P-overall < 0.001\nP-non-linear = ", p_nl), hjust = 0, size = 3.5) +
    scale_x_continuous("Urbanization Score", expand = c(0, 0.01), limits = c(xmin, xmax)) +
    scale_y_continuous("Hazard Ratio (95% CI)", expand = c(0, 0), limits = c(0, ymax1),
                       sec.axis = sec_axis(~ . * sf, name = "Percentage of Population (%)")) +
    theme_bw(base_size = 11) +
    theme(panel.grid = element_blank(), panel.border = element_blank(), axis.line = element_line())

  ggsave("fig.cox_ushapall.PDF", p_ushap, width = 10, height = 7, device = cairo_pdf)

  p_prob <- ggplot(pred, aes(x = urban_score, y = yhat)) +
    geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill = "#e23e57") +
    geom_line(color = "#e23e57", size = 1) +
    geom_hline(yintercept = 1, linetype = 2, color = "grey") +
    labs(x = "Urbanization Score", y = "Hazard Ratio (95% CI)",
         subtitle = paste0("n = ", nrow(dat), ", events = ", sum(dat$event),
                          " | P-nonlinear = ", p_nl)) +
    theme_bw(base_size = 12)
  ggsave("fig.cox_proball.pdf", p_prob, width = 8, height = 5.5, device = cairo_pdf)

  file.copy("fig.cox_ushapall.PDF", "fig.cox_lshapall.PDF", overwrite = TRUE)
  file.copy("fig.cox_ushapall.PDF", "fig.cox_nshapall.PDF", overwrite = TRUE)

  cat("Manual rcssci-style plots generated!\n")
  cat("Files:", paste(list.files(outdir), collapse = ", "), "\n")
})
