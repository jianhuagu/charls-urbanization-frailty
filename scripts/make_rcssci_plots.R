library(haven); library(dplyr); library(rms); library(ggplot2); library(survival); library(patchwork)
options(warn = -1)

# 城市指数
comm <- read_dta("D:/project/project0/01/20260525/data/raw/community_2011.dta")
cd <- as.character(substr(comm$communityID, 1, 4))
uv <- c("jc001","jc002","jc006","jd001","jd002","jd003","jb003","jf001s1","jf002_1_","ja003_1","ja011","ja014","jb001")
codes <- sort(unique(cd))
ca <- data.frame(code = codes)
for (v in uv) ca[[v]] <- sapply(codes, function(cc) mean(as.numeric(unlist(comm[[v]]))[cd == cc], na.rm = TRUE))
ca[is.na(ca)] <- 0

gdp <- read.csv("D:/project/project0/01/20260601/城市化论文文献/city_gdp_2011_matched.csv")
ca <- merge(ca, gdp[, c("city_code","gdp_per_capita","gdp_total","fin_revenue","edu_students")], by.x = "code", by.y = "city_code", all.x = TRUE)
ca[is.na(ca)] <- 0
iv <- c(uv, "gdp_per_capita","gdp_total","fin_revenue","edu_students")
r01 <- function(x) { r <- range(x); if (diff(r) == 0) rep(0, length(x)) else (x - r[1]) / diff(r) }
m <- apply(as.matrix(ca[, iv]), 2, r01) + 1e-12
p_mat <- sweep(m, 2, colSums(m), "/")
e_vec <- -1 / log(nrow(m)) * colSums(p_mat * log(p_mat))
d_vec <- 1 - e_vec
w_vec <- d_vec / sum(d_vec)
ca$us <- as.numeric(m %*% w_vec)
cat("Cities:", nrow(ca), "us:", round(range(ca$us), 4), "\n")

# 个体 - 预转换嵌套列为纯向量
sn <- function(x) { if (is.data.frame(x)) as.numeric(x[[1]]) else as.numeric(x) }
ind0 <- read_dta("D:/project/project0/01/20260525/data/raw/H_CHARLS_D_Data.dta")
# 提前提取关键列
r1agey_v <- sn(ind0$r1agey)
ragender_v <- sn(ind0$ragender)
raeduc_v <- sn(ind0$raeduc_c)
r1mstat_v <- sn(ind0$r1mstat)
r1smoken_v <- sn(ind0$r1smoken)
r1drinkl_v <- sn(ind0$r1drinkl)
r1mbmi_v <- sn(ind0$r1mbmi)
r1work_v <- sn(ind0$r1work)
communityID_v <- as.character(ind0$communityID)

keep <- !is.na(r1agey_v) & r1agey_v >= 45
ind0 <- ind0[keep, ]
r1agey_v <- r1agey_v[keep]; ragender_v <- ragender_v[keep]; raeduc_v <- raeduc_v[keep]
r1mstat_v <- r1mstat_v[keep]; r1smoken_v <- r1smoken_v[keep]; r1drinkl_v <- r1drinkl_v[keep]
r1mbmi_v <- r1mbmi_v[keep]; r1work_v <- r1work_v[keep]; communityID_v <- communityID_v[keep]

# 匹配城市
cc <- substr(communityID_v, 1, 4)
us_vec <- sapply(cc, function(x) if (x %in% ca$code) ca$us[ca$code == x] else NA)
keep2 <- !is.na(us_vec)
ind0 <- ind0[keep2, ]; r1agey_v <- r1agey_v[keep2]; ragender_v <- ragender_v[keep2]
raeduc_v <- raeduc_v[keep2]; r1mstat_v <- r1mstat_v[keep2]; r1smoken_v <- r1smoken_v[keep2]
r1drinkl_v <- r1drinkl_v[keep2]; r1mbmi_v <- r1mbmi_v[keep2]; r1work_v <- r1work_v[keep2]
us_vec <- us_vec[keep2]; cc <- cc[keep2]

# FI基线
fv <- c("r1dressa","r1batha","r1eata","r1beda","r1toilta","r1urina","r1shopa","r1mealsa","r1medsa","r1moneya",
        "r1hibpe","r1diabe","r1hearte","r1stroke","r1lunge","r1arthre","r1cancre","r1livere","r1kidneye","r1asthmae","r1psyche","r1hlthlm_c")
efv <- intersect(fv, names(ind0))
fm <- matrix(NA_real_, nrow(ind0), length(efv))
for (j in seq_along(efv)) fm[, j] <- sn(ind0[[efv[j]]])
fi <- rowMeans(fm, na.rm = TRUE); nfi <- rowSums(!is.na(fm))
keep3 <- !is.na(fi) & nfi >= 15 & fi < 0.25
ind0 <- ind0[keep3, ]; r1agey_v <- r1agey_v[keep3]; ragender_v <- ragender_v[keep3]
raeduc_v <- raeduc_v[keep3]; r1mstat_v <- r1mstat_v[keep3]; r1smoken_v <- r1smoken_v[keep3]
r1drinkl_v <- r1drinkl_v[keep3]; r1mbmi_v <- r1mbmi_v[keep3]; r1work_v <- r1work_v[keep3]
us_vec <- us_vec[keep3]; cc <- cc[keep3]

# 随访
ge <- function(p) {
  vv <- paste0(p, c("dressa","batha","eata","beda","toilta","urina","shopa","mealsa","medsa","moneya","hibpe","diabe","hearte","stroke","lunge","arthre"))
  ee <- vv[vv %in% names(ind0)]
  if (!length(ee)) return(rep(NA_integer_, nrow(ind0)))
  mm <- matrix(NA_real_, nrow(ind0), length(ee))
  for (j in seq_along(ee)) mm[, j] <- sn(ind0[[ee[j]]])
  ff <- rowMeans(mm, na.rm = TRUE); nn <- rowSums(!is.na(mm)); ff[nn < 10] <- NA
  ifelse(!is.na(ff) & ff >= 0.25, 1L, 0L)
}
e2 <- ge("r2"); e4 <- ge("r3"); e7 <- ge("r4")
et <- rep(NA_real_, length(e2)); ev <- rep(NA_integer_, length(e2))
for (i in seq_along(e2)) {
  if (!is.na(e2[i]) && e2[i] == 1) { et[i] <- 2; ev[i] <- 1L }
  else if (!is.na(e4[i]) && e4[i] == 1) { et[i] <- 4; ev[i] <- 1L }
  else if (!is.na(e7[i]) && e7[i] == 1) { et[i] <- 7; ev[i] <- 1L }
  else if (!is.na(e7[i]) && e7[i] == 0) { et[i] <- 7; ev[i] <- 0L }
  else if (!is.na(e4[i]) && e4[i] == 0) { et[i] <- 4; ev[i] <- 0L }
  else if (!is.na(e2[i]) && e2[i] == 0) { et[i] <- 2; ev[i] <- 0L }
}
k <- !is.na(ev) & !is.na(et)

dat <- data.frame(event = ev[k], followup = et[k], urban_score = us_vec[k],
  age = r1agey_v[k], male = ifelse(ragender_v[k] == 1, 1L, 0L),
  edu = as.integer(raeduc_v[k]), married = ifelse(r1mstat_v[k] == 1, 1L, 0L),
  smoke = ifelse(r1smoken_v[k] > 0, 1L, 0L), drink = ifelse(r1drinkl_v[k] > 0, 1L, 0L),
  bmi = r1mbmi_v[k], work = ifelse(r1work_v[k] == 1, 1L, 0L))
dat <- dat[complete.cases(dat), ]
cat("n =", nrow(dat), "events =", sum(dat$event), sprintf("(%.1f%%)", mean(dat$event) * 100), "\n")

# RCS模型
dd <- datadist(dat); options(datadist = "dd")
fit <- cph(Surv(followup, event) ~ rcs(urban_score, 3) + age + male + edu + married + smoke + drink + bmi + work, data = dat, x = TRUE, y = TRUE, tol = 1e-12)
a <- anova(fit)
p_nl <- if (a[2, 3] < 0.001) "<0.001" else sprintf("%.4f", a[2, 3])
p_ov <- if (a[1, 3] < 0.001) "<0.001" else sprintf("%.4f", a[1, 3])
cat("P-overall:", p_ov, "P-nonlinear:", p_nl, "\n")

# 预测
pred <- as.data.frame(Predict(fit, urban_score, fun = exp, ref.zero = TRUE, conf.int = 0.95))
cutoff <- pred$urban_score[which.min(pred$yhat)]
cat("Cutoff:", round(cutoff, 4), "\n")

# 直方图
h <- hist(dat$urban_score, breaks = 20, plot = FALSE)
nh <- data.frame(x = h$mids, freq = h$counts, pct = h$counts / sum(h$counts))
xmin <- min(pred$urban_score); xmax <- max(pred$urban_score); xr <- xmax - xmin
ymax1 <- ceiling(max(pred$upper)); sf <- 20 / ymax1

outdir <- "D:/project/project0/01/20260525/analysis/comprehensive/output/rcssci_plots"
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

# 4合1 U-shape图
p_ushap <- ggplot() +
  geom_bar(data = nh, aes(x = x, y = pct * 100 / sf), stat = "identity", width = xr / 19, fill = "#f9f7f7", color = "grey") +
  geom_hline(yintercept = 1, linetype = 2, color = "grey") +
  geom_ribbon(data = pred, aes(x = urban_score, ymin = lower, ymax = upper), alpha = 0.15, fill = "#e23e57") +
  geom_line(data = pred, aes(x = urban_score, y = lower), linetype = 2, color = "#ff9999", size = 0.5) +
  geom_line(data = pred, aes(x = urban_score, y = upper), linetype = 2, color = "#ff9999", size = 0.5) +
  geom_line(data = pred, aes(x = urban_score, y = yhat), color = "#e23e57", size = 1) +
  geom_point(aes(x = cutoff, y = 1), color = "#e23e57", size = 2) +
  annotate("text", x = xmin + xr * 0.05, y = ymax1 * 0.92, label = paste0("Estimation\n95% CI"), hjust = 0, size = 3.5) +
  annotate("text", x = xmin + xr * 0.55, y = ymax1 * 0.92, label = paste0("P-overall = ", p_ov, "\nP-non-linear = ", p_nl), hjust = 0, size = 3.5) +
  scale_x_continuous("Urbanization Score", expand = c(0, 0.01), limits = c(xmin, xmax)) +
  scale_y_continuous("Hazard Ratio (95% CI)", expand = c(0, 0), limits = c(0, ymax1),
                     sec.axis = sec_axis(~ . * sf, name = "Percentage of Population (%)")) +
  theme_bw(base_size = 11) + theme(panel.grid = element_blank(), panel.border = element_blank(), axis.line = element_line())

ggsave(file.path(outdir, "fig.cox_ushapall.PDF"), p_ushap, width = 10, height = 7, device = cairo_pdf)
cat("✅ U-shape saved\n")

# 简洁版 prob
p_prob <- ggplot(pred, aes(x = urban_score, y = yhat)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill = "#e23e57") +
  geom_line(color = "#e23e57", size = 1) +
  geom_hline(yintercept = 1, linetype = 2, color = "grey") +
  geom_vline(xintercept = cutoff, linetype = 1, color = "#d40e8c", alpha = 0.3) +
  labs(x = "Urbanization Score", y = "Hazard Ratio (95% CI)", subtitle = paste0("n = ", nrow(dat), ", events = ", sum(dat$event), " | P-nonlinear = ", p_nl)) +
  theme_bw(base_size = 12)
ggsave(file.path(outdir, "fig.cox_proball.pdf"), p_prob, width = 8, height = 5.5, device = cairo_pdf)
cat("✅ prob saved\n")

file.copy(file.path(outdir, "fig.cox_ushapall.PDF"), file.path(outdir, "fig.cox_lshapall.PDF"), overwrite = TRUE)
file.copy(file.path(outdir, "fig.cox_ushapall.PDF"), file.path(outdir, "fig.cox_nshapall.PDF"), overwrite = TRUE)

cat("\n✅ DONE! Files:\n")
for (f in list.files(outdir)) cat("  ", f, "\n")
