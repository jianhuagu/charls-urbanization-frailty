library(haven)
library(rms)
library(ggplot2)
library(survival)

# ========== 1. 城市数据 ==========
comm <- read_dta("D:/project/project0/01/20260525/data/raw/community_2011.dta")
cd <- substr(comm$communityID, 1, 4)

# 13个社区变量聚合到城市
uv <- c("jc001","jc002","jc006","jd001","jd002","jd003",
        "jb003","jf001s1","jf002_1_","ja003_1","ja011","ja014","jb001")

ca <- data.frame(city_code = sort(unique(cd)))
for (v in uv) {
  ca[[v]] <- tapply(as.numeric(comm[[v]]), cd, mean, na.rm=TRUE)
}
ca[is.na(ca)] <- 0

# GDP
gdp <- read.csv("D:/project/project0/01/20260601/城市化论文文献/city_gdp_2011_matched.csv")
ca <- merge(ca, gdp[,c("city_code","gdp_per_capita","gdp_total","fin_revenue","edu_students")], by="city_code", all.x=TRUE)
ca[is.na(ca)] <- 0

# 熵值法
iv <- c(uv, "gdp_per_capita","gdp_total","fin_revenue","edu_students")
r01 <- function(x) { r <- range(x); if (diff(r)==0) rep(0,length(x)) else (x-r[1])/diff(r) }
m <- apply(as.matrix(ca[,iv]), 2, r01) + 1e-12
p <- sweep(m, 2, colSums(m), "/")
w <- (1-(-1/log(nrow(m))*colSums(p*log(p)))) / sum(1-(-1/log(nrow(m))*colSums(p*log(p))))
ca$urban_score <- as.numeric(m %*% w)
cat(sprintf("Cities: %d, urban_score: %.4f-%.4f\n", nrow(ca), min(ca$urban_score), max(ca$urban_score)))

# ========== 2. 个体数据 ==========
ind <- read_dta("D:/project/project0/01/20260525/data/raw/H_CHARLS_D_Data.dta")
ind <- ind[!is.na(ind$r1agey) & as.numeric(ind$r1agey) >= 45,]

ind$city_code <- substr(ind$communityID, 1, 4)
ind <- merge(ind, ca[,c("city_code","urban_score")], by="city_code")

# FI基线
fv <- c("r1dressa","r1batha","r1eata","r1beda","r1toilta","r1urina",
        "r1shopa","r1mealsa","r1medsa","r1moneya",
        "r1hibpe","r1diabe","r1hearte","r1stroke","r1lunge","r1arthre",
        "r1cancre","r1livere","r1kidneye","r1asthmae","r1psyche","r1hlthlm_c")
fm <- matrix(NA, nrow(ind), length(fv))
for (j in seq_along(fv)) if (fv[j] %in% names(ind)) fm[,j] <- as.numeric(ind[[fv[j]]])
fi <- rowMeans(fm, na.rm=TRUE)
nfi <- rowSums(!is.na(fm))
ind <- ind[!is.na(fi) & nfi >= 15 & fi < 0.25,]

# 随访
ge <- function(p) {
  vv <- paste0(p, c("dressa","batha","eata","beda","toilta","urina",
                     "shopa","mealsa","medsa","moneya",
                     "hibpe","diabe","hearte","stroke","lunge","arthre"))
  ee <- vv[vv %in% names(ind)]
  mm <- matrix(NA, nrow(ind), length(ee))
  for (j in seq_along(ee)) mm[,j] <- as.numeric(ind[[ee[j]]])
  ff <- rowMeans(mm, na.rm=TRUE); nn <- rowSums(!is.na(mm)); ff[nn<10] <- NA
  ifelse(!is.na(ff) & ff >= 0.25, 1L, 0L)
}
e2 <- ge("r2"); e4 <- ge("r3"); e7 <- ge("r4")

et <- rep(NA_real_, length(e2)); ev <- rep(NA_integer_, length(e2))
for (i in seq_along(e2)) {
  if (!is.na(e2[i]) && e2[i]==1) { et[i] <- 2; ev[i] <- 1L }
  else if (!is.na(e4[i]) && e4[i]==1) { et[i] <- 4; ev[i] <- 1L }
  else if (!is.na(e7[i]) && e7[i]==1) { et[i] <- 7; ev[i] <- 1L }
  else if (!is.na(e7[i]) && e7[i]==0) { et[i] <- 7; ev[i] <- 0L }
  else if (!is.na(e4[i]) && e4[i]==0) { et[i] <- 4; ev[i] <- 0L }
  else if (!is.na(e2[i]) && e2[i]==0) { et[i] <- 2; ev[i] <- 0L }
}
k <- !is.na(ev) & !is.na(et)

d <- data.frame(
  event = ev[k], followup = et[k], urban_score = ind$urban_score[k],
  age = as.numeric(ind$r1agey[k]),
  male = ifelse(as.numeric(ind$ragender[k]) == 1, 1L, 0L),
  edu = as.integer(as.numeric(ind$raeduc_c[k])),
  married = ifelse(as.numeric(ind$r1mstat[k]) == 1, 1L, 0L),
  smoking = ifelse(as.numeric(ind$r1smoken[k]) > 0, 1L, 0L),
  drinking = ifelse(as.numeric(ind$r1drinkl[k]) > 0, 1L, 0L),
  bmi = as.numeric(ind$r1mbmi[k]),
  work = ifelse(as.numeric(ind$r1work[k]) == 1, 1L, 0L)
)
d <- d[complete.cases(d),]
cat(sprintf("n=%d, events=%d (%.1f%%)\n", nrow(d), sum(d$event), mean(d$event)*100))

# ========== 3. RCS ==========
dd <- datadist(d)
options(datadist = "dd")
fit <- cph(Surv(followup, event) ~ rcs(urban_score, 4) + age + male + edu + married + smoking + drinking + bmi + work,
           data = d, x = TRUE, y = TRUE)
a <- anova(fit)
pnl <- if (any(grepl("onlinear", rownames(a)))) sprintf("%.4f", a[grep("onlinear", rownames(a))[1], "P"]) else "NA"
cat("P nonlinear:", pnl, "\n")

pred <- Predict(fit, urban_score, fun = exp, conf.int = 0.95)
p <- ggplot(pred, aes(x = urban_score, y = yhat)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.25, fill = "#1a6c9e") +
  geom_line(size = 1.2, color = "#1a6c9e") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "#d32f2f", size = 0.8) +
  scale_x_continuous(breaks = seq(0, 0.6, 0.1), limits = c(0, 0.55)) +
  scale_y_continuous(trans = "log", breaks = c(0.5, 0.7, 1.0, 1.3, 1.6, 2.0)) +
  labs(x = "Urbanization Score", y = "Hazard Ratio (95% CI)",
       title = "Association Between Urbanization and Frailty",
       subtitle = paste0("Restricted cubic spline with 4 knots | P for non-linearity = ", pnl,
                         " | n = ", nrow(d), ", events = ", sum(d$event))) +
  theme_classic(base_size = 13) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, size = 10, color = "grey40"))

OUT <- "D:/project/project0/01/20260525/analysis/comprehensive/output"
ggsave(file.path(OUT, "rcs_plot_v2.png"), p, width = 8, height = 6, dpi = 400)
cat("✅ rcs_plot_v2.png saved!\n")
