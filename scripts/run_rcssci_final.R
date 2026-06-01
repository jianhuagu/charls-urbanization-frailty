library(haven)
library(dplyr)
library(rcssci)
options(warn = -1)

# 1. 城市数据
cat("=== Building city urbanization index ===\n")
comm <- read_dta("D:/project/project0/01/20260525/data/raw/community_2011.dta")
cd <- as.character(substr(comm$communityID, 1, 4))
uv <- c("jc001","jc002","jc006","jd001","jd002","jd003",
        "jb003","jf001s1","jf002_1_","ja003_1","ja011","ja014","jb001")
codes <- sort(unique(cd))
ca <- data.frame(code = codes)
for (v in uv) {
  vals <- as.numeric(unlist(comm[[v]]))
  ca[[v]] <- sapply(codes, function(cc) mean(vals[cd == cc], na.rm = TRUE))
}
ca[is.na(ca)] <- 0

gdp <- read.csv("D:/project/project0/01/20260601/城市化论文文献/city_gdp_2011_matched.csv")
ca <- merge(ca, gdp[, c("city_code","gdp_per_capita","gdp_total","fin_revenue","edu_students")],
            by.x = "code", by.y = "city_code", all.x = TRUE)
ca[is.na(ca)] <- 0

iv <- c(uv, "gdp_per_capita","gdp_total","fin_revenue","edu_students")
r01 <- function(x) { r <- range(x); if (diff(r) == 0) rep(0, length(x)) else (x - r[1]) / diff(r) }
m <- apply(as.matrix(ca[, iv]), 2, r01) + 1e-12
p <- sweep(m, 2, colSums(m), "/")
e_vec <- -1/log(nrow(m)) * colSums(p * log(p))
d_vec <- 1 - e_vec
w_vec <- d_vec / sum(d_vec)
ca$us <- as.numeric(m %*% w_vec)
cat(sprintf("Cities: %d, urban_score: %.4f-%.4f\n", nrow(ca), min(ca$us), max(ca$us)))

# 2. 个体数据（用dplyr安全转换labelled列）
cat("=== Building cohort ===\n")
ind <- read_dta("D:/project/project0/01/20260525/data/raw/H_CHARLS_D_Data.dta") %>%
  mutate(across(where(~ inherits(., "haven_labelled")), ~ as.numeric(.))) %>%
  filter(!is.na(r1agey) & r1agey >= 45) %>%
  mutate(cc = substr(communityID, 1, 4)) %>%
  as.data.frame()  # convert to plain data.frame for merge

ind <- merge(ind, ca[, c("code","us")], by.x = "cc", by.y = "code", all.x = TRUE)
ind <- ind[!is.na(ind$us), ]

# FI baseline
fv <- c("r1dressa","r1batha","r1eata","r1beda","r1toilta","r1urina",
        "r1shopa","r1mealsa","r1medsa","r1moneya",
        "r1hibpe","r1diabe","r1hearte","r1stroke","r1lunge","r1arthre",
        "r1cancre","r1livere","r1kidneye","r1asthmae","r1psyche","r1hlthlm_c")
exist_fv <- intersect(fv, names(ind))
if (length(exist_fv) > 0) {
  fm <- as.matrix(ind[, exist_fv])
  fi <- rowMeans(fm, na.rm = TRUE)
  nfi <- rowSums(!is.na(fm))
  ind <- ind[!is.na(fi) & nfi >= 15 & fi < 0.25, ]
}

# 随访事件
ge <- function(p) {
  vv <- paste0(p, c("dressa","batha","eata","beda","toilta","urina",
                     "shopa","mealsa","medsa","moneya",
                     "hibpe","diabe","hearte","stroke","lunge","arthre"))
  ee <- vv[vv %in% names(ind)]
  if (length(ee) == 0) return(rep(NA_integer_, nrow(ind)))
  mm <- as.matrix(ind[, ee])
  ff <- rowMeans(mm, na.rm = TRUE)
  nn <- rowSums(!is.na(mm))
  ff[nn < 10] <- NA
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

# 3. 纯数值数据框
dat <- data.frame(
  event       = ev[k],
  followup    = et[k],
  urban_score = ind$us[k],
  age         = ind$r1agey[k],
  male        = ifelse(ind$ragender[k] == 1, 1L, 0L),
  edu         = as.integer(ind$raeduc_c[k]),
  married     = ifelse(ind$r1mstat[k] == 1, 1L, 0L),
  smoke       = ifelse(ind$r1smoken[k] > 0, 1L, 0L),
  drink       = ifelse(ind$r1drinkl[k] > 0, 1L, 0L),
  bmi         = ind$r1mbmi[k],
  work        = ifelse(ind$r1work[k] == 1, 1L, 0L)
)
dat <- dat[complete.cases(dat), ]
cat(sprintf("n = %d, events = %d (%.1f%%)\n", nrow(dat), sum(dat$event), mean(dat$event) * 100))
cat(sprintf("urban_score: %.4f - %.4f\n", min(dat$urban_score), max(dat$urban_score)))

# 4. rcssci_cox
outdir <- "D:/project/project0/01/20260525/analysis/comprehensive/output/rcssci_plots"
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
setwd(outdir)

cat("\n=== rcssci_cox (knot=3) ===\n")
tryCatch({
  result <- rcssci_cox(
    data = dat,
    knot = 3,
    y = "event",
    x = "urban_score",
    time = "followup",
    covs = c("age","male","edu","married","smoke","drink","bmi","work"),
    prob = 0.95,
    filepath = outdir
  )
  cat("\n✅ rcssci_cox SUCCESS!\n")
  cat("Output files:\n")
  for (f in list.files(outdir)) cat("  ", f, "\n")
}, error = function(e) {
  cat("\n❌ Error:", conditionMessage(e), "\n")
  # Try with knot=4 anyway
  cat("Trying knot=4 manually...\n")
  tryCatch({
    library(rms)
    library(ggplot2)
    library(survival)
    library(survminer)
    library(patchwork)

    indf <- dat
    indf$y <- indf$event
    indf$x <- indf$urban_score
    indf$time <- indf$followup
    indf <- indf[complete.cases(indf[, c("y","x")]), ]

    dd <<- datadist(indf)
    options(datadist = "dd")

    S <- Surv(indf$time, indf$y == 1)
    formula <- paste0("S ~ rcs(x, 3) + age + male + edu + married + smoke + drink + bmi + work")
    model <- cph(as.formula(formula), data = indf, x = TRUE, y = TRUE, se.fit = TRUE, tol = 1e-12, surv = TRUE)

    pvalue_nonlin <- round(anova(model)[2, 3], 4)
    cat("P non-linearity:", pvalue_nonlin, "\n")

    pre.model <- Predict(model, x, fun = exp, ref.zero = TRUE, conf.int = 0.95)
    newdf <- data.frame(x = pre.model[, "x"], y = pre.model[, "yhat"],
                        lower = pre.model[, "lower"], upper = pre.model[, "upper"])

    p <- ggplot(newdf, aes(x = x, y = y)) +
      geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill = "#e23e57") +
      geom_line(color = "#e23e57", size = 1) +
      geom_hline(yintercept = 1, linetype = 2, color = "grey") +
      labs(x = "Urbanization Score", y = "Hazard Ratio for Frailty",
           title = paste0("RCS: Urbanization and Frailty (P-nonlinear = ", pvalue_nonlin, ")")) +
      theme_bw()

    ggsave("fig.cox_ushapall.PDF", p, width = 8, height = 6)
    cat("Manual plot saved as fig.cox_ushapall.PDF\n")
  }, error = function(e2) cat("Manual also failed:", conditionMessage(e2), "\n"))
})
