library(haven)
library(rcssci)
library(survival)

# ====== 1. 城市数据 ======
cat("=== Building city-level urbanization index ===\n")
comm <- read_dta("D:/project/project0/01/20260525/data/raw/community_2011.dta")
cd <- substr(comm$communityID, 1, 4)

uv <- c("jc001","jc002","jc006","jd001","jd002","jd003",
        "jb003","jf001s1","jf002_1_","ja003_1","ja011","ja014","jb001")

ca <- data.frame(city_code = sort(unique(cd)), stringsAsFactors = FALSE)
for (v in uv) {
  ca[[v]] <- as.numeric(tapply(as.numeric(comm[[v]]), cd, mean, na.rm = TRUE))
}
ca[is.na(ca)] <- 0

gdp <- read.csv("D:/project/project0/01/20260601/城市化论文文献/city_gdp_2011_matched.csv", stringsAsFactors = FALSE)
ca <- merge(ca, gdp[, c("city_code","gdp_per_capita","gdp_total","fin_revenue","edu_students")], by = "city_code", all.x = TRUE)
ca[is.na(ca)] <- 0

iv <- c(uv, "gdp_per_capita","gdp_total","fin_revenue","edu_students")
r01 <- function(x) { r <- range(x); if (diff(r) == 0) rep(0,length(x)) else (x - r[1]) / diff(r) }
m <- apply(as.matrix(ca[, iv]), 2, r01) + 1e-12
pmat <- sweep(m, 2, colSums(m), "/")
k <- 1 / log(nrow(m))
e_vec <- -k * colSums(pmat * log(pmat))
d_vec <- 1 - e_vec
w_vec <- d_vec / sum(d_vec)
ca$urban_score <- as.numeric(m %*% w_vec)
cat(sprintf("Cities: %d, urban_score: %.4f-%.4f\n", nrow(ca), min(ca$urban_score), max(ca$urban_score)))

# ====== 2. 个体数据 ======
cat("=== Building cohort ===\n")
ind <- read_dta("D:/project/project0/01/20260525/data/raw/H_CHARLS_D_Data.dta")
ind <- ind[!is.na(ind$r1agey) & as.numeric(ind$r1agey) >= 45, ]
ind$city_code <- substr(ind$communityID, 1, 4)
ind <- merge(ind, ca[, c("city_code","urban_score")], by = "city_code")

# FI baseline (22项)
fv <- c("r1dressa","r1batha","r1eata","r1beda","r1toilta","r1urina",
        "r1shopa","r1mealsa","r1medsa","r1moneya",
        "r1hibpe","r1diabe","r1hearte","r1stroke","r1lunge","r1arthre",
        "r1cancre","r1livere","r1kidneye","r1asthmae","r1psyche","r1hlthlm_c")
fm <- matrix(NA_real_, nrow(ind), length(fv))
for (j in seq_along(fv)) if (fv[j] %in% names(ind)) fm[, j] <- as.numeric(ind[[fv[j]]])
fi <- rowMeans(fm, na.rm = TRUE)
nfi <- rowSums(!is.na(fm))
ind <- ind[!is.na(fi) & nfi >= 15 & fi < 0.25, ]

# 多波次随访
ge <- function(p) {
  vv <- paste0(p, c("dressa","batha","eata","beda","toilta","urina",
                     "shopa","mealsa","medsa","moneya",
                     "hibpe","diabe","hearte","stroke","lunge","arthre"))
  ee <- vv[vv %in% names(ind)]
  mm <- matrix(NA_real_, nrow(ind), length(ee))
  for (j in seq_along(ee)) mm[, j] <- as.numeric(ind[[ee[j]]])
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

# ====== 3. rcssci 需要纯数值数据框 ======
dat <- data.frame(
  event    = as.integer(ev[k]),
  followup = as.numeric(et[k]),
  urban_score = as.numeric(ind$urban_score[k]),
  age      = as.numeric(ind$r1agey[k]),
  male     = ifelse(as.numeric(ind$ragender[k]) == 1, 1L, 0L),
  edu      = as.integer(as.numeric(ind$raeduc_c[k])),
  married  = ifelse(as.numeric(ind$r1mstat[k]) == 1, 1L, 0L),
  smoking  = ifelse(as.numeric(ind$r1smoken[k]) > 0, 1L, 0L),
  drinking = ifelse(as.numeric(ind$r1drinkl[k]) > 0, 1L, 0L),
  bmi      = as.numeric(ind$r1mbmi[k]),
  work     = ifelse(as.numeric(ind$r1work[k]) == 1, 1L, 0L),
  stringsAsFactors = FALSE
)
dat <- dat[complete.cases(dat), ]
cat(sprintf("Final: n=%d, events=%d (%.1f%%)\n", nrow(dat), sum(dat$event), mean(dat$event)*100))
cat(sprintf("urban_score: %.4f-%.4f\n", min(dat$urban_score), max(dat$urban_score)))

# 验证全是数值
cat("All numeric:", all(sapply(dat, is.numeric)), "\n")
cat("Column types:", paste(sapply(dat, class), collapse=", "), "\n")

# ====== 4. rcssci_cox ======
outdir <- "D:/project/project0/01/20260525/analysis/comprehensive/output/rcssci_plots"
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

cat("\n=== Running rcssci_cox ===\n")
tryCatch({
  rcssci_cox(
    data = dat,
    knot = 3,
    y = "event",
    x = "urban_score",
    time = "followup",
    covs = c("age","male","edu","married","smoking","drinking","bmi","work"),
    prob = 0.95,
    filepath = outdir
  )
  cat("\n✅ rcssci_cox SUCCESS!\n")
  cat("Output files:\n")
  for (f in list.files(outdir)) cat("  ", f, "\n")
}, error = function(e) {
  cat("\n❌ rcssci_cox ERROR:", conditionMessage(e), "\n")
  # Try with basic model
  cat("\n=== Trying simple model (no covariates) ===\n")
  tryCatch({
    rcssci_cox(data = dat, knot = 3, y = "event", x = "urban_score", time = "followup",
               covs = NULL, prob = 0.95, filepath = outdir)
    cat("Simple model SUCCESS!\n")
  }, error = function(e2) cat("Simple model also failed:", conditionMessage(e2), "\n"))
})
