library(haven); library(dplyr); library(survival); library(rms); library(ggplot2)

# 重建干净数据
ind <- read_dta('D:/project/project0/01/20260525/data/raw/H_CHARLS_D_Data.dta')
comm <- read_dta('D:/project/project0/01/20260525/data/raw/community_2011.dta')

# 城市级城市化指数
city_code <- substr(comm$communityID, 1, 4)
urban_vars <- c('jc001','jc002','jc006','jd001','jd002','jd003',
                'jb003','jf001s1','jf002_1_','ja003_1','ja011','ja014','jb001')
city_agg <- comm %>%
  mutate(city_code = city_code) %>%
  group_by(city_code) %>%
  summarise(across(all_of(urban_vars), ~ mean(as.numeric(.), na.rm=TRUE)), .groups='drop') %>%
  mutate(across(all_of(urban_vars), ~ ifelse(is.na(.)|is.infinite(.), 0, .)))
range01 <- function(x) { rng <- range(x, na.rm=TRUE); if (diff(rng)==0) rep(0,length(x)) else (x-rng[1])/diff(rng) }
mat <- as.data.frame(city_agg[, urban_vars])
mat[] <- lapply(mat, function(x) { x[is.na(x)] <- 0; as.numeric(x) })
m <- as.matrix(lapply(mat, range01))
m <- matrix(unlist(m), nrow=nrow(mat))
colnames(m) <- urban_vars
m <- m + 1e-12
pmat <- sweep(m, 2, colSums(m), '/')
e <- -1/log(nrow(m)) * colSums(pmat * log(pmat))
d <- 1 - e; w <- d/sum(d)
urban_score <- as.numeric(m %*% w)
city_scores <- data.frame(city_code=city_agg$city_code, urban_score=urban_score)

# 个体数据
ind <- ind %>% filter(!is.na(r1agey) & as.numeric(r1agey) >= 45)
ind$city_code <- substr(ind$communityID, 1, 4)
ind <- ind %>% left_join(city_scores, by='city_code') %>% filter(!is.na(urban_score))

# FI baseline
fi_v <- c('r1dressa','r1batha','r1eata','r1beda','r1toilta','r1urina',
          'r1shopa','r1mealsa','r1medsa','r1moneya',
          'r1hibpe','r1diabe','r1hearte','r1stroke','r1lunge','r1arthre',
          'r1cancre','r1livere','r1kidneye','r1asthmae','r1psyche','r1hlthlm_c')
fm <- matrix(NA_real_, nrow=nrow(ind), ncol=length(fi_v))
for (j in seq_along(fi_v)) if (fi_v[j] %in% names(ind)) fm[,j] <- as.numeric(ind[[fi_v[j]]])
fi <- rowMeans(fm, na.rm=TRUE); nfi <- rowSums(!is.na(fm))
ind <- ind[!is.na(fi) & nfi >= 15 & fi < 0.25, ]

# Multi-wave follow-up
get_ev <- function(p) {
  vars <- paste0(p, c('dressa','batha','eata','beda','toilta','urina',
                       'shopa','mealsa','medsa','moneya',
                       'hibpe','diabe','hearte','stroke','lunge','arthre'))
  ex <- vars[vars %in% names(ind)]
  mat <- matrix(NA_real_, nrow=nrow(ind), ncol=length(ex))
  for (j in seq_along(ex)) mat[,j] <- as.numeric(ind[[ex[j]]])
  f <- rowMeans(mat, na.rm=TRUE); n <- rowSums(!is.na(mat)); f[n<10] <- NA
  ifelse(!is.na(f) & f>=0.25, 1L, 0L)
}
e2 <- get_ev('r2'); e4 <- get_ev('r3'); e7 <- get_ev('r4')
ev_time <- rep(NA_real_, length(e2)); ev <- rep(NA_integer_, length(e2))
for (i in seq_along(e2)) {
  if (!is.na(e2[i]) && e2[i]==1) { ev_time[i]<-2; ev[i]<-1L }
  else if (!is.na(e4[i]) && e4[i]==1) { ev_time[i]<-4; ev[i]<-1L }
  else if (!is.na(e7[i]) && e7[i]==1) { ev_time[i]<-7; ev[i]<-1L }
  else if (!is.na(e7[i]) && e7[i]==0) { ev_time[i]<-7; ev[i]<-0L }
  else if (!is.na(e4[i]) && e4[i]==0) { ev_time[i]<-4; ev[i]<-0L }
  else if (!is.na(e2[i]) && e2[i]==0) { ev_time[i]<-2; ev[i]<-0L }
}
keep <- !is.na(ev) & !is.na(ev_time)
clean <- data.frame(
  event=ev[keep], followup=ev_time[keep], urban_score=ind$urban_score[keep],
  age=as.numeric(ind$r1agey[keep]), male=ifelse(as.numeric(ind$ragender[keep])==1,1L,0L),
  edu_cat=as.integer(as.numeric(ind$raeduc_c[keep])),
  married=ifelse(as.numeric(ind$r1mstat[keep])==1,1L,0L),
  smoking=ifelse(as.numeric(ind$r1smoken[keep])>0,1L,0L),
  drinking=ifelse(as.numeric(ind$r1drinkl[keep])>0,1L,0L),
  bmi=as.numeric(ind$r1mbmi[keep]), work=ifelse(as.numeric(ind$r1work[keep])==1,1L,0L))
clean <- clean[complete.cases(clean), ]
cat(sprintf('Sample: %d, Events: %d (%.1f%%)\n', nrow(clean), sum(clean$event), mean(clean$event)*100))

# RCS with rms
dd <- datadist(clean)
options(datadist='dd')
fit <- cph(Surv(followup, event) ~ rcs(urban_score, 4) + age + male + edu_cat +
             married + smoking + drinking + bmi + work, data=clean, x=TRUE, y=TRUE)
a <- anova(fit)
p_nl <- if (' Nonlinear' %in% rownames(a)) sprintf('%.4f', a[' Nonlinear', 'P']) else 'NA'
cat(sprintf('P non-linearity: %s\n', p_nl))

# Plot
pred <- Predict(fit, urban_score, fun=exp, conf.int=0.95)
p <- ggplot(pred, aes(x=urban_score, y=yhat)) +
  geom_line(size=1, color='#2563eb') +
  geom_ribbon(aes(ymin=lower, ymax=upper), alpha=0.2, fill='#2563eb') +
  geom_hline(yintercept=1, linetype=2, color='red') +
  labs(x='Urbanization Score (City-Level)', y='Hazard Ratio for Frailty',
       title=paste0('Restricted Cubic Spline: Urbanization and Frailty\n',
                    'P for non-linearity = ', p_nl,
                    ' | Adjusted for age, sex, education, BMI, etc.')) +
  theme_bw(base_size=12) +
  theme(plot.title=element_text(hjust=0.5, size=11))

OUT <- 'D:/project/project0/01/20260525/analysis/comprehensive/output'
ggsave(file.path(OUT, 'rcs_urban_frailty.png'), p, width=8, height=6, dpi=300)
cat(sprintf('✅ RCS plot saved: %s/rcs_urban_frailty.png\n', OUT))
cat(sprintf('✅ Also available: %s/rcs_plot.png (from earlier run)\n', OUT))
