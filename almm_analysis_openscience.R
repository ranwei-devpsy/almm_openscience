



# Tuning in to development 
# Analysis Script 
# created July 2025
# last revised May 2026

# packages ----------------------------------------------------------------
library(psych)
library(dplyr)
library(pwr)
library(apaTables)
library(modelsummary)
library(pandoc)
library(interactions) 
library(patchwork)
library(emmeans)
library(naniar)
library(lm.beta)
library(ggplot2)
library(mediation)


# importing data -----------------------------------------------------------
almmlabsurvey <- read.csv("/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/almmlabsurvey_20260522.csv", header = TRUE)
almmlabsurvey$X.1 <- NULL
music_timespermonth <- read.csv("/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/music_timespermonth_calc.csv", header = TRUE)
emq_labsurvey_allitems <- read.csv("/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/emq_labsurvey_allitems.csv", header = TRUE)
music_timespermonth$X <- NULL


# merging music variables ---------------------------------------------

# columns where "mus" is immediately followed by one or more digits (e.g., mus1, mus12)
mus_num_cols <- grep("mus[0-9]+", names(almmlabsurvey), value = TRUE, ignore.case = TRUE)
mus_num_cols

# remove them
almmlabsurvey <- almmlabsurvey[, !names(almmlabsurvey) %in% mus_num_cols]

almmlabsurvey$music_infant_total_times <- NULL
almmlabsurvey$music_current_total_times <- NULL
almmlabsurvey$music_total_times <- NULL
almmlabsurvey$non_music_total_times <- NULL

almmlabsurvey <- merge(almmlabsurvey, music_timespermonth, by="id", all = TRUE)


# Table 1: descriptive stats: full sample, monolingual, and multilingual ------------------------------------------------------

almmmono <- almmlabsurvey[almmlabsurvey$bilingual == 0, ]
dim(almmmono)
almmmulti <- almmlabsurvey[almmlabsurvey$bilingual == 1, ]
dim(almmmulti)

# full sample
mean(almmlabsurvey$age)
sd(almmlabsurvey$age)

summary(almmlabsurvey$child_exposure, na.rm = TRUE)

table(almmlabsurvey$female)
mean(almmlabsurvey$female)
table(almmlabsurvey$bilingual)
mean(almmlabsurvey$bilingual)
table(almmlabsurvey$music)
mean(almmlabsurvey$music)
32/106

summary(almmlabsurvey$education_year)
sd(almmlabsurvey$education_year)
table(almmlabsurvey$education_year)
3/106
22/106
81/106

summary(almmlabsurvey$music_infant_total_times)
sd(almmlabsurvey$music_infant_total_times)
summary(almmlabsurvey$music_current_total_times) 
sd(almmlabsurvey$music_current_total_times)
summary(almmlabsurvey$music_total_times)
mean(almmlabsurvey$music_total_times)
sd(almmlabsurvey$music_total_times)
summary(almmlabsurvey$non_music_total_times)
sd(almmlabsurvey$non_music_total_times)

summary(almmlabsurvey$cdi_raw)
sd(almmlabsurvey$cdi_raw)
summary(almmlabsurvey$lui_raw)
sd(almmlabsurvey$lui_raw, na.rm = TRUE)
summary(almmlabsurvey$emq_g)
sd(almmlabsurvey$emq_g, na.rm = TRUE)
summary(almmlabsurvey$emq_pa)
sd(almmlabsurvey$emq_pa, na.rm = TRUE)

# monolingual cohort
mean(almmmono$age)
sd(almmmono$age)
range(almmmono$age)

table(almmmono$female)
mean(almmmono$female)
table(almmmono$music)
mean(almmmono$music)

summary(almmmono$education_year)
sd(almmmono$education_year)
table(almmmono$education_year)
2/74
16/74
56/74

summary(almmmono$music_infant_total_times)
sd(almmmono$music_infant_total_times)
summary(almmmono$music_current_total_times) 
sd(almmmono$music_current_total_times)
summary(almmmono$music_total_times)
sd(almmmono$music_total_times)
summary(almmmono$non_music_total_times)
sd(almmmono$non_music_total_times)

summary(almmmono$cdi_raw)
sd(almmmono$cdi_raw)
summary(almmmono$lui_raw)
sd(almmmono$lui_raw, na.rm = TRUE)
summary(almmmono$emq_g)
sd(almmmono$emq_g, na.rm = TRUE)
summary(almmmono$emq_pa)
sd(almmmono$emq_pa, na.rm = TRUE)

# multilingual cohort
mean(almmmulti$age)
sd(almmmulti$age)
range(almmmulti$age)

table(almmmulti$female)
mean(almmmulti$female)

summary(almmmulti$education_year)
sd(almmmulti$education_year)
table(almmmulti$education_year)
1/32
6/32
25/32

table(almmmulti$music)
mean(almmmulti$music)
18/32

summary(almmmulti$music_infant_total_times)
sd(almmmulti$music_infant_total_times)
summary(almmmulti$music_current_total_times) 
sd(almmmulti$music_current_total_times)
summary(almmmulti$music_total_times)
mean(almmmulti$music_total_times)
sd(almmmulti$music_total_times)
summary(almmmulti$non_music_total_times)
mean(almmmulti$non_music_total_times)
sd(almmmulti$non_music_total_times)

summary(almmmulti$cdi_raw)
sd(almmmulti$cdi_raw)
summary(almmmulti$lui_raw)
sd(almmmulti$lui_raw, na.rm = TRUE)
summary(almmmulti$emq_g)
sd(almmmulti$emq_g, na.rm = TRUE)
summary(almmmulti$emq_pa)
sd(almmmulti$emq_pa, na.rm = TRUE)


# calculating in-principle ranges for music activities --------------------
# how ordinal scores where turned into instance scores per month:
# replacement_map <- c("1" = 0.75, "2" = 1, "3" = 4, "4" = 15, "5" = 75, "6" = 180, "7" = 270)
# replacement_map2 <- c("1" = 0, "2" = 0.17, "3" = 0.5, "4" = 1, "5" = 1.5, "6" = 4, "7" = 6)
# replacement_map3 <- c("1" = 0, "2" = 4, "3" = 12, "4" = 14, "5" = 16, "6" = 24, "7" = 28)

# infancy (7 items in total):
3*270 + 2*6 + 2*28 #max
3*0.75 + 2*0 + 2*0 #min

# concurrent (5 items in total):
3*270 + 2*6 #max
3*0.75 + 2*0 #min

# cumulative (12 items in total):
3*270 + 2*6 + 3*270 + 2*6 + 2*28 #max
3*0.75 + 2*0 + 3*0.75 + 2*0 + 2*0 #min

# non-music (9 items in total):
4*270 + 2*6 + 3*28 #max
4*0.75 + 2*0 + 3*0 #min

# missing data -----------------------------------------------------------
sum(is.na(almmlabsurvey$music_infant_total))
sum(is.na(almmlabsurvey$music_toddler_total))
sum(is.na(almmlabsurvey$cdi_raw))
sum(is.na(almmlabsurvey$lui_raw)) # 5 missing 
sum(is.na(almmlabsurvey$emq_pa))
sum(is.na(almmlabsurvey$emq_g))


# t-tests and chi-square tests comparing monolingual vs. multilingual groups -------------------------------------------------

t.test(almmlabsurvey$age~almmlabsurvey$bilingual)
t.test(almmlabsurvey$education_year~almmlabsurvey$bilingual)
t.test(almmlabsurvey$cdi_raw~almmlabsurvey$bilingual)
t.test(almmlabsurvey$lui_raw~almmlabsurvey$bilingual)
t.test(almmlabsurvey$emq_g~almmlabsurvey$bilingual)
t.test(almmlabsurvey$emq_pa~almmlabsurvey$bilingual)

emq_pa_bilingual <- lm(emq_pa ~ age + education_year + bilingual, data = almmlabsurvey) 
summary(emq_pa_bilingual)

t.test(almmlabsurvey$music_total_times~almmlabsurvey$bilingual) 
t.test(almmlabsurvey$music_infant_total_times~almmlabsurvey$bilingual) 
t.test(almmlabsurvey$music_current_total_times~almmlabsurvey$bilingual) 
t.test(almmlabsurvey$non_music_total_times~almmlabsurvey$bilingual)

table(almmmono$female)
table(almmmulti$female)
mono_male_female <- c(38, 36)
multi_male_female <- c(11, 21)
conttable_sex_monomulti <- data.frame(mono_male_female, multi_male_female)
chisq.test(conttable_sex_monomulti) # ns

table(almmmono$music)
table(almmmulti$music)
mono_nomusicclass_musicclass <- c(53, 21)
multi_nomusicclass_musicclass <- c(21, 11)
conttable_musicclass_monomulti <- data.frame(mono_nomusicclass_musicclass, multi_nomusicclass_musicclass)
chisq.test(conttable_musicclass_monomulti) # ns


# calculating Cronbach's alpha of music survey --------------------------------------------

music_timespermonth_alpha <- music_timespermonth
music_timespermonth_alpha$id <- NULL
music_timespermonth_alpha <- music_timespermonth_alpha[, -( (ncol(music_timespermonth_alpha)-3):ncol(music_timespermonth_alpha) )]

alpha_result_times <- psych::alpha(music_timespermonth_alpha, check.keys = TRUE)
alpha_result_times$total$std.alpha

# sensitivity check: similar alpha if calculated with raw score 
mus_columns <- names(almmlabsurvey)[
  grepl("mus", names(almmlabsurvey))]

mus_columns <- mus_columns[1:(length(mus_columns) - 7)]
mus_columns <- c("id", mus_columns)
music_raw <- almmlabsurvey[, mus_columns, drop = FALSE]
music_raw <- music_raw[, !grepl("_times$", names(music_raw))]

music_raw_alpha <- music_raw
music_raw_alpha$id <- NULL
music_raw_alpha$music <- NULL
music_raw_alpha$music_infant_total <- NULL
dim(music_raw_alpha) # 21 items in total

alpha_result_raw <- psych::alpha(music_raw_alpha)
alpha_result_raw$total$std.alpha # .89

# Power analysis for interaction term ----------------------------------------------------------
# Example: small-to-moderate effect size f² = 0.05
# u = number of predictors being tested (e.g., 1 if you're testing just the interaction)
# f2 = effect size
# power = desired power level (e.g., 0.80)
# sig.level = alpha level (e.g., 0.05)

pwr.f2.test(u = 3,           # number of predictors being tested
            f2 = 0.1,       # Cohen's f² effect size
            sig.level = 0.05,
            power = 0.80)
3 + 109 + 1 #n = u + v + 1 = 113


# calculating Cronbach's alpha for EMQ ---------------------------------------------------

emq_labsurvey_allitems$id <- NULL
emq_labsurvey_allitems$X <- NULL
alpha_result_raw_emq <- psych::alpha(emq_labsurvey_allitems)
alpha_result_raw_emq$total$raw_alpha

# RQ 1: descriptive stats of music survey - full sample -------------------

summary(almmlabsurvey$music_infant_total_times)
sd(almmlabsurvey$music_infant_total_times)
summary(almmlabsurvey$music_current_total_times) 
sd(almmlabsurvey$music_current_total_times)
summary(almmlabsurvey$non_music_total_times)
sd(almmlabsurvey$non_music_total_times)


# RQ 1: correlates of music experience ------------------------------------

cor.test(almmlabsurvey$music_infant_total_times, almmlabsurvey$education_year)
cor.test(almmlabsurvey$music_current_total_times, almmlabsurvey$education_year)
cor.test(almmlabsurvey$music_total_times, almmlabsurvey$education_year)
cor.test(almmlabsurvey$non_music_total_times, almmlabsurvey$education_year)

cor.test(almmlabsurvey$music_current_total_times, almmlabsurvey$age)
cor.test(almmlabsurvey$music_total_times, almmlabsurvey$age)
cor.test(almmlabsurvey$non_music_total_times, almmlabsurvey$age)

t.test(almmlabsurvey$music_infant_total_times~almmlabsurvey$bilingual)
t.test(almmlabsurvey$music_current_total_times~almmlabsurvey$bilingual)
t.test(almmlabsurvey$music_total_times~almmlabsurvey$bilingual)
t.test(almmlabsurvey$non_music_total_times~almmlabsurvey$bilingual)


# RQ 2: monolingual versus multilingual: developmental outcomes ---------------------------
t.test(almmlabsurvey$cdi_raw ~ almmlabsurvey$bilingual)
t.test(almmlabsurvey$lui_raw ~ almmlabsurvey$bilingual)
t.test(almmlabsurvey$emq_g~almmlabsurvey$bilingual)
t.test(almmlabsurvey$emq_pa~almmlabsurvey$bilingual)

cor.test(almmlabsurvey$child_exposure, almmlabsurvey$cdi_raw, method = "spearman")
cor.test(almmlabsurvey$child_exposure, almmlabsurvey$lui_raw, method = "spearman")
cor.test(almmlabsurvey$child_exposure, almmlabsurvey$emq_pa, method = "spearman")
cor.test(almmlabsurvey$child_exposure, almmlabsurvey$emq_g, method = "spearman")

t.test(almmlabsurvey$cdi_raw ~ almmlabsurvey$music)
t.test(almmlabsurvey$lui_raw ~ almmlabsurvey$music)
t.test(almmlabsurvey$emq_g~almmlabsurvey$music)
t.test(almmlabsurvey$emq_pa~almmlabsurvey$music)

t.test(almmlabsurvey$cdi_raw ~ almmlabsurvey$female)
t.test(almmlabsurvey$lui_raw ~ almmlabsurvey$female)
t.test(almmlabsurvey$emq_g~almmlabsurvey$female)
t.test(almmlabsurvey$emq_pa~almmlabsurvey$female)


# RQ 2: correlation table --------------------------------------------------

vars_for_corr <- almmlabsurvey[, c("age", "education_year", "music_infant_total_times",
                                   "music_current_total_times", "music_total_times",
                                   "non_music_total_times", "cdi_raw", "lui_raw",
                                   "emq_g", "emq_pa")]  

apa.cor.table(vars_for_corr, table.number = 1)
apa.cor.table(vars_for_corr, filename = "/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/correlation_table_20260126.doc")

# reporting exact p-values 
cor.test(almmlabsurvey$education_year, almmlabsurvey$lui_raw)

# RQ 2: linear regressions without interactions------------------------------------------------

cdi_infancy <- lm(cdi_raw ~ age + education_year + bilingual + music_infant_total_times, data = almmlabsurvey) 
cdi_concurrent <- lm(cdi_raw ~ age + education_year + bilingual + music_current_total_times, data = almmlabsurvey) 
cdi_cumulative <- lm(cdi_raw ~ age + education_year + bilingual + music_total_times, data = almmlabsurvey) 
lm.beta(cdi_infancy)
lm.beta(cdi_concurrent)
lm.beta(cdi_cumulative)

lui_infancy <- lm(lui_raw ~ age + education_year + bilingual + music_infant_total_times, data = almmlabsurvey) 
lui_concurrent <- lm(lui_raw ~ age + education_year + bilingual + music_current_total_times, data = almmlabsurvey) 
lui_cumulative <- lm(lui_raw ~ age + education_year + bilingual + music_total_times, data = almmlabsurvey) 
lm.beta(lui_infancy)
lm.beta(lui_concurrent)
lm.beta(lui_cumulative)

emq_g_infancy <- lm(emq_g ~ age + education_year + bilingual + music_infant_total_times, data = almmlabsurvey) 
emq_g_concurrent <- lm(emq_g ~ age + education_year + bilingual + music_current_total_times, data = almmlabsurvey) 
emq_g_cumulative <- lm(emq_g ~ age + education_year + bilingual + music_total_times, data = almmlabsurvey) 
lm.beta(emq_g_infancy)
lm.beta(emq_g_concurrent)
lm.beta(emq_g_cumulative)

emq_pa_infancy <- lm(emq_pa ~ age + education_year + bilingual + music_infant_total_times, data = almmlabsurvey) 
emq_pa_concurrent <- lm(emq_pa ~ age + education_year + bilingual + music_current_total_times, data = almmlabsurvey) 
emq_pa_cumulative <- lm(emq_pa ~ age + education_year + bilingual + music_total_times, data = almmlabsurvey) 
lm.beta(emq_pa_infancy)
lm.beta(emq_pa_concurrent)
lm.beta(emq_pa_cumulative)


stars <- c(`***` = .001, `**` = .01, `*` = .05, `~` = .1)

gof_map <- data.frame(
  raw   = c("nobs", "r.squared", "adj.r.squared", "statistic"),
  clean = c("N", "R\u00b2", "Adj. R\u00b2", "F"),
  fmt   = c(0, 2, 2, 2),
  stringsAsFactors = FALSE
)

modelsummary(
  list(
    "Model 1"  = cdi_infancy,       "Model 2"  = cdi_concurrent,    "Model 3"  = cdi_cumulative,
    "Model 4"  = lui_infancy,       "Model 5"  = lui_concurrent,    "Model 6"  = lui_cumulative,
    "Model 7"  = emq_g_infancy,     "Model 8"  = emq_g_concurrent,  "Model 9"  = emq_g_cumulative,
    "Model 10" = emq_pa_infancy,    "Model 11" = emq_pa_concurrent, "Model 12" = emq_pa_cumulative
  ),
  statistic = "({std.error})",
  stars = stars,
  fmt = 2,
  gof_map = gof_map,
  output = "/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/table4_regression_20260126.docx"
)


# RQ 3: linear regressions with interaction terms------------------------------------------------

cdi_infancy_int <- lm(cdi_raw ~ age + education_year + bilingual * music_infant_total_times, data = almmlabsurvey) 
cdi_concurrent_int <- lm(cdi_raw ~ age + education_year + bilingual * music_current_total_times, data = almmlabsurvey) 
cdi_cumulative_int <- lm(cdi_raw ~ age + education_year + bilingual * music_total_times, data = almmlabsurvey) 
lm.beta(cdi_infancy_int)
lm.beta(cdi_concurrent_int)
lm.beta(cdi_cumulative_int)
summary(cdi_concurrent_int)

lui_infancy_int <- lm(lui_raw ~ age + education_year + bilingual * music_infant_total_times, data = almmlabsurvey) 
lm.beta(lui_infancy_int)
lui_concurrent_int <- lm(lui_raw ~ age + education_year + bilingual * music_current_total_times, data = almmlabsurvey) 
lm.beta(lui_concurrent_int)
lui_cumulative_int <- lm(lui_raw ~ age + education_year + bilingual * music_total_times, data = almmlabsurvey) 
lm.beta(lui_cumulative_int)

emq_g_infancy_int <- lm(emq_g ~ age + education_year + bilingual * music_infant_total_times, data = almmlabsurvey) 
lm.beta(emq_g_infancy_int)
emq_g_concurrent_int <- lm(emq_g ~ age + education_year + bilingual * music_current_total_times, data = almmlabsurvey) 
lm.beta(emq_g_concurrent_int)
emq_g_cumulative_int <- lm(emq_g ~ age + education_year + bilingual * music_total_times, data = almmlabsurvey) 
lm.beta(emq_g_cumulative_int)

emq_pa_infancy_int <- lm(emq_pa ~ age + education_year + bilingual * music_infant_total_times, data = almmlabsurvey) 
lm.beta(emq_pa_infancy_int)
emq_pa_concurrent_int <- lm(emq_pa ~ age + education_year + bilingual * music_current_total_times, data = almmlabsurvey) 
lm.beta(emq_pa_concurrent_int)
emq_pa_cumulative_int <- lm(emq_pa ~ age + education_year + bilingual * music_total_times, data = almmlabsurvey) 
lm.beta(emq_pa_cumulative_int)

stars <- c(`***` = .001, `**` = .01, `*` = .05, `~` = .1)

gof_map <- data.frame(
  raw   = c("nobs", "r.squared", "adj.r.squared", "statistic"),
  clean = c("N", "R\u00b2", "Adj. R\u00b2", "F"),
  fmt   = c(0, 2, 2, 2),
  stringsAsFactors = FALSE
)

modelsummary(
  list(
    "Model 1" = cdi_infancy_int, "Model 2" = cdi_concurrent_int, "Model 3" = cdi_cumulative_int,
    "Model 4" = lui_infancy_int, "Model 5" = lui_concurrent_int, "Model 6" = lui_cumulative_int,
    "Model 7" = emq_g_infancy_int, "Model 8" = emq_g_concurrent_int, "Model 9" = emq_g_cumulative_int,
    "Model 10" = emq_pa_infancy_int, "Model 11" = emq_pa_concurrent_int, "Model 12" = emq_pa_cumulative_int
  ),
  statistic = "({std.error})",
  stars = stars,
  fmt = 2,
  gof_map = gof_map,
  output = "/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/table5_intregression_20260126.docx"
)



# RQ 3: simple slopes analysis and visualization --------------------------

sim_slopes(cdi_infancy_int, pred = music_infant_total_times, modx = bilingual)
sim_slopes(cdi_cumulative_int, pred = music_total_times, modx = bilingual)

sim_slopes(lui_infancy_int, pred = music_infant_total_times, modx = bilingual)
sim_slopes(lui_concurrent_int, pred = music_current_total_times, modx = bilingual)
sim_slopes(lui_cumulative_int, pred = music_total_times, modx = bilingual)

sim_slopes(emq_g_concurrent_int, pred = music_current_total_times, modx = bilingual)
sim_slopes(emq_g_cumulative_int, pred = music_total_times, modx = bilingual)

sim_slopes(emq_pa_cumulative_int, pred = music_total_times, modx = bilingual)

# getting more precise estimates:
# estimate the marginal effect (simple slope) of music activity at each level of bilingual
emtrends(lui_infancy_int, var = "music_infant_total_times", specs = "bilingual")
emtrends(lui_cumulative_int, var = "music_total_times", specs = "bilingual")

emtrends(emq_g_concurrent_int, var = "music_current_total_times", specs = "bilingual")
emtrends(emq_g_cumulative_int, var = "music_total_times", specs = "bilingual")

emtrends(emq_pa_cumulative_int, var = "music_total_times", specs = "bilingual")

# RQ 3: visualizing the interaction effects -------------------------------

# Figure 1: Music & language ----------------------------------------------

p1 <- interact_plot(cdi_infancy_int,
              pred = music_infant_total_times,
              modx = bilingual,
              plot.points = TRUE,        # <- adds data points
              interval = TRUE,
              modx.labels = c("HE Toddlers", "HNE Toddlers"),
              colors = c("#A26769", "#D9BF77"),
              x.label = "Infancy Music Activity",
              y.label = "Vocabulary",
              line.thickness = 1.2)

p2 <- interact_plot(cdi_cumulative_int,
              pred = music_total_times,
              modx = bilingual,
              plot.points = TRUE,        # <- adds data points
              interval = TRUE,
              modx.labels = c("HE Toddlers", "HNE Toddlers"),
              colors = c("#A26769", "#D9BF77"),
              x.label = "Cumulative Music Activity",
              y.label = "Vocabulary",
              line.thickness = 1.2)

p3 <- interact_plot(lui_infancy_int,
              pred = music_infant_total_times,
              modx = bilingual,
              plot.points = TRUE,        # <- adds data points
              interval = TRUE,
              modx.labels = c("HE Toddlers", "HNE Toddlers"),
              colors = c("#A26769", "#D9BF77"),
              x.label = "Infancy Music Activity",
              y.label = "Pragmatic Language Skill",
              line.thickness = 1.2)

p4 <- interact_plot(lui_concurrent_int,
              pred = music_current_total_times,
              modx = bilingual,
              plot.points = TRUE,        # <- adds data points
              interval = TRUE,
              modx.labels = c("HE", "HNE"),
              colors = c("#A26769", "#D9BF77"),
              x.label = "Concurrent Music Activity",
              y.label = "Pragmatic Language Skill",
              line.thickness = 1.2)

p5 <- interact_plot(lui_cumulative_int,
              pred = music_total_times,
              modx = bilingual,
              modx.values = c(0, 1),
              plot.points = TRUE,        # <- adds data points
              interval = TRUE,
              modx.labels = c("HE", "HNE"),
              colors = c("#A26769", "#D9BF77"),
              x.label = "Cumulative Music Activity",
              y.label = "Pragmatic Language Skill",
              line.thickness = 1.2)

# Combine in a grid: 2 columns × 3 rows (one empty space)
combined_plot <- (p1 | p2 | plot_spacer()) /
  (p3 | p4 | p5) 
combined_plot

# Visualization: Music & motor ----------------------------------------------

p7 <- interact_plot(emq_g_cumulative_int,
                    pred = music_total_times,
                    modx = bilingual,
                    plot.points = TRUE,        # <- adds data points
                    interval = TRUE,
                    modx.labels = c("HE Toddlers", "HNE Toddlers"),
                    colors = c("#A26769", "#D9BF77"),
                    x.label = "Cumulative Music Activity",
                    y.label = "Gross Motor Skill",
                    line.thickness = 1.2)+
  theme(legend.position = "none")

p8 <- interact_plot(emq_pa_infancy_int,
                    pred = music_infant_total_times,
                    modx = bilingual,
                    plot.points = TRUE,        # <- adds data points
                    interval = TRUE,
                    modx.labels = c("HE Toddlers", "HNE Toddlers"),
                    colors = c("#A26769", "#D9BF77"),
                    x.label = "Infancy Music Activity",
                    y.label = "Perception-Action Integration",
                    line.thickness = 1.2)+
  theme(legend.position = "none")

p6 <- interact_plot(emq_g_concurrent_int,
                    pred = music_current_total_times,
                    modx = bilingual,
                    plot.points = TRUE,        # <- adds data points
                    interval = TRUE,
                    modx.labels = c("HE Toddlers", "HNE Toddlers"),
                    colors = c("#A26769", "#D9BF77"),
                    x.label = "Concurrent Music Activity",
                    y.label = "Gross Motor Skill",
                    line.thickness = 1.2)+
  theme(legend.position = "none")


# Combine in a grid: 2 columns × 3 rows (one empty space)
combined_plot_motor <- (p7 | p8 | p6) 
combined_plot_motor

# Supplementary Information -----------------------------------------------

# Table S4 sensitivity check: controlling for non-music activities  ----------------------------------------------

cdi_infancy_int_nonmusic <- lm(cdi_raw ~ age + education_year + non_music_total_times + bilingual * music_infant_total_times, data = almmlabsurvey) 
summary(cdi_infancy_int_nonmusic)
cdi_concurrent_int_nonmusic <- lm(cdi_raw ~ age + education_year + non_music_total_times + bilingual * music_current_total_times, data = almmlabsurvey) 
summary(cdi_concurrent_int_nonmusic)
cdi_cumulative_int_nonmusic <- lm(cdi_raw ~ age + education_year + non_music_total_times + bilingual * music_total_times, data = almmlabsurvey) 
summary(cdi_cumulative_int_nonmusic)

lui_infancy_int_nonmusic <- lm(lui_raw ~ age + education_year + non_music_total_times + bilingual * music_infant_total_times, data = almmlabsurvey) 
summary(lui_infancy_int_nonmusic)
lui_concurrent_int_nonmusic <- lm(lui_raw ~ age + education_year + non_music_total_times + bilingual * music_current_total_times, data = almmlabsurvey) 
summary(lui_concurrent_int_nonmusic)
lui_cumulative_int_nonmusic <- lm(lui_raw ~ age + education_year + non_music_total_times + bilingual * music_total_times, data = almmlabsurvey) 
summary(lui_cumulative_int_nonmusic)

emq_g_infancy_int_nonmusic <- lm(emq_g ~ age + education_year + non_music_total_times + bilingual * music_infant_total_times, data = almmlabsurvey) 
emq_g_concurrent_int_nonmusic <- lm(emq_g ~ age + education_year + non_music_total_times + bilingual * music_current_total_times, data = almmlabsurvey) 
emq_g_cumulative_int_nonmusic <- lm(emq_g ~ age + education_year + non_music_total_times + bilingual * music_total_times, data = almmlabsurvey) 

emq_pa_infancy_int_nonmusic <- lm(emq_pa ~ age + education_year + non_music_total_times + bilingual * music_infant_total_times, data = almmlabsurvey) 
emq_pa_concurrent_int_nonmusic <- lm(emq_pa ~ age + education_year + non_music_total_times + bilingual * music_current_total_times, data = almmlabsurvey) 
emq_pa_cumulative_int_nonmusic <- lm(emq_pa ~ age + education_year + non_music_total_times + bilingual * music_total_times, data = almmlabsurvey)

stars <- c(`***` = .001, `**` = .01, `*` = .05, `~` = .1)

gof_map <- data.frame(
  raw   = c("nobs", "r.squared", "adj.r.squared", "statistic"),
  clean = c("N", "R\u00b2", "Adj. R\u00b2", "F"),
  fmt   = c(0, 2, 2, 2),
  stringsAsFactors = FALSE
)

modelsummary(
  list("Model 1" = cdi_infancy_int_nonmusic, "Model 2" = cdi_concurrent_int_nonmusic, "Model 3" = cdi_cumulative_int_nonmusic,
       "Model 4" = lui_infancy_int_nonmusic, "Model 5" = lui_concurrent_int_nonmusic, "Model 6" = lui_cumulative_int_nonmusic,
       "Model 7" = emq_g_infancy_int_nonmusic, "Model 8" = emq_g_concurrent_int_nonmusic, "Model 9" = emq_g_cumulative_int_nonmusic,
       "Model 10" = emq_pa_infancy_int_nonmusic, "Model 11" = emq_pa_concurrent_int_nonmusic, "Model 12" = emq_pa_cumulative_int_nonmusic),
  statistic = "({std.error})",  # Show standard errors in parentheses
  stars = stars,
  fmt = 2,                      # Round all numeric values to 2 decimal places
  output = "/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/tableS4_regression_int_nonmusic_20260126.docx"
)


# Table S5 Regressions: Non-music activities & child outcomes -------------

cdi_nonmusic <- lm(cdi_raw ~ age + education_year + bilingual + non_music_total_times, data = almmlabsurvey)
summary(cdi_nonmusic)
lui_nonmusic <- lm(lui_raw ~ age + education_year + bilingual + non_music_total_times, data = almmlabsurvey) 
summary(lui_nonmusic)
emq_g_nonmusic <- lm(emq_g ~ age + education_year + bilingual + non_music_total_times, data = almmlabsurvey) 
summary(emq_g_nonmusic)
emq_pa_nonmusic <- lm(emq_pa ~ age + education_year + bilingual + non_music_total_times, data = almmlabsurvey) 
summary(emq_pa_nonmusic)

stars <- c(`***` = .001, `**` = .01, `*` = .05, `~` = .1)

gof_map <- data.frame(
  raw   = c("nobs", "r.squared", "adj.r.squared", "statistic"),
  clean = c("N", "R\u00b2", "Adj. R\u00b2", "F"),
  fmt   = c(0, 2, 2, 2),
  stringsAsFactors = FALSE
)

modelsummary(
  list(
    "Model 1" = cdi_nonmusic,
    "Model 2" = lui_nonmusic,
    "Model 3" = emq_g_nonmusic,
    "Model 4" = emq_pa_nonmusic
  ),
  statistic = "({std.error})",
  stars = stars,
  fmt = 2,
  gof_map = gof_map,
  output = "/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/tableS5_regression_nonmusic_20260126.docx"
)


# Table S1: descriptive stats by cohort  ------------------------------------------------------

almmlab <- almmlabsurvey[almmlabsurvey$lab == 1, ]
almmsurvey <- almmlabsurvey[almmlabsurvey$lab == 0, ]


# pre-pandemic cohort
mean(almmlab$age)
sd(almmlab$age)
range(almmlab$age)

table(almmlab$female)
mean(almmlab$female)
table(almmlab$bilingual)
mean(almmlab$bilingual)
table(almmlab$music)
mean(almmlab$music)
14/30

summary(almmlab$education_year)
sd(almmlab$education_year)
table(almmlab$education_year)
1/30
5/30
24/30

summary(almmlab$music_infant_total_times)
sd(almmlab$music_infant_total_times)
summary(almmlab$music_current_total_times) 
sd(almmlab$music_current_total_times)
summary(almmlab$music_total_times)
sd(almmlab$music_total_times)
summary(almmlab$non_music_total_times)
mean(almmlab$non_music_total_times)
sd(almmlab$non_music_total_times)

summary(almmlab$cdi_raw)
sd(almmlab$cdi_raw)
summary(almmlab$lui_raw)
sd(almmlab$lui_raw, na.rm = TRUE)
summary(almmlab$emq_g)
sd(almmlab$emq_g, na.rm = TRUE)
summary(almmlab$emq_pa)
sd(almmlab$emq_pa, na.rm = TRUE)

# remote cohort
mean(almmsurvey$age)
sd(almmsurvey$age)
range(almmsurvey$age)

table(almmsurvey$female)
mean(almmsurvey$female)
table(almmsurvey$bilingual)
mean(almmsurvey$bilingual)

summary(almmsurvey$education_year)
sd(almmsurvey$education_year)
table(almmsurvey$education_year)
2/76
17/76
57/76

table(almmsurvey$music)
mean(almmsurvey$music)
18/76

summary(almmsurvey$music_infant_total_times)
sd(almmsurvey$music_infant_total_times)
summary(almmsurvey$music_current_total_times) 
sd(almmsurvey$music_current_total_times)
summary(almmsurvey$music_total_times)
mean(almmsurvey$music_total_times)
sd(almmsurvey$music_total_times)
summary(almmsurvey$non_music_total_times)
mean(almmsurvey$non_music_total_times)
sd(almmsurvey$non_music_total_times)

summary(almmsurvey$cdi_raw)
sd(almmsurvey$cdi_raw)
summary(almmsurvey$lui_raw)
sd(almmsurvey$lui_raw, na.rm = TRUE)
summary(almmsurvey$emq_g)
sd(almmsurvey$emq_g, na.rm = TRUE)
summary(almmsurvey$emq_pa)
sd(almmsurvey$emq_pa, na.rm = TRUE)

# Table S1: t-tests and chi-square tests comparing cohorts -------------------------------------------------

t.test(almmlabsurvey$age~almmlabsurvey$lab)
t.test(almmlabsurvey$bilingual~almmlabsurvey$lab)
t.test(almmlabsurvey$education_year~almmlabsurvey$lab)
t.test(almmlabsurvey$cdi_raw~almmlabsurvey$lab)
t.test(almmlabsurvey$lui_raw~almmlabsurvey$lab)
t.test(almmlabsurvey$emq_g~almmlabsurvey$lab)
t.test(almmlabsurvey$emq_pa~almmlabsurvey$lab)

t.test(almmlabsurvey$music_total_times~almmlabsurvey$lab) 
t.test(almmlabsurvey$music_infant_total_times~almmlabsurvey$lab) 
t.test(almmlabsurvey$music_current_total_times~almmlabsurvey$lab)
t.test(almmlabsurvey$non_music_total_times~almmlabsurvey$lab) 

lab_nobilingual_bilingual <- c(16, 14)
survey_nobilingual_bilingual <- c(58, 18)
conttable_bilingual <- data.frame(lab_nobilingual_bilingual, survey_nobilingual_bilingual)
chisq.test(conttable_bilingual)

lab_nomusicclass_musicclass <- c(16, 14)
survey_nomusicclass_musicclass <- c(58, 18)
conttable_musicclass <- data.frame(lab_nomusicclass_musicclass, survey_nomusicclass_musicclass)
chisq.test(conttable_musicclass)

table(almmlab$female)
table(almmsurvey$female)
lab_male_female <- c(12, 18)
survey_male_female <- c(37, 39)
conttable_sex <- data.frame(lab_male_female, survey_male_female)
chisq.test(conttable_sex) # ns


# Table S10: are multilingual exposure or lower vocabulary driving the interaction effects --------

lui_infancy_int_mono <- lm(lui_raw ~ age + education_year + cdi_raw * music_infant_total_times, data = almmmono) 
summary(lui_infancy_int_mono)
lui_concurrent_int_mono <- lm(lui_raw ~ age + education_year + cdi_raw * music_current_total_times, data = almmmono) 
summary(lui_concurrent_int_mono)
lui_cumulative_int_mono <- lm(lui_raw ~ age + education_year + cdi_raw * music_total_times, data = almmmono) 
summary(lui_cumulative_int_mono)

stars <- c(`***` = .001, `**` = .01, `*` = .05, `~` = .1)
modelsummary(
  list("Model 1" = lui_infancy_int_mono, "Model 2" = lui_concurrent_int_mono, "Model 3" = lui_cumulative_int_mono),
  statistic = "({std.error})",  # Show standard errors in parentheses
  stars = stars,
  fmt = 2,                      # Round all numeric values to 2 decimal places
  output = "/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/tableS10_regression_int.docx"
)
# Manually reported additional decimal places for small unstandardized coefficients (|B| < .01 when rounded) and 
# standard errors (SE < .01 when rounded) to improve interpretability.


# Exploratory analysis: testing the mediation effects of motor skills ----------------------------------------------


# Table S8: Mediation analysis with full sample ---------------------------

lui_infancy_g <- lm(lui_raw ~ age + education_year + bilingual * music_infant_total_times, data = almmlabsurvey) 
lui_concurrent_g <- lm(lui_raw ~ age + education_year + bilingual * music_current_total_times, data = almmlabsurvey) 
lui_cumulative_g <- lm(lui_raw ~ age + education_year + bilingual * music_total_times, data = almmlabsurvey) 

emq_g_infancy_g <- lm(emq_g ~ age + education_year + bilingual * music_infant_total_times, data = almmlabsurvey) 
emq_g_concurrent_g <- lm(emq_g ~ age + education_year + bilingual * music_current_total_times, data = almmlabsurvey) 
emq_g_cumulative_g <- lm(emq_g ~ age + education_year + bilingual * music_total_times, data = almmlabsurvey) 

emq_pa_infancy_g <- lm(emq_pa ~ age + education_year + bilingual * music_infant_total_times, data = almmlabsurvey) 
emq_pa_concurrent_g <- lm(emq_pa ~ age + education_year + bilingual * music_current_total_times, data = almmlabsurvey) 
emq_pa_cumulative_g <- lm(emq_pa ~ age + education_year + bilingual * music_total_times, data = almmlabsurvey) 

# First test in the full sample and then in the multilingual sample 
# Full sample:
df_cdi_infancy_g <- almmlabsurvey[ , c("cdi_raw", "age", "education_year", "bilingual", "music_infant_total_times", "emq_g")]
df_cdi_infancy_g <- na.omit(df_cdi_infancy_g)
mxa_cdi_infancy_g <- lm(emq_g ~ age + education_year + bilingual + music_infant_total_times, data=df_cdi_infancy_g)
ymxa_cdi_infancy_g <- lm(cdi_raw ~ age + education_year + bilingual + music_infant_total_times + emq_g, data=df_cdi_infancy_g)

set.seed(1000)
m1a_cdi_infancy_g <- mediate(mxa_cdi_infancy_g, ymxa_cdi_infancy_g, 
                             treat="music_infant_total_times",
                             mediator="emq_g", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_cdi_infancy_g)
summary(mxa_cdi_infancy_g)
summary(ymxa_cdi_infancy_g)


#

df_cdi_concurrent_g <- almmlabsurvey[ , c("cdi_raw", "age", "education_year", "bilingual", "music_current_total_times", "emq_g")]
df_cdi_concurrent_g <- na.omit(df_cdi_concurrent_g)
mxa_cdi_concurrent_g <- lm(emq_g ~ age + education_year + bilingual + music_current_total_times, data=df_cdi_concurrent_g)
ymxa_cdi_concurrent_g <- lm(cdi_raw ~ age + education_year + bilingual + music_current_total_times + emq_g, data=df_cdi_concurrent_g)

set.seed(1000)
m1a_cdi_concurrent_g <- mediate(mxa_cdi_concurrent_g, ymxa_cdi_concurrent_g, 
                               treat="music_current_total_times",
                               mediator="emq_g", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_cdi_concurrent_g)
summary(mxa_cdi_concurrent_g)
summary(ymxa_cdi_concurrent_g)

#

cdi_cumulative_g <- lm(cdi_raw ~ age + education_year + bilingual * music_total_times, data = almmlabsurvey) 

df_cdi_cumulative_g <- almmlabsurvey[ , c("cdi_raw", "age", "education_year", "bilingual", "music_total_times", "emq_g")]
df_cdi_cumulative_g <- na.omit(df_cdi_cumulative_g)
mxa_cdi_cumulative_g <- lm(emq_g ~ age + education_year + bilingual + music_total_times, data=df_cdi_cumulative_g)
ymxa_cdi_cumulative_g <- lm(cdi_raw ~ age + education_year + bilingual + music_total_times + emq_g, data=df_cdi_cumulative_g)

set.seed(1000)
m1a_cdi_cumulative_g <- mediate(mxa_cdi_cumulative_g, ymxa_cdi_cumulative_g, 
                                  treat="music_total_times",
                                  mediator="emq_g", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_cdi_cumulative_g)
summary(mxa_cdi_cumulative_g)
summary(ymxa_cdi_cumulative_g)

# 

df_lui_infancy_g <- almmlabsurvey[ , c("lui_raw", "age", "education_year", "bilingual", "music_infant_total_times", "emq_g")]
df_lui_infancy_g <- na.omit(df_lui_infancy_g)
mxa_lui_infancy_g <- lm(emq_g ~ age + education_year + bilingual + music_infant_total_times, data=df_lui_infancy_g)
ymxa_lui_infancy_g <- lm(lui_raw ~ age + education_year + bilingual + music_infant_total_times + emq_g, data=df_lui_infancy_g)

set.seed(1000)
m1a_lui_infancy_g <- mediate(mxa_lui_infancy_g, ymxa_lui_infancy_g, 
                               treat="music_infant_total_times",
                               mediator="emq_g", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_lui_infancy_g)
summary(mxa_lui_infancy_g)
summary(ymxa_lui_infancy_g)

#

df_lui_concurrent_g <- almmlabsurvey[ , c("lui_raw", "age", "education_year", "bilingual", "music_current_total_times", "emq_g")]
df_lui_concurrent_g <- na.omit(df_lui_concurrent_g)
mxa_lui_concurrent_g <- lm(emq_g ~ age + education_year + bilingual + music_current_total_times, data=df_lui_concurrent_g)
ymxa_lui_concurrent_g <- lm(lui_raw ~ age + education_year + bilingual + music_current_total_times + emq_g, data=df_lui_concurrent_g)

set.seed(1000)
m1a_lui_concurrent_g <- mediate(mxa_lui_concurrent_g, ymxa_lui_concurrent_g, 
                                  treat="music_current_total_times",
                                  mediator="emq_g", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_lui_concurrent_g)
summary(mxa_lui_concurrent_g)
summary(ymxa_lui_concurrent_g)

#

lui_cumulative_g <- lm(lui_raw ~ age + education_year + bilingual * music_total_times, data = almmlabsurvey) 

df_lui_cumulative_g <- almmlabsurvey[ , c("lui_raw", "age", "education_year", "bilingual", "music_total_times", "emq_g")]
df_lui_cumulative_g <- na.omit(df_lui_cumulative_g)
mxa_lui_cumulative_g <- lm(emq_g ~ age + education_year + bilingual + music_total_times, data=df_lui_cumulative_g)
ymxa_lui_cumulative_g <- lm(lui_raw ~ age + education_year + bilingual + music_total_times + emq_g, data=df_lui_cumulative_g)

set.seed(1000)
m1a_lui_cumulative_g <- mediate(mxa_lui_cumulative_g, ymxa_lui_cumulative_g, 
                                  treat="music_total_times",
                                  mediator="emq_g", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_lui_cumulative_g)
summary(mxa_lui_cumulative_g)
summary(ymxa_lui_cumulative_g)

# 
df_cdi_infancy_pa <- almmlabsurvey[ , c("cdi_raw", "age", "education_year", "bilingual", "music_infant_total_times", "emq_pa")]
df_cdi_infancy_pa <- na.omit(df_cdi_infancy_pa)
mxa_cdi_infancy_pa <- lm(emq_pa ~ age + education_year + bilingual + music_infant_total_times, data=df_cdi_infancy_pa)
ymxa_cdi_infancy_pa <- lm(cdi_raw ~ age + education_year + bilingual + music_infant_total_times + emq_pa, data=df_cdi_infancy_pa)

set.seed(1000)
m1a_cdi_infancy_pa <- mediate(mxa_cdi_infancy_pa, ymxa_cdi_infancy_pa, 
                               treat="music_infant_total_times",
                               mediator="emq_pa", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_cdi_infancy_pa)
summary(mxa_cdi_infancy_pa)
summary(ymxa_cdi_infancy_pa)

#

df_cdi_concurrent_pa <- almmlabsurvey[ , c("cdi_raw", "age", "education_year", "bilingual", "music_current_total_times", "emq_pa")]
df_cdi_concurrent_pa <- na.omit(df_cdi_concurrent_pa)
mxa_cdi_concurrent_pa <- lm(emq_pa ~ age + education_year + bilingual + music_current_total_times, data=df_cdi_concurrent_pa)
ymxa_cdi_concurrent_pa <- lm(cdi_raw ~ age + education_year + bilingual + music_current_total_times + emq_pa, data=df_cdi_concurrent_pa)

set.seed(1000)
m1a_cdi_concurrent_pa <- mediate(mxa_cdi_concurrent_pa, ymxa_cdi_concurrent_pa, 
                                  treat="music_current_total_times",
                                  mediator="emq_pa", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_cdi_concurrent_pa)
summary(mxa_cdi_concurrent_pa)
summary(ymxa_cdi_concurrent_pa)

#

cdi_cumulative_pa <- lm(cdi_raw ~ age + education_year + bilingual * music_total_times, data = almmlabsurvey) 

df_cdi_cumulative_pa <- almmlabsurvey[ , c("cdi_raw", "age", "education_year", "bilingual", "music_total_times", "emq_pa")]
df_cdi_cumulative_pa <- na.omit(df_cdi_cumulative_pa)
mxa_cdi_cumulative_pa <- lm(emq_pa ~ age + education_year + bilingual + music_total_times, data=df_cdi_cumulative_pa)
ymxa_cdi_cumulative_pa <- lm(cdi_raw ~ age + education_year + bilingual + music_total_times + emq_pa, data=df_cdi_cumulative_pa)

set.seed(1000)
m1a_cdi_cumulative_pa <- mediate(mxa_cdi_cumulative_pa, ymxa_cdi_cumulative_pa, 
                                  treat="music_total_times",
                                  mediator="emq_pa", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_cdi_cumulative_pa)
summary(mxa_cdi_cumulative_pa)
summary(ymxa_cdi_cumulative_pa)

# 

df_lui_infancy_pa <- almmlabsurvey[ , c("lui_raw", "age", "education_year", "bilingual", "music_infant_total_times", "emq_pa")]
df_lui_infancy_pa <- na.omit(df_lui_infancy_pa)
mxa_lui_infancy_pa <- lm(emq_pa ~ age + education_year + bilingual + music_infant_total_times, data=df_lui_infancy_pa)
ymxa_lui_infancy_pa <- lm(lui_raw ~ age + education_year + bilingual + music_infant_total_times + emq_pa, data=df_lui_infancy_pa)

set.seed(1000)
m1a_lui_infancy_pa <- mediate(mxa_lui_infancy_pa, ymxa_lui_infancy_pa, 
                               treat="music_infant_total_times",
                               mediator="emq_pa", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_lui_infancy_pa)
summary(mxa_lui_infancy_pa)
summary(ymxa_lui_infancy_pa)

#

df_lui_concurrent_pa <- almmlabsurvey[ , c("lui_raw", "age", "education_year", "bilingual", "music_current_total_times", "emq_pa")]
df_lui_concurrent_pa <- na.omit(df_lui_concurrent_pa)
mxa_lui_concurrent_pa <- lm(emq_pa ~ age + education_year + bilingual + music_current_total_times, data=df_lui_concurrent_pa)
ymxa_lui_concurrent_pa <- lm(lui_raw ~ age + education_year + bilingual + music_current_total_times + emq_pa, data=df_lui_concurrent_pa)

set.seed(1000)
m1a_lui_concurrent_pa <- mediate(mxa_lui_concurrent_pa, ymxa_lui_concurrent_pa, 
                                  treat="music_current_total_times",
                                  mediator="emq_pa", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_lui_concurrent_pa)
summary(mxa_lui_concurrent_pa)
summary(ymxa_lui_concurrent_pa)

#

lui_cumulative_pa <- lm(lui_raw ~ age + education_year + bilingual * music_total_times, data = almmlabsurvey) 

df_lui_cumulative_pa <- almmlabsurvey[ , c("lui_raw", "age", "education_year", "bilingual", "music_total_times", "emq_pa")]
df_lui_cumulative_pa <- na.omit(df_lui_cumulative_pa)
mxa_lui_cumulative_pa <- lm(emq_pa ~ age + education_year + bilingual + music_total_times, data=df_lui_cumulative_pa)
ymxa_lui_cumulative_pa <- lm(lui_raw ~ age + education_year + bilingual + music_total_times + emq_pa, data=df_lui_cumulative_pa)

set.seed(1000)
m1a_lui_cumulative_pa <- mediate(mxa_lui_cumulative_pa, ymxa_lui_cumulative_pa, 
                                  treat="music_total_times",
                                  mediator="emq_pa", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_lui_cumulative_pa)
summary(mxa_lui_cumulative_pa)
summary(ymxa_lui_cumulative_pa)

# Build ACME table

# Extract ACME (average), BCa CI, and p from a mediation object
extract_acme_row <- function(med_obj, model_label) {
  data.frame(
    Model   = model_label,
    ACME    = unname(med_obj$d.avg),
    CI_low  = unname(med_obj$d.avg.ci[1]),
    CI_high = unname(med_obj$d.avg.ci[2]),
    p       = unname(med_obj$d.avg.p),
    stringsAsFactors = FALSE
  )
}

# Put all mediation results into a named list 
med_list_full <- list(
  m1a_cdi_infancy_g = m1a_cdi_infancy_g,
  m1a_cdi_concurrent_g = m1a_cdi_concurrent_g,
  m1a_cdi_cumulative_g = m1a_cdi_cumulative_g,
  m1a_lui_infancy_g = m1a_lui_infancy_g,
  m1a_lui_concurrent_g = m1a_lui_concurrent_g,
  m1a_lui_cumulative_g = m1a_lui_cumulative_g,
  m1a_cdi_infancy_pa = m1a_cdi_infancy_pa,
  m1a_cdi_concurrent_pa = m1a_cdi_concurrent_pa,
  m1a_cdi_cumulative_pa = m1a_cdi_cumulative_pa,
  m1a_lui_infancy_pa = m1a_lui_infancy_pa,
  m1a_lui_concurrent_pa = m1a_lui_concurrent_pa,
  m1a_lui_cumulative_pa = m1a_lui_cumulative_pa
)

# Replace row labels with human-readable labels 

labels <- c("Infancy music → Gross motor → Vocabulary", 
            "Concurrent music → Gross motor → Vocabulary",
            "Cumulative music → Gross motor → Vocabulary",
            "Infancy music → Gross motor → Pragmatic development", 
            "Concurrent music → Gross motor → Pragmatic development",
            "Cumulative music → Gross motor → Pragmatic development",
            "Infancy music → Perception-action integration → Vocabulary", 
            "Concurrent music → Perception-action integration → Vocabulary",
            "Cumulative music → Perception-action integration → Vocabulary",
            "Infancy music → Perception-action integration → Pragmatic development", 
            "Concurrent music → Perception-action integration → Pragmatic development",
            "Cumulative music → Perception-action integration → Pragmatic development")

# Build table: one row per model
acme_table <- do.call(
  rbind,
  Map(extract_acme_row, med_list_full, labels)
)

# Format for manuscript (rounded ACME, CI in one column, journal-style p)
acme_table_fmt <- within(acme_table, {
  ACME <- round(ACME, 3)
  CI   <- paste0("[", round(CI_low, 3), ", ", round(CI_high, 3), "]")
  p    <- ifelse(p < .001, "< .001", format(round(p, 3), nsmall = 3))
})

acme_table_fmt <- acme_table_fmt[, c("Model", "ACME", "CI", "p")]

write.csv(acme_table_fmt, file = "acme_table_fmt.csv", row.names = TRUE )

# Table S9: Mediation analysis with multilingual sample ---------------------------

df_multi_cdi_infancy_g <- almmmulti[ , c("cdi_raw", "age", "education_year", "bilingual", "music_infant_total_times", "emq_g")]
df_multi_cdi_infancy_g <- na.omit(df_multi_cdi_infancy_g)
mxa_multi_cdi_infancy_g <- lm(emq_g ~ age + education_year + bilingual + music_infant_total_times, data=df_multi_cdi_infancy_g)
ymxa_multi_cdi_infancy_g <- lm(cdi_raw ~ age + education_year + bilingual + music_infant_total_times + emq_g, data=df_multi_cdi_infancy_g)

set.seed(1000)
m1a_multi_cdi_infancy_g <- mediate(mxa_multi_cdi_infancy_g, ymxa_multi_cdi_infancy_g, 
                             treat="music_infant_total_times",
                             mediator="emq_g", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_multi_cdi_infancy_g)
summary(mxa_multi_cdi_infancy_g)
summary(ymxa_multi_cdi_infancy_g)

#

df_multi_cdi_concurrent_g <- almmmulti[ , c("cdi_raw", "age", "education_year", "bilingual", "music_current_total_times", "emq_g")]
df_multi_cdi_concurrent_g <- na.omit(df_multi_cdi_concurrent_g)
mxa_multi_cdi_concurrent_g <- lm(emq_g ~ age + education_year + bilingual + music_current_total_times, data=df_multi_cdi_concurrent_g)
ymxa_multi_cdi_concurrent_g <- lm(cdi_raw ~ age + education_year + bilingual + music_current_total_times + emq_g, data=df_multi_cdi_concurrent_g)

set.seed(1000)
m1a_multi_cdi_concurrent_g <- mediate(mxa_multi_cdi_concurrent_g, ymxa_multi_cdi_concurrent_g, 
                                treat="music_current_total_times",
                                mediator="emq_g", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_multi_cdi_concurrent_g)
summary(mxa_multi_cdi_concurrent_g)
summary(ymxa_multi_cdi_concurrent_g)

#

cdi_cumulative_g <- lm(cdi_raw ~ age + education_year + bilingual * music_total_times, data = almmmulti) 

df_multi_cdi_cumulative_g <- almmmulti[ , c("cdi_raw", "age", "education_year", "bilingual", "music_total_times", "emq_g")]
df_multi_cdi_cumulative_g <- na.omit(df_multi_cdi_cumulative_g)
mxa_multi_cdi_cumulative_g <- lm(emq_g ~ age + education_year + bilingual + music_total_times, data=df_multi_cdi_cumulative_g)
ymxa_multi_cdi_cumulative_g <- lm(cdi_raw ~ age + education_year + bilingual + music_total_times + emq_g, data=df_multi_cdi_cumulative_g)

set.seed(1000)
m1a_multi_cdi_cumulative_g <- mediate(mxa_multi_cdi_cumulative_g, ymxa_multi_cdi_cumulative_g, 
                                treat="music_total_times",
                                mediator="emq_g", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_multi_cdi_cumulative_g)
summary(mxa_multi_cdi_cumulative_g)
summary(ymxa_multi_cdi_cumulative_g)

# 

df_multi_lui_infancy_g <- almmmulti[ , c("lui_raw", "age", "education_year", "bilingual", "music_infant_total_times", "emq_g")]
df_multi_lui_infancy_g <- na.omit(df_multi_lui_infancy_g)
mxa_multi_lui_infancy_g <- lm(emq_g ~ age + education_year + bilingual + music_infant_total_times, data=df_multi_lui_infancy_g)
ymxa_multi_lui_infancy_g <- lm(lui_raw ~ age + education_year + bilingual + music_infant_total_times + emq_g, data=df_multi_lui_infancy_g)

set.seed(1000)
m1a_multi_lui_infancy_g <- mediate(mxa_multi_lui_infancy_g, ymxa_multi_lui_infancy_g, 
                             treat="music_infant_total_times",
                             mediator="emq_g", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_multi_lui_infancy_g)
summary(mxa_multi_lui_infancy_g)
summary(ymxa_multi_lui_infancy_g)

#

df_multi_lui_concurrent_g <- almmmulti[ , c("lui_raw", "age", "education_year", "bilingual", "music_current_total_times", "emq_g")]
df_multi_lui_concurrent_g <- na.omit(df_multi_lui_concurrent_g)
mxa_multi_lui_concurrent_g <- lm(emq_g ~ age + education_year + bilingual + music_current_total_times, data=df_multi_lui_concurrent_g)
ymxa_multi_lui_concurrent_g <- lm(lui_raw ~ age + education_year + bilingual + music_current_total_times + emq_g, data=df_multi_lui_concurrent_g)

set.seed(1000)
m1a_multi_lui_concurrent_g <- mediate(mxa_multi_lui_concurrent_g, ymxa_multi_lui_concurrent_g, 
                                treat="music_current_total_times",
                                mediator="emq_g", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_multi_lui_concurrent_g)
summary(mxa_multi_lui_concurrent_g)
summary(ymxa_multi_lui_concurrent_g)

#

lui_cumulative_g <- lm(lui_raw ~ age + education_year + bilingual * music_total_times, data = almmmulti) 

df_multi_lui_cumulative_g <- almmmulti[ , c("lui_raw", "age", "education_year", "bilingual", "music_total_times", "emq_g")]
df_multi_lui_cumulative_g <- na.omit(df_multi_lui_cumulative_g)
mxa_multi_lui_cumulative_g <- lm(emq_g ~ age + education_year + bilingual + music_total_times, data=df_multi_lui_cumulative_g)
ymxa_multi_lui_cumulative_g <- lm(lui_raw ~ age + education_year + bilingual + music_total_times + emq_g, data=df_multi_lui_cumulative_g)

set.seed(1000)
m1a_multi_lui_cumulative_g <- mediate(mxa_multi_lui_cumulative_g, ymxa_multi_lui_cumulative_g, 
                                treat="music_total_times",
                                mediator="emq_g", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_multi_lui_cumulative_g)
summary(mxa_multi_lui_cumulative_g)
summary(ymxa_multi_lui_cumulative_g)

# 
df_multi_cdi_infancy_pa <- almmmulti[ , c("cdi_raw", "age", "education_year", "bilingual", "music_infant_total_times", "emq_pa")]
df_multi_cdi_infancy_pa <- na.omit(df_multi_cdi_infancy_pa)
mxa_multi_cdi_infancy_pa <- lm(emq_pa ~ age + education_year + bilingual + music_infant_total_times, data=df_multi_cdi_infancy_pa)
ymxa_multi_cdi_infancy_pa <- lm(cdi_raw ~ age + education_year + bilingual + music_infant_total_times + emq_pa, data=df_multi_cdi_infancy_pa)

set.seed(1000)
m1a_multi_cdi_infancy_pa <- mediate(mxa_multi_cdi_infancy_pa, ymxa_multi_cdi_infancy_pa, 
                              treat="music_infant_total_times",
                              mediator="emq_pa", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_multi_cdi_infancy_pa)
summary(mxa_multi_cdi_infancy_pa)
summary(ymxa_multi_cdi_infancy_pa)

#

df_multi_cdi_concurrent_pa <- almmmulti[ , c("cdi_raw", "age", "education_year", "bilingual", "music_current_total_times", "emq_pa")]
df_multi_cdi_concurrent_pa <- na.omit(df_multi_cdi_concurrent_pa)
mxa_multi_cdi_concurrent_pa <- lm(emq_pa ~ age + education_year + bilingual + music_current_total_times, data=df_multi_cdi_concurrent_pa)
ymxa_multi_cdi_concurrent_pa <- lm(cdi_raw ~ age + education_year + bilingual + music_current_total_times + emq_pa, data=df_multi_cdi_concurrent_pa)

set.seed(1000)
m1a_multi_cdi_concurrent_pa <- mediate(mxa_multi_cdi_concurrent_pa, ymxa_multi_cdi_concurrent_pa, 
                                 treat="music_current_total_times",
                                 mediator="emq_pa", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_multi_cdi_concurrent_pa)
summary(mxa_multi_cdi_concurrent_pa)
summary(ymxa_multi_cdi_concurrent_pa)

#

cdi_cumulative_pa <- lm(cdi_raw ~ age + education_year + bilingual * music_total_times, data = almmmulti) 

df_multi_cdi_cumulative_pa <- almmmulti[ , c("cdi_raw", "age", "education_year", "bilingual", "music_total_times", "emq_pa")]
df_multi_cdi_cumulative_pa <- na.omit(df_multi_cdi_cumulative_pa)
mxa_multi_cdi_cumulative_pa <- lm(emq_pa ~ age + education_year + bilingual + music_total_times, data=df_multi_cdi_cumulative_pa)
ymxa_multi_cdi_cumulative_pa <- lm(cdi_raw ~ age + education_year + bilingual + music_total_times + emq_pa, data=df_multi_cdi_cumulative_pa)

set.seed(1000)
m1a_multi_cdi_cumulative_pa <- mediate(mxa_multi_cdi_cumulative_pa, ymxa_multi_cdi_cumulative_pa, 
                                 treat="music_total_times",
                                 mediator="emq_pa", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_multi_cdi_cumulative_pa)
summary(mxa_multi_cdi_cumulative_pa)
summary(ymxa_multi_cdi_cumulative_pa)

# 

df_multi_lui_infancy_pa <- almmmulti[ , c("lui_raw", "age", "education_year", "bilingual", "music_infant_total_times", "emq_pa")]
df_multi_lui_infancy_pa <- na.omit(df_multi_lui_infancy_pa)
mxa_multi_lui_infancy_pa <- lm(emq_pa ~ age + education_year + bilingual + music_infant_total_times, data=df_multi_lui_infancy_pa)
ymxa_multi_lui_infancy_pa <- lm(lui_raw ~ age + education_year + bilingual + music_infant_total_times + emq_pa, data=df_multi_lui_infancy_pa)

set.seed(1000)
m1a_multi_lui_infancy_pa <- mediate(mxa_multi_lui_infancy_pa, ymxa_multi_lui_infancy_pa, 
                              treat="music_infant_total_times",
                              mediator="emq_pa", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_multi_lui_infancy_pa)
summary(mxa_multi_lui_infancy_pa)
summary(ymxa_multi_lui_infancy_pa)

#

df_multi_lui_concurrent_pa <- almmmulti[ , c("lui_raw", "age", "education_year", "bilingual", "music_current_total_times", "emq_pa")]
df_multi_lui_concurrent_pa <- na.omit(df_multi_lui_concurrent_pa)
mxa_multi_lui_concurrent_pa <- lm(emq_pa ~ age + education_year + bilingual + music_current_total_times, data=df_multi_lui_concurrent_pa)
ymxa_multi_lui_concurrent_pa <- lm(lui_raw ~ age + education_year + bilingual + music_current_total_times + emq_pa, data=df_multi_lui_concurrent_pa)

set.seed(1000)
m1a_multi_lui_concurrent_pa <- mediate(mxa_multi_lui_concurrent_pa, ymxa_multi_lui_concurrent_pa, 
                                 treat="music_current_total_times",
                                 mediator="emq_pa", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_multi_lui_concurrent_pa)
summary(mxa_multi_lui_concurrent_pa)
summary(ymxa_multi_lui_concurrent_pa)

#

lui_cumulative_pa <- lm(lui_raw ~ age + education_year + bilingual * music_total_times, data = almmmulti) 

df_multi_lui_cumulative_pa <- almmmulti[ , c("lui_raw", "age", "education_year", "bilingual", "music_total_times", "emq_pa")]
df_multi_lui_cumulative_pa <- na.omit(df_multi_lui_cumulative_pa)
mxa_multi_lui_cumulative_pa <- lm(emq_pa ~ age + education_year + bilingual + music_total_times, data=df_multi_lui_cumulative_pa)
ymxa_multi_lui_cumulative_pa <- lm(lui_raw ~ age + education_year + bilingual + music_total_times + emq_pa, data=df_multi_lui_cumulative_pa)

set.seed(1000)
m1a_multi_lui_cumulative_pa <- mediate(mxa_multi_lui_cumulative_pa, ymxa_multi_lui_cumulative_pa, 
                                 treat="music_total_times",
                                 mediator="emq_pa", sims=5000, boot=TRUE, boot.ci.type="bca") 
summary(m1a_multi_lui_cumulative_pa)
summary(mxa_multi_lui_cumulative_pa)
summary(ymxa_multi_lui_cumulative_pa)

# Build ACME table

# Put all mediation results into a named list 
med_list_multi <- list(
  m1a_multi_cdi_infancy_g = m1a_multi_cdi_infancy_g,
  m1a_multi_cdi_concurrent_g = m1a_multi_cdi_concurrent_g,
  m1a_multi_cdi_cumulative_g = m1a_multi_cdi_cumulative_g,
  m1a_multi_lui_infancy_g = m1a_multi_lui_infancy_g,
  m1a_multi_lui_concurrent_g = m1a_multi_lui_concurrent_g,
  m1a_multi_lui_cumulative_g = m1a_multi_lui_cumulative_g,
  m1a_multi_cdi_infancy_pa = m1a_multi_cdi_infancy_pa,
  m1a_multi_cdi_concurrent_pa = m1a_multi_cdi_concurrent_pa,
  m1a_multi_cdi_cumulative_pa = m1a_multi_cdi_cumulative_pa,
  m1a_multi_lui_infancy_pa = m1a_multi_lui_infancy_pa,
  m1a_multi_lui_concurrent_pa = m1a_multi_lui_concurrent_pa,
  m1a_multi_lui_cumulative_pa = m1a_multi_lui_cumulative_pa
)

# Replace row labels with human-readable labels 

labels <- c("Infancy music → Gross motor → Vocabulary", 
            "Concurrent music → Gross motor → Vocabulary",
            "Cumulative music → Gross motor → Vocabulary",
            "Infancy music → Gross motor → Pragmatic development", 
            "Concurrent music → Gross motor → Pragmatic development",
            "Cumulative music → Gross motor → Pragmatic development",
            "Infancy music → Perception-action integration → Vocabulary", 
            "Concurrent music → Perception-action integration → Vocabulary",
            "Cumulative music → Perception-action integration → Vocabulary",
            "Infancy music → Perception-action integration → Pragmatic development", 
            "Concurrent music → Perception-action integration → Pragmatic development",
            "Cumulative music → Perception-action integration → Pragmatic development")

# Build table: one row per model
acme_table_multi <- do.call(
  rbind,
  Map(extract_acme_row, med_list_multi, labels)
)

# Format for manuscript (rounded ACME, CI in one column, journal-style p)
acme_table_multi_fmt <- within(acme_table_multi, {
  ACME <- round(ACME, 3)
  CI   <- paste0("[", round(CI_low, 3), ", ", round(CI_high, 3), "]")
  p    <- ifelse(p < .001, "< .001", format(round(p, 3), nsmall = 3))
})

acme_table_multi_fmt <- acme_table_multi_fmt[, c("Model", "ACME", "CI", "p")]

write.csv(acme_table_multi_fmt, file = "acme_table_multi_fmt.csv", row.names = TRUE )


# Sensitivity check: Table S6 multilingual exposure as continuous variable ---------
# associations between music and child outcomes 
cdi_infancy_cont <- lm(cdi_raw ~ age + education_year + child_exposure + music_infant_total_times, data = almmsurvey) 
cdi_concurrent_cont <- lm(cdi_raw ~ age + education_year + child_exposure + music_current_total_times, data = almmsurvey) 
cdi_cumulative_cont <- lm(cdi_raw ~ age + education_year + child_exposure + music_total_times, data = almmsurvey) 
summary(cdi_infancy_cont)
summary(cdi_concurrent_cont)
summary(cdi_cumulative_cont)

lui_infancy_cont <- lm(lui_raw ~ age + education_year + child_exposure + music_infant_total_times, data = almmsurvey) 
lui_concurrent_cont <- lm(lui_raw ~ age + education_year + child_exposure + music_current_total_times, data = almmsurvey) 
lui_cumulative_cont <- lm(lui_raw ~ age + education_year + child_exposure + music_total_times, data = almmsurvey) 
summary(lui_infancy_cont)
summary(lui_concurrent_cont)
summary(lui_cumulative_cont)

emq_g_infancy_cont <- lm(emq_g ~ age + education_year + child_exposure + music_infant_total_times, data = almmsurvey) 
emq_g_concurrent_cont <- lm(emq_g ~ age + education_year + child_exposure + music_current_total_times, data = almmsurvey) 
emq_g_cumulative_cont <- lm(emq_g ~ age + education_year + child_exposure + music_total_times, data = almmsurvey) 
summary(emq_g_infancy_cont)
summary(emq_g_concurrent_cont)
summary(emq_g_cumulative_cont)

emq_pa_infancy_cont <- lm(emq_pa ~ age + education_year + child_exposure + music_infant_total_times, data = almmsurvey) 
emq_pa_concurrent_cont <- lm(emq_pa ~ age + education_year + child_exposure + music_current_total_times, data = almmsurvey) 
emq_pa_cumulative_cont <- lm(emq_pa ~ age + education_year + child_exposure + music_total_times, data = almmsurvey) 
summary(emq_pa_infancy_cont)
summary(emq_pa_concurrent_cont)
summary(emq_pa_cumulative_cont)

stars <- c(`***` = .001, `**` = .01, `*` = .05, `~` = .1)
modelsummary(
  list("Model 1" = cdi_infancy_cont, "Model 2" = cdi_concurrent_cont, "Model 3" = cdi_cumulative_cont,
       "Model 4" = lui_infancy_cont, "Model 5" = lui_concurrent_cont, "Model 6" = lui_cumulative_cont,
       "Model 7" = emq_g_infancy_cont, "Model 8" = emq_g_concurrent_cont, "Model 9" = emq_g_cumulative_cont,
       "Model 10" = emq_pa_infancy_cont, "Model 11" = emq_pa_concurrent_cont, "Model 12" = emq_pa_cumulative_cont),
  statistic = "({std.error})",  # Show standard errors in parentheses
  stars = stars,
  fmt = 2,                      # Round all numeric values to 2 decimal places
  output = "/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/tableS6_exposurecont_regression.docx"
)

# interaction between language exposure group and music 

cdi_infancy_int_cont <- lm(cdi_raw ~ age + education_year + child_exposure * music_infant_total_times, data = almmsurvey) 
cdi_concurrent_int_cont <- lm(cdi_raw ~ age + education_year + child_exposure * music_current_total_times, data = almmsurvey) 
cdi_cumulative_int_cont <- lm(cdi_raw ~ age + education_year + child_exposure * music_total_times, data = almmsurvey) 
summary(cdi_infancy_int_cont)
summary(cdi_concurrent_int_cont)
summary(cdi_cumulative_int_cont)

lui_infancy_int_cont <- lm(lui_raw ~ age + education_year + child_exposure * music_infant_total_times, data = almmsurvey) 
summary(lui_infancy_int_cont)
lui_concurrent_int_cont <- lm(lui_raw ~ age + education_year + child_exposure * music_current_total_times, data = almmsurvey) 
summary(lui_concurrent_int_cont)
lui_cumulative_int_cont <- lm(lui_raw ~ age + education_year + child_exposure * music_total_times, data = almmsurvey) 
summary(lui_cumulative_int_cont)

emq_g_infancy_int_cont <- lm(emq_g ~ age + education_year + child_exposure * music_infant_total_times, data = almmsurvey) 
summary(emq_g_infancy_int_cont)
emq_g_concurrent_int_cont <- lm(emq_g ~ age + education_year + child_exposure * music_current_total_times, data = almmsurvey) 
summary(emq_g_concurrent_int_cont)
emq_g_cumulative_int_cont <- lm(emq_g ~ age + education_year + child_exposure * music_total_times, data = almmsurvey) 
summary(emq_g_cumulative_int_cont)

emq_pa_infancy_int_cont <- lm(emq_pa ~ age + education_year + child_exposure * music_infant_total_times, data = almmsurvey) 
summary(emq_pa_infancy_int_cont)
emq_pa_concurrent_int_cont <- lm(emq_pa ~ age + education_year + child_exposure * music_current_total_times, data = almmsurvey) 
summary(emq_pa_concurrent_int_cont)
emq_pa_cumulative_int_cont <- lm(emq_pa ~ age + education_year + child_exposure * music_total_times, data = almmsurvey) 
summary(emq_pa_cumulative_int_cont)

stars <- c(`***` = .001, `**` = .01, `*` = .05, `~` = .1)
modelsummary(
  list("Model 1" = cdi_infancy_int_cont, "Model 2" = cdi_concurrent_int_cont, "Model 3" = cdi_cumulative_int_cont,
       "Model 4" = lui_infancy_int_cont, "Model 5" = lui_concurrent_int_cont, "Model 6" = lui_cumulative_int_cont,
       "Model 7" = emq_g_infancy_int_cont, "Model 8" = emq_g_concurrent_int_cont, "Model 9" = emq_g_cumulative_int_cont,
       "Model 10" = emq_pa_infancy_int_cont, "Model 11" = emq_pa_concurrent_int_cont, "Model 12" = emq_pa_cumulative_int_cont),
  statistic = "({std.error})",  # Show standard errors in parentheses
  stars = stars,
  fmt = 2,                      # Round all numeric values to 2 decimal places
  output = "/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/tableS7_regression_int_cont.docx"
)

# Sensitivity check (Table S2 & S3): controlling for cohort membership ---------

# associations between music and child outcomes 

cdi_infancy_cont_cohort <- lm(cdi_raw ~ age + education_year + bilingual + lab + music_infant_total_times, data = almmlabsurvey) 
cdi_concurrent_cont_cohort <- lm(cdi_raw ~ age + education_year + bilingual + lab + music_current_total_times, data = almmlabsurvey) 
cdi_cumulative_cont_cohort <- lm(cdi_raw ~ age + education_year + bilingual + lab + music_total_times, data = almmlabsurvey) 
summary(cdi_infancy_cont_cohort)
summary(cdi_concurrent_cont_cohort)
summary(cdi_cumulative_cont_cohort)

lui_infancy_cont_cohort <- lm(lui_raw ~ age + education_year + bilingual + lab + music_infant_total_times, data = almmlabsurvey) 
lui_concurrent_cont_cohort <- lm(lui_raw ~ age + education_year + bilingual + lab + music_current_total_times, data = almmlabsurvey) 
lui_cumulative_cont_cohort <- lm(lui_raw ~ age + education_year + bilingual + lab + music_total_times, data = almmlabsurvey) 
summary(lui_infancy_cont_cohort)
summary(lui_concurrent_cont_cohort)
summary(lui_cumulative_cont_cohort)

emq_g_infancy_cont_cohort <- lm(emq_g ~ age + education_year + bilingual + lab + music_infant_total_times, data = almmlabsurvey) 
emq_g_concurrent_cont_cohort <- lm(emq_g ~ age + education_year + bilingual + lab + music_current_total_times, data = almmlabsurvey) 
emq_g_cumulative_cont_cohort <- lm(emq_g ~ age + education_year + bilingual + lab + music_total_times, data = almmlabsurvey) 
summary(emq_g_infancy_cont_cohort)
summary(emq_g_concurrent_cont_cohort)
summary(emq_g_cumulative_cont_cohort)

emq_pa_infancy_cont_cohort <- lm(emq_pa ~ age + education_year + bilingual + lab + music_infant_total_times, data = almmlabsurvey) 
emq_pa_concurrent_cont_cohort <- lm(emq_pa ~ age + education_year + bilingual + lab + music_current_total_times, data = almmlabsurvey) 
emq_pa_cumulative_cont_cohort <- lm(emq_pa ~ age + education_year + bilingual + lab + music_total_times, data = almmlabsurvey) 
summary(emq_pa_infancy_cont_cohort)
summary(emq_pa_concurrent_cont_cohort)
summary(emq_pa_cumulative_cont_cohort)

stars <- c(`***` = .001, `**` = .01, `*` = .05, `~` = .1)

gof_map <- data.frame(
  raw   = c("nobs", "r.squared", "adj.r.squared", "statistic"),
  clean = c("N", "R\u00b2", "Adj. R\u00b2", "F"),
  fmt   = c(0, 2, 2, 2),
  stringsAsFactors = FALSE
)

modelsummary(
  list("Model 1" = cdi_infancy_cont_cohort, "Model 2" = cdi_concurrent_cont_cohort, "Model 3" = cdi_cumulative_cont_cohort,
       "Model 4" = lui_infancy_cont_cohort, "Model 5" = lui_concurrent_cont_cohort, "Model 6" = lui_cumulative_cont_cohort,
       "Model 7" = emq_g_infancy_cont_cohort, "Model 8" = emq_g_concurrent_cont_cohort, "Model 9" = emq_g_cumulative_cont_cohort,
       "Model 10" = emq_pa_infancy_cont_cohort, "Model 11" = emq_pa_concurrent_cont_cohort, "Model 12" = emq_pa_cumulative_cont_cohort),
  statistic = "({std.error})",  # Show standard errors in parentheses
  stars = stars,
  fmt = 2,                      # Round all numeric values to 2 decimal places
  output = "/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/tableS2_cohortcontrol_regression.docx"
)

# interaction between English exposure and music 

cdi_infancy_int_cont_cohort <- lm(cdi_raw ~ age + education_year + lab + bilingual * music_infant_total_times, data = almmlabsurvey) 
cdi_concurrent_int_cont_cohort <- lm(cdi_raw ~ age + education_year + lab + bilingual * music_current_total_times, data = almmlabsurvey) 
cdi_cumulative_int_cont_cohort <- lm(cdi_raw ~ age + education_year + lab + bilingual * music_total_times, data = almmlabsurvey) 
summary(cdi_infancy_int_cont_cohort)
summary(cdi_concurrent_int_cont_cohort)
summary(cdi_cumulative_int_cont_cohort)

lui_infancy_int_cont_cohort <- lm(lui_raw ~ age + education_year + lab + bilingual * music_infant_total_times, data = almmlabsurvey) 
summary(lui_infancy_int_cont_cohort)
lui_concurrent_int_cont_cohort <- lm(lui_raw ~ age + education_year + lab + bilingual * music_current_total_times, data = almmlabsurvey) 
summary(lui_concurrent_int_cont_cohort)
lui_cumulative_int_cont_cohort <- lm(lui_raw ~ age + education_year + lab + bilingual * music_total_times, data = almmlabsurvey) 
summary(lui_cumulative_int_cont_cohort)

emq_g_infancy_int_cont_cohort <- lm(emq_g ~ age + education_year + lab + bilingual * music_infant_total_times, data = almmlabsurvey) 
summary(emq_g_infancy_int_cont_cohort)
emq_g_concurrent_int_cont_cohort <- lm(emq_g ~ age + education_year + lab + bilingual * music_current_total_times, data = almmlabsurvey) 
summary(emq_g_concurrent_int_cont_cohort)
emq_g_cumulative_int_cont_cohort <- lm(emq_g ~ age + education_year + lab + bilingual * music_total_times, data = almmlabsurvey) 
summary(emq_g_cumulative_int_cont_cohort)

emq_pa_infancy_int_cont_cohort <- lm(emq_pa ~ age + education_year + lab + bilingual * music_infant_total_times, data = almmlabsurvey) 
summary(emq_pa_infancy_int_cont_cohort)
emq_pa_concurrent_int_cont_cohort <- lm(emq_pa ~ age + education_year + lab + bilingual * music_current_total_times, data = almmlabsurvey) 
summary(emq_pa_concurrent_int_cont_cohort)
emq_pa_cumulative_int_cont_cohort <- lm(emq_pa ~ age + education_year + lab + bilingual * music_total_times, data = almmlabsurvey) 
summary(emq_pa_cumulative_int_cont_cohort)

stars <- c(`***` = .001, `**` = .01, `*` = .05, `~` = .1)

gof_map <- data.frame(
  raw   = c("nobs", "r.squared", "adj.r.squared", "statistic"),
  clean = c("N", "R\u00b2", "Adj. R\u00b2", "F"),
  fmt   = c(0, 2, 2, 2),
  stringsAsFactors = FALSE
)

modelsummary(
  list("Model 1" = cdi_infancy_int_cont_cohort, "Model 2" = cdi_concurrent_int_cont_cohort, "Model 3" = cdi_cumulative_int_cont_cohort,
       "Model 4" = lui_infancy_int_cont_cohort, "Model 5" = lui_concurrent_int_cont_cohort, "Model 6" = lui_cumulative_int_cont_cohort,
       "Model 7" = emq_g_infancy_int_cont_cohort, "Model 8" = emq_g_concurrent_int_cont_cohort, "Model 9" = emq_g_cumulative_int_cont_cohort,
       "Model 10" = emq_pa_infancy_int_cont_cohort, "Model 11" = emq_pa_concurrent_int_cont_cohort, "Model 12" = emq_pa_cumulative_int_cont_cohort),
  statistic = "({std.error})",  # Show standard errors in parentheses
  stars = stars,
  fmt = 2,                      # Round all numeric values to 2 decimal places
  output = "/Users/ranwei/Dropbox (Personal)/ALMM/ALMM data/tableS3_regression_int_cont_cohort.docx"
)


