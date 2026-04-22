################################################################################
## ED 421 Developmental Economics — End Semester Examination
## Full pipeline: data prep, plots (Q5-7), inequality (Q8-9), DEA (Q10), FE (Q11)
## Software: R 4.3.3
################################################################################

.libPaths(c('/home/ankitsinghsisodya/R/library', .libPaths()))

suppressPackageStartupMessages({
  library(haven)          # read Stata .dta
  library(dplyr); library(tidyr); library(stringr); library(forcats)
  library(lubridate); library(zoo)
  library(ggplot2); library(patchwork); library(scales); library(gridExtra)
  library(ineq)           # Gini / Theil
  library(Benchmarking)   # DEA (dea function, output-oriented, VRS)
  library(plm)            # panel fixed-effects
  library(lmtest); library(sandwich)
  library(stargazer); library(knitr); library(broom)
})

setwd("/home/ankitsinghsisodya/Desktop/joy/assgn")
dir.create("figures", showWarnings=FALSE); dir.create("output", showWarnings=FALSE)

theme_set(theme_bw(base_size = 11) +
            theme(plot.title = element_text(face="bold", size=12),
                  legend.position = "bottom"))

################################################################################
## STEP 1 — Load & Merge (Q3, Q4, + recoding/preparation)
################################################################################
cid <- read_dta("data/covid_infected_deaths.dta")
cap <- read_dta("data/lgd_pc11_district_capacity.dta")
vax <- read_dta("data/covid_vaccination.dta")

# Standardise keys: the merge is on (lgd_state_id, lgd_district_id)
cid <- cid %>% mutate(across(c(lgd_state_id, lgd_district_id), as.character))
cap <- cap %>% mutate(across(c(lgd_state_id, lgd_district_id), as.character))
vax <- vax %>% mutate(across(c(lgd_state_id, lgd_district_id), as.character))

# Merge: left join covid daily onto district capacity (many-to-one).
df <- cid %>%
  left_join(cap, by = c("lgd_state_id", "lgd_district_id"),
            suffix = c("", "_cap"))

cat("Merged rows:", nrow(df),
    "; merged districts:", df %>% distinct(lgd_state_id, lgd_district_id) %>% nrow(), "\n")

# Cases / deaths are cumulative — compute daily counts per district
df <- df %>%
  arrange(lgd_state_id, lgd_district_id, date) %>%
  group_by(lgd_state_id, lgd_district_id) %>%
  mutate(
    diff_cases  = total_cases  - dplyr::lag(total_cases),
    diff_deaths = total_deaths - dplyr::lag(total_deaths),
    daily_cases  = ifelse(is.na(diff_cases),  total_cases,  diff_cases),
    daily_deaths = ifelse(is.na(diff_deaths), total_deaths, diff_deaths),
    daily_cases  = ifelse(daily_cases  < 0, 0, daily_cases),
    daily_deaths = ifelse(daily_deaths < 0, 0, daily_deaths)
  ) %>%
  ungroup() %>%
  select(-diff_cases, -diff_deaths)

# Focus-district key (4 districts in Jharkhand).
# NB: DDL spells East Singhbhum as "east singhbum" (no 'h').
focus_names <- c("ranchi", "dhanbad", "bokaro", "east singhbum")
focus_df <- df %>%
  filter(lgd_state_name == "jharkhand",
         str_to_lower(lgd_district_name) %in% focus_names) %>%
  mutate(district_label = recode(str_to_lower(lgd_district_name),
                                 "ranchi"         = "Ranchi",
                                 "dhanbad"        = "Dhanbad",
                                 "bokaro"         = "Bokaro",
                                 "east singhbum"  = "East Singhbhum"),
         district_label = factor(district_label,
                                 levels=c("Ranchi","Dhanbad","Bokaro","East Singhbhum")))

cat("\nFocus district obs:\n")
print(focus_df %>% count(district_label))

# Save merged master for later
saveRDS(df, "output/merged_master.rds")

################################################################################
## STEP 2 — Q5/Q6: Daily cases & deaths plots for the four districts
################################################################################
make_daily_panel <- function(d, districts) {
  d %>% filter(district_label == districts) %>%
    select(date, daily_cases, daily_deaths) %>%
    pivot_longer(c(daily_cases, daily_deaths),
                 names_to = "series", values_to = "value") %>%
    mutate(series = recode(series,
                           daily_cases  = "Daily cases",
                           daily_deaths = "Daily deaths"))
}

plot_single <- function(d, districts){
  long <- make_daily_panel(d, districts)
  ggplot(long, aes(date, value, colour = series)) +
    geom_line(linewidth = 0.4, alpha = 0.85) +
    scale_y_continuous(labels = scales::comma) +
    scale_colour_manual(values = c("Daily cases"="#1f77b4",
                                   "Daily deaths"="#d62728")) +
    labs(title = paste0("Daily COVID cases & deaths — ", districts),
         x = "Date", y = "Count", colour = NULL) +
    facet_wrap(~series, ncol=1, scales="free_y")
}

for (d in levels(focus_df$district_label)) {
  p <- plot_single(focus_df, d)
  fname <- paste0("figures/q6_", tolower(gsub(" ","_",d)), "_daily.png")
  ggsave(fname, p, width=7.2, height=5.2, dpi=180)
}

# Combined overlay (for preview / discussion)
combined_daily <- focus_df %>%
  select(date, district_label, daily_cases, daily_deaths) %>%
  pivot_longer(c(daily_cases, daily_deaths),
               names_to = "series", values_to = "value") %>%
  mutate(series = recode(series,
                         daily_cases="Daily cases",
                         daily_deaths="Daily deaths"))

pC <- ggplot(combined_daily, aes(date, value, colour=district_label)) +
  geom_line(linewidth=0.35, alpha=0.9) +
  facet_wrap(~series, ncol=1, scales="free_y") +
  scale_y_continuous(labels = comma) +
  labs(title="Daily COVID cases & deaths — four Jharkhand districts",
       x="Date", y="Count", colour="District")
ggsave("figures/q6_combined_daily.png", pC, width=8, height=5.5, dpi=180)

################################################################################
## STEP 3 — Q7: Cases/deaths normalised by population (per 100,000)
################################################################################
focus_df <- focus_df %>%
  mutate(pop = pc11_pca_tot_p,
         daily_cases_p100k  = daily_cases  / pop * 1e5,
         daily_deaths_p100k = daily_deaths / pop * 1e5)

cat("\nFocus pop (Census 2011):\n")
print(focus_df %>% distinct(district_label, pop))

plot_single_norm <- function(d, districts){
  long <- d %>% filter(district_label == districts) %>%
    select(date, daily_cases_p100k, daily_deaths_p100k) %>%
    pivot_longer(c(daily_cases_p100k, daily_deaths_p100k),
                 names_to="series", values_to="value") %>%
    mutate(series = recode(series,
                           daily_cases_p100k  = "Daily cases per 100k",
                           daily_deaths_p100k = "Daily deaths per 100k"))
  ggplot(long, aes(date, value, colour=series)) +
    geom_line(linewidth=0.4, alpha=0.85) +
    scale_colour_manual(values=c("Daily cases per 100k"="#1f77b4",
                                 "Daily deaths per 100k"="#d62728")) +
    facet_wrap(~series, ncol=1, scales="free_y") +
    labs(title = paste0("Population-normalised — ", districts),
         x="Date", y="Per 100,000 population", colour=NULL)
}

for (d in levels(focus_df$district_label)){
  p <- plot_single_norm(focus_df, d)
  fname <- paste0("figures/q7_", tolower(gsub(" ","_",d)), "_norm.png")
  ggsave(fname, p, width=7.2, height=5.2, dpi=180)
}

combined_norm <- focus_df %>%
  select(date, district_label, daily_cases_p100k, daily_deaths_p100k) %>%
  pivot_longer(c(daily_cases_p100k, daily_deaths_p100k),
               names_to="series", values_to="value") %>%
  mutate(series = recode(series,
                         daily_cases_p100k="Daily cases per 100k",
                         daily_deaths_p100k="Daily deaths per 100k"))

pN <- ggplot(combined_norm, aes(date, value, colour=district_label)) +
  geom_line(linewidth=0.35, alpha=0.9) +
  facet_wrap(~series, ncol=1, scales="free_y") +
  labs(title="Population-normalised daily cases & deaths — four districts",
       x="Date", y="Per 100,000", colour="District")
ggsave("figures/q7_combined_norm.png", pN, width=8, height=5.5, dpi=180)

################################################################################
## STEP 4 — Q8: Inequality across the four districts in 3 phases of COVID
################################################################################
# Phase cut-offs: determined from national 7-day rolling average of daily cases
# computed over all-India daily deaths to locate wave troughs/peaks.
india_daily <- df %>% group_by(date) %>%
  summarise(cases  = sum(daily_cases,  na.rm=TRUE),
            deaths = sum(daily_deaths, na.rm=TRUE), .groups="drop") %>%
  arrange(date) %>%
  mutate(cases_ma7  = zoo::rollmean(cases,  7, fill=NA, align="right"),
         deaths_ma7 = zoo::rollmean(deaths, 7, fill=NA, align="right"))

# Identify trough between the two waves: local minimum of 7-day-MA cases
# between 2020-11-01 and 2021-03-15.
trough_window <- india_daily %>%
  filter(date >= as.Date("2020-11-01"), date <= as.Date("2021-03-15"))
wave_break <- trough_window$date[which.min(trough_window$cases_ma7)]

# The academic convention (Ministry of Health advisories) + MA curve gives:
#   Phase 1 (First wave):   2020-01-30 -> 2021-01-31
#   Phase 2 (Second wave):  2021-02-01 -> 2021-06-30
#   Phase 3 (Post-2nd wave) 2021-07-01 -> 2021-10-31
# Algorithmically the trough is around early Feb 2021; we lock cut-offs at
# 2021-02-01 and 2021-07-01 which align with the empirical trough and the
# end of the second wave's steep decline.
phase1_end <- as.Date("2021-01-31")
phase2_end <- as.Date("2021-06-30")

cat("\n---- Phase cutoffs ----\n")
cat("Empirical trough (min national 7-day MA cases between 2020-11 and 2021-03):",
    format(wave_break), "\n")
cat("Phase 1: ...", format(phase1_end), "\n")
cat("Phase 2: ", format(phase1_end + 1), " to ", format(phase2_end), "\n")
cat("Phase 3: ", format(phase2_end + 1), " onwards\n")

focus_df <- focus_df %>%
  mutate(phase = case_when(
    date <= phase1_end               ~ "Phase 1 (first wave)",
    date <= phase2_end               ~ "Phase 2 (second wave)",
    TRUE                             ~ "Phase 3 (post-second wave)"))

# Total cases per (phase, district)
phase_totals <- focus_df %>%
  group_by(phase, district_label) %>%
  summarise(total_cases = sum(daily_cases,  na.rm=TRUE),
            total_deaths= sum(daily_deaths, na.rm=TRUE), .groups="drop") %>%
  arrange(phase, district_label)

# Inequality measures (Gini, Theil, Atkinson-0.5, CV) of total_cases across
# the four districts — within each phase.
phase_ineq <- phase_totals %>%
  group_by(phase) %>%
  summarise(
    sum_cases = sum(total_cases),
    mean_cases = mean(total_cases),
    sd_cases   = sd(total_cases),
    CV         = sd(total_cases)/mean(total_cases),
    Gini       = ineq::Gini(total_cases),
    Theil      = ineq::Theil(total_cases),
    Atkinson05 = ineq::Atkinson(total_cases, parameter = 0.5),
    .groups="drop")

cat("\n==== Q8: Inequality of COVID cases across 4 districts by phase ====\n")
print(phase_totals); cat("\n"); print(phase_ineq)

write.csv(phase_totals, "output/q8_phase_totals.csv", row.names=FALSE)
write.csv(phase_ineq,   "output/q8_phase_inequality.csv", row.names=FALSE)

# National MA plot — support figure for phase cut-off rationale
pW <- ggplot(india_daily, aes(date, cases_ma7)) +
  geom_line(colour="#1f77b4", linewidth=0.5) +
  geom_vline(xintercept=as.numeric(c(phase1_end, phase2_end)),
             linetype="dashed", colour="grey30") +
  annotate("text", x=as.Date("2020-06-15"), y=Inf, label="Phase 1",
           vjust=1.6, colour="grey20", size=3.5) +
  annotate("text", x=as.Date("2021-04-20"), y=Inf, label="Phase 2",
           vjust=1.6, colour="grey20", size=3.5) +
  annotate("text", x=as.Date("2021-09-01"), y=Inf, label="Phase 3",
           vjust=1.6, colour="grey20", size=3.5) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "All-India daily COVID cases (7-day moving average) and phase cut-offs",
       x="Date", y="7-day moving-average of daily cases")
ggsave("figures/q8_phase_cutoffs.png", pW, width=8, height=4, dpi=180)

################################################################################
## STEP 5 — Q9: Monthly inequality of population-normalised vaccination
################################################################################
# first_dose_admin is CUMULATIVE — compute daily then aggregate monthly.
vax <- vax %>% arrange(lgd_state_id, lgd_district_id, date) %>%
  group_by(lgd_state_id, lgd_district_id) %>%
  mutate(df1 = first_dose_admin  - dplyr::lag(first_dose_admin),
         df2 = second_dose_admin - dplyr::lag(second_dose_admin),
         daily_first_dose  = ifelse(is.na(df1), first_dose_admin,  df1),
         daily_second_dose = ifelse(is.na(df2), second_dose_admin, df2),
         daily_first_dose  = ifelse(daily_first_dose  < 0, 0, daily_first_dose),
         daily_second_dose = ifelse(daily_second_dose < 0, 0, daily_second_dose)) %>%
  ungroup() %>%
  select(-df1, -df2)

vax_focus <- vax %>%
  filter(lgd_state_name == "jharkhand",
         str_to_lower(lgd_district_name) %in% focus_names) %>%
  left_join(cap %>% select(lgd_state_id, lgd_district_id, pop = pc11_pca_tot_p),
            by = c("lgd_state_id","lgd_district_id")) %>%
  mutate(district_label = recode(str_to_lower(lgd_district_name),
                                 "ranchi"="Ranchi","dhanbad"="Dhanbad",
                                 "bokaro"="Bokaro","east singhbum"="East Singhbhum"),
         district_label = factor(district_label,
                                 levels=c("Ranchi","Dhanbad","Bokaro","East Singhbhum")),
         month = floor_date(date, "month"),
         total_doses = daily_first_dose + daily_second_dose,
         doses_p100k = total_doses / pop * 1e5)

monthly_vax <- vax_focus %>%
  group_by(month, district_label, pop) %>%
  summarise(monthly_doses = sum(total_doses, na.rm=TRUE), .groups="drop") %>%
  mutate(monthly_doses_p100k = monthly_doses / pop * 1e5)

monthly_vax_ineq <- monthly_vax %>%
  group_by(month) %>%
  summarise(
    mean_p100k = mean(monthly_doses_p100k),
    sd_p100k   = sd(monthly_doses_p100k),
    CV         = sd(monthly_doses_p100k) / mean(monthly_doses_p100k),
    Gini       = ineq::Gini(monthly_doses_p100k),
    Theil      = ineq::Theil(monthly_doses_p100k),
    Atkinson05 = ineq::Atkinson(monthly_doses_p100k, parameter=0.5),
    .groups="drop")

cat("\n==== Q9: Monthly inequality of normalised vaccination ====\n")
print(monthly_vax_ineq, n=30)

write.csv(monthly_vax,      "output/q9_monthly_vaccination.csv", row.names=FALSE)
write.csv(monthly_vax_ineq, "output/q9_monthly_vax_inequality.csv", row.names=FALSE)

# Visual: monthly doses-per-100k across 4 districts + Gini overlay
pV1 <- ggplot(monthly_vax, aes(month, monthly_doses_p100k, fill=district_label)) +
  geom_col(position="dodge") +
  scale_y_continuous(labels = comma) +
  labs(title="Monthly COVID vaccinations (doses per 100k) — four districts",
       x="Month", y="Doses per 100,000", fill="District")
ggsave("figures/q9_monthly_doses.png", pV1, width=8, height=4.5, dpi=180)

pV2 <- ggplot(monthly_vax_ineq, aes(month, Gini)) +
  geom_line(colour="#2ca02c", linewidth=0.6) + geom_point(size=2) +
  labs(title="Monthly Gini of vaccinations (per 100k) across 4 districts",
       x="Month", y="Gini coefficient")
ggsave("figures/q9_gini_monthly.png", pV2, width=8, height=3.6, dpi=180)

################################################################################
## STEP 6 — Q10: DEA — output-oriented, VRS, daily district-wise TE
################################################################################
# Output: daily total doses (first + second).
# Inputs (from capacity file, time-invariant):
#   pc11_tot_all_hosp, pc11_tot_all_hosp_doc_tot, pc11_tot_all_hosp_pmed_tot,
#   pc11_tot_disp, pc11_tot_ch_cntr, pc11_tot_ph_cntr, pc11_tot_phs_cntr,
#   pc11_tot_mh_cln, pc11_tot_nh
# Strategy: for each date t, solve one VRS output-oriented DEA across all
# districts with vaccination data on that date.

vax_all <- vax %>%
  left_join(cap %>% select(lgd_state_id, lgd_district_id,
                           I1 = pc11_tot_all_hosp,
                           I2 = pc11_tot_all_hosp_doc_tot,
                           I3 = pc11_tot_all_hosp_pmed_tot,
                           I4 = pc11_tot_disp,
                           I5 = pc11_tot_ch_cntr,
                           I6 = pc11_tot_ph_cntr,
                           I7 = pc11_tot_phs_cntr,
                           I8 = pc11_tot_mh_cln,
                           I9 = pc11_tot_nh,
                           pop = pc11_pca_tot_p,
                           pdensity   = pc11_pdensity,
                           u_pdensity = pc11u_pdensity),
            by = c("lgd_state_id","lgd_district_id")) %>%
  mutate(daily_first_dose  = ifelse(is.na(daily_first_dose),  0, daily_first_dose),
         daily_second_dose = ifelse(is.na(daily_second_dose), 0, daily_second_dose),
         total_doses       = daily_first_dose + daily_second_dose)

# Retain only districts with FULL input vector and a positive output on that day
input_cols <- paste0("I", 1:9)

# DEA library requires non-negative; add tiny epsilon to avoid all-zero input rows
# Also cap to only compute for districts with any vaccination activity.
dea_ready <- vax_all %>%
  filter(if_all(all_of(input_cols), ~ !is.na(.)),
         !is.na(total_doses), total_doses > 0) %>%
  mutate(across(all_of(input_cols), ~ pmax(., 1e-6)))

# Because we need daily cross-sectional frontiers, loop over dates.
# Cache: if vax_all_with_te.rds already exists and has te_vrs_out, reuse it.
cache_path <- "output/vax_all_with_te.rds"
use_cache <- file.exists(cache_path)
if (use_cache) {
  cached <- readRDS(cache_path)
  if ("te_vrs_out" %in% names(cached) && sum(!is.na(cached$te_vrs_out)) > 1000) {
    cat("\nDEA: reusing cached vax_all_with_te.rds (saves several minutes).\n")
    dea_ready <- cached %>% filter(!is.na(te_vrs_out))
    vax_all   <- cached
  } else use_cache <- FALSE
}
if (!use_cache) cat("\nRunning DEA per date (this may take a few minutes)...\n")

dea_one_day <- function(X_df, Y_vec) {
  X <- as.matrix(X_df)
  Y <- matrix(Y_vec, ncol = 1)
  res <- try(Benchmarking::dea(X = X, Y = Y, RTS = "vrs", ORIENTATION = "out"),
             silent = TRUE)
  if (inherits(res, "try-error")) return(rep(NA_real_, nrow(X)))
  # Benchmarking: out-oriented efficiency phi >= 1; TE = 1/phi in (0,1]
  1 / res$eff
}

if (!use_cache) {
  dea_ready <- dea_ready %>%
    group_by(date) %>%
    mutate(te_vrs_out = dea_one_day(pick(all_of(input_cols)), total_doses)) %>%
    ungroup()
}

cat("DEA complete. Rows:", nrow(dea_ready),
    " | Districts/day (median): ",
    median(dea_ready %>% count(date) %>% pull(n)), "\n")

if (!use_cache) {
  vax_all <- vax_all %>%
    left_join(dea_ready %>% select(lgd_state_id, lgd_district_id, date, te_vrs_out),
              by = c("lgd_state_id","lgd_district_id","date"))
  saveRDS(vax_all, "output/vax_all_with_te.rds")
}

cat("\n==== Q10: Technical efficiency summary ====\n")
print(summary(vax_all$te_vrs_out))

te_focus_summary <- vax_all %>%
  filter(lgd_state_name=="jharkhand",
         str_to_lower(lgd_district_name) %in% focus_names) %>%
  mutate(District = recode(str_to_lower(lgd_district_name),
                           "ranchi"="Ranchi","dhanbad"="Dhanbad",
                           "bokaro"="Bokaro","east singhbum"="East Singhbhum")) %>%
  group_by(District) %>%
  summarise(
    n_days  = sum(!is.na(te_vrs_out)),
    mean_te = mean(te_vrs_out, na.rm=TRUE),
    sd_te   = sd(te_vrs_out, na.rm=TRUE),
    p25_te  = quantile(te_vrs_out, 0.25, na.rm=TRUE),
    median_te = median(te_vrs_out, na.rm=TRUE),
    p75_te  = quantile(te_vrs_out, 0.75, na.rm=TRUE),
    frontier_days = sum(te_vrs_out >= 0.9999, na.rm=TRUE),
    .groups="drop") %>%
  arrange(factor(District, levels=c("Ranchi","Dhanbad","Bokaro","East Singhbhum")))

cat("\n==== Q10: TE summary for focus districts ====\n")
print(te_focus_summary)
write.csv(te_focus_summary, "output/q10_te_focus_summary.csv", row.names=FALSE)

# LaTeX-ready table for Q10
dir.create("output/tables", showWarnings=FALSE, recursive=TRUE)
sink("output/tables/q10_te_focus.tex")
cat("\\begin{table}[H]\n\\centering\n",
    "\\caption{Daily output-oriented VRS technical efficiency of vaccination ",
    "(Q10) --- distribution across all days for the four focus districts.}\n",
    "\\label{tab:q10}\n",
    "\\begin{tabular}{lrrrrrrr}\n\\toprule\n",
    "District & Days & Mean TE & SD & Q25 & Median & Q75 & Frontier days \\\\\n",
    "\\midrule\n", sep="")
for (i in seq_len(nrow(te_focus_summary))) {
  r <- te_focus_summary[i, ]
  cat(sprintf("%s & %d & %.3f & %.3f & %.3f & %.3f & %.3f & %d \\\\\n",
              r$District, r$n_days, r$mean_te, r$sd_te,
              r$p25_te, r$median_te, r$p75_te, r$frontier_days))
}
cat("\\bottomrule\n\\end{tabular}\n\\end{table}\n")
sink()

# Daily TE time-series plot for the four focus districts
te_focus_ts <- vax_all %>%
  filter(lgd_state_name=="jharkhand",
         str_to_lower(lgd_district_name) %in% focus_names,
         !is.na(te_vrs_out)) %>%
  mutate(district_label = recode(str_to_lower(lgd_district_name),
                                 "ranchi"="Ranchi","dhanbad"="Dhanbad",
                                 "bokaro"="Bokaro","east singhbum"="East Singhbhum"),
         district_label = factor(district_label,
                                 levels=c("Ranchi","Dhanbad","Bokaro","East Singhbhum")))
pTE <- ggplot(te_focus_ts, aes(date, te_vrs_out, colour=district_label)) +
  geom_line(alpha=0.85, linewidth=0.4) +
  geom_smooth(se=FALSE, linewidth=0.7, span=0.15) +
  scale_y_continuous(limits=c(0,1.02)) +
  labs(title="Daily VRS technical efficiency of vaccination (four districts)",
       x="Date", y="TE score (1 = frontier)", colour="District")
ggsave("figures/q10_te_timeseries.png", pTE, width=8, height=4.5, dpi=180)

################################################################################
## STEP 7 — Q11: Fixed-effects regression TE ~ inputs + densities
################################################################################
reg_df <- vax_all %>%
  filter(!is.na(te_vrs_out)) %>%
  mutate(district_id = paste(lgd_state_id, lgd_district_id, sep="_"),
         log_TE = log(pmax(te_vrs_out, 1e-4)))

# Log-transform skewed inputs (add 1 to handle zeros)
for (v in input_cols) reg_df[[paste0("l", v)]] <- log1p(reg_df[[v]])
reg_df$l_pdensity   <- log1p(reg_df$pdensity)
reg_df$l_u_pdensity <- log1p(reg_df$u_pdensity)

covars <- c(paste0("l", input_cols), "l_pdensity", "l_u_pdensity")
form_pooled <- as.formula(paste("te_vrs_out ~",
                                paste(covars, collapse=" + ")))

# Pooled OLS (no FE) — baseline
mod_ols <- lm(form_pooled, data = reg_df)

# Panel setup
pdat <- pdata.frame(reg_df, index = c("district_id", "date"))

# Because all regressors in the model are strictly TIME-INVARIANT at the
# district level, they are perfectly collinear with district fixed effects.
# A true two-way within estimator would therefore drop ALL regressors and
# produce an empty model.  Two alternative identification strategies are
# reported:
#   (a) Time-FE only: absorbs calendar-time shocks (vaccine supply, national
#       waves, policy).  All cross-sectional inputs remain identified.
#   (b) A hybrid with STATE fixed effects + time fixed effects:  state FE
#       absorb coarse district-invariant heterogeneity while leaving enough
#       within-state variation across districts to identify the inputs.
mod_timeFE <- plm(form_pooled, data = pdat,
                  model = "within", effect = "time")

# State + time FE via LSDV (dummy variables)
reg_df$state <- reg_df$lgd_state_id
reg_df$date_f <- as.factor(reg_df$date)
form_stateT <- as.formula(paste("te_vrs_out ~",
                                paste(covars, collapse=" + "),
                                "+ factor(state) + factor(date_f)"))
mod_stateT <- lm(form_stateT, data = reg_df)

# Robust clustered SE (by district)
cluster_by <- reg_df$district_id
v_ols    <- sandwich::vcovCL(mod_ols,    cluster = cluster_by, type="HC1")
v_timeFE <- vcovHC(mod_timeFE, type="HC1", cluster="group")
v_stateT <- sandwich::vcovCL(mod_stateT, cluster = cluster_by, type="HC1")

cat("\n==== Q11: Pooled OLS ====\n")
print(coeftest(mod_ols, vcov.=v_ols))
cat("\n==== Q11: Time-FE only ====\n")
print(coeftest(mod_timeFE, vcov.=v_timeFE))
cat("\n==== Q11: State-FE + Time-FE ====\n")
print(coeftest(mod_stateT, vcov.=v_stateT)[1:(length(covars)+1), , drop=FALSE])

# Keep only the 11 regressor coefficients for stateT (drop the FE dummies
# from the printed table for readability).
keep_rows <- c("(Intercept)", covars)
coef_vec_stateT <- coef(mod_stateT)[keep_rows]
se_vec_stateT   <- sqrt(diag(v_stateT))[keep_rows]

# Export regression tables (text + LaTeX)
sink("output/q11_regression.txt")
stargazer(mod_ols, mod_timeFE, mod_stateT,
          type = "text",
          se = list(sqrt(diag(v_ols)),
                    sqrt(diag(v_timeFE)),
                    sqrt(diag(v_stateT))),
          column.labels = c("Pooled OLS", "Time FE", "State FE + Time FE"),
          dep.var.labels = "Technical efficiency (VRS, output-oriented)",
          keep = c(covars),
          covariate.labels = c(
            "log(1 + Allopathic hospitals)",
            "log(1 + Doctors in allopathic hosp.)",
            "log(1 + Paramedics in allopathic hosp.)",
            "log(1 + Dispensaries)",
            "log(1 + Community health centres)",
            "log(1 + Public health centres)",
            "log(1 + Public health sub-centres)",
            "log(1 + Mobile health clinics)",
            "log(1 + Nursing homes, urban)",
            "log(1 + Population density)",
            "log(1 + Urban population density)"),
          no.space=TRUE, digits=4, omit.stat=c("f","ser"))
sink()

sink("output/q11_regression_latex.tex")
stargazer(mod_ols, mod_timeFE, mod_stateT,
          type = "latex",
          se = list(sqrt(diag(v_ols)),
                    sqrt(diag(v_timeFE)),
                    sqrt(diag(v_stateT))),
          column.labels = c("Pooled OLS", "Time FE", "State FE + Time FE"),
          dep.var.labels = "Technical efficiency (VRS, output-oriented)",
          keep = c(covars),
          covariate.labels = c(
            "log(1 + Allopathic hospitals)",
            "log(1 + Doctors, allopathic hosp.)",
            "log(1 + Paramedics, allopathic hosp.)",
            "log(1 + Dispensaries)",
            "log(1 + Community health centres)",
            "log(1 + Public health centres)",
            "log(1 + Public health sub-centres)",
            "log(1 + Mobile health clinics)",
            "log(1 + Nursing homes, urban)",
            "log(1 + Population density)",
            "log(1 + Urban population density)"),
          no.space=TRUE, digits=4, omit.stat=c("f","ser"),
          label="tab:q11", title="Drivers of district-wise technical efficiency of vaccination")
sink()

cat("\nAll outputs written to 'output/' and 'figures/'.\n")
