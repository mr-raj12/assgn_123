.libPaths(c('/home/ankitsinghsisodya/R/library', .libPaths()))
suppressPackageStartupMessages({library(haven); library(dplyr)})
setwd("/home/ankitsinghsisodya/Desktop/joy/assgn")

cid <- read_dta("data/covid_infected_deaths.dta")
cap <- read_dta("data/lgd_pc11_district_capacity.dta")
vax <- read_dta("data/covid_vaccination.dta")

# --- 1) Jharkhand districts available in capacity file
cat("==== Jharkhand districts (capacity) ====\n")
print(cap %>% filter(lgd_state_name == "jharkhand") %>%
        select(lgd_state_id, lgd_district_id, lgd_district_name) %>% arrange(lgd_district_name))

cat("\n==== Jharkhand districts (covid) ====\n")
print(cid %>% filter(lgd_state_name == "jharkhand") %>%
        distinct(lgd_district_id, lgd_district_name) %>% arrange(lgd_district_name))

cat("\n==== Jharkhand districts (vaccination) ====\n")
print(vax %>% filter(lgd_state_name == "jharkhand") %>%
        distinct(lgd_district_id, lgd_district_name) %>% arrange(lgd_district_name))

# --- 2) Cumulative or daily? Check Ranchi time series (first/last 10 obs of cases)
cat("\n==== Ranchi cases over time (first 5, last 5) ====\n")
r <- cid %>% filter(tolower(lgd_district_name)=="ranchi", lgd_state_name=="jharkhand") %>% arrange(date)
print(head(r, 5)); print(tail(r, 5))

cat("\n==== Ranchi vaccination first/last 5 ====\n")
v <- vax %>% filter(tolower(lgd_district_name)=="ranchi", lgd_state_name=="jharkhand") %>% arrange(date)
print(head(v %>% select(date, first_dose_admin, second_dose_admin, total_sessions_conducted), 5))
print(tail(v %>% select(date, first_dose_admin, second_dose_admin, total_sessions_conducted), 5))

# --- 3) Check for population column
cat("\n==== Capacity file pop columns (Ranchi, Dhanbad, Bokaro, East Singhbhum) ====\n")
t <- cap %>% filter(lgd_state_name=="jharkhand",
                    tolower(lgd_district_name) %in% c("ranchi","dhanbad","bokaro","east singhbhum","purbi singhbhum"))
print(t %>% select(lgd_district_name, pc11_pca_tot_p, pc11_pdensity, pc11u_pdensity,
                   pc11_tot_all_hosp, pc11_tot_all_hosp_doc_tot, pc11_tot_disp,
                   pc11_tot_ch_cntr, pc11_tot_ph_cntr, pc11_tot_phs_cntr,
                   pc11_tot_mh_cln, pc11_tot_nh, area))

# --- 4) What percentage of dates/districts are in the covid data? are cases cumulative?
cat("\n==== Are cumulative or daily? quick diff check for Ranchi ====\n")
rr <- r %>% select(date, total_cases, total_deaths) %>% arrange(date)
rr <- rr %>% mutate(diff_cases = total_cases - lag(total_cases),
                    diff_deaths = total_deaths - lag(total_deaths))
cat("total_cases monotone increasing? ", all(diff(rr$total_cases)>=0, na.rm=TRUE), "\n")
cat("Any negative diffs? ", sum(rr$diff_cases < 0, na.rm=TRUE), "\n")
print(summary(rr$total_cases)); print(summary(rr$diff_cases))

# Check vaccination cumulative?
cat("\n==== Are vaccination cumulative? ====\n")
vv <- v %>% select(date, first_dose_admin) %>% arrange(date)
vv <- vv %>% mutate(diff_first = first_dose_admin - lag(first_dose_admin))
cat("first_dose_admin monotone? ", all(diff(vv$first_dose_admin)>=0, na.rm=TRUE), "\n")
cat("neg diffs: ", sum(vv$diff_first < 0, na.rm=TRUE), "\n")
print(summary(vv$first_dose_admin)); print(summary(vv$diff_first))
