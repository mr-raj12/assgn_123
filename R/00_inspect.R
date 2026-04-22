.libPaths(c('/home/ankitsinghsisodya/R/library', .libPaths()))
suppressPackageStartupMessages({
  library(haven); library(dplyr)
})

setwd("/home/ankitsinghsisodya/Desktop/joy/assgn")

cid   <- read_dta("data/covid_infected_deaths.dta")
cap   <- read_dta("data/lgd_pc11_district_capacity.dta")
vax   <- read_dta("data/covid_vaccination.dta")

inspect <- function(df, name){
  cat("==========\n", name, "\n==========\n", sep="")
  cat("Rows:", nrow(df), "  Cols:", ncol(df), "\n")
  cat("Columns:\n"); print(names(df))
  cat("Glimpse (first 3 rows):\n"); print(head(df, 3))
  cat("\n\n")
}

inspect(cid, "covid_infected_deaths")
inspect(cap, "lgd_pc11_district_capacity")
inspect(vax, "covid_vaccination")

cat("--- Date ranges (infected_deaths) ---\n")
if("date" %in% names(cid)) print(range(cid$date, na.rm=TRUE))
cat("--- Date ranges (vaccination) ---\n")
if("date" %in% names(vax)) print(range(vax$date, na.rm=TRUE))

cat("--- Sample district names (capacity file) ---\n")
nm_col <- grep("name|district", names(cap), value=TRUE, ignore.case=TRUE)
print(nm_col)
if(length(nm_col)) print(head(unique(cap[[nm_col[1]]]), 25))

cat("--- Search for Jharkhand districts in capacity file ---\n")
# Try to find state column
st_col <- grep("state", names(cap), value=TRUE, ignore.case=TRUE)
print(st_col)
if(length(st_col)) print(head(unique(cap[[st_col[1]]]), 40))
