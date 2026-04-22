## ---------------------------------------------------------------
## Q9 :: Monthly inequality of COVID vaccination (normalised by
##        district population) for the four focal districts.
## ---------------------------------------------------------------

.libPaths('/home/ankitsinghsisodya/R/library')
suppressPackageStartupMessages({
  library(haven); library(dplyr); library(tidyr); library(lubridate)
  library(ineq); library(ggplot2); library(scales); library(stringr)
})

data_dir <- "/home/ankitsinghsisodya/Desktop/joy/assgn/data"
out_dir  <- "/home/ankitsinghsisodya/Desktop/joy/assgn/output"

## -- Read vaccination and district capacity --
vac <- read_dta(file.path(data_dir, "covid_vaccination.dta")) |>
  mutate(across(c(lgd_state_id, lgd_district_id), as.character),
         lgd_district_name = str_to_lower(lgd_district_name),
         lgd_state_name    = str_to_lower(lgd_state_name))
dc  <- read_dta(file.path(data_dir, "lgd_pc11_district_capacity.dta")) |>
  mutate(across(c(lgd_state_id, lgd_district_id), as.character))

## The vaccination series is cumulative; we need daily increments.
vac <- vac |>
  arrange(lgd_state_id, lgd_district_id, date) |>
  group_by(lgd_state_id, lgd_district_id) |>
  mutate(d_first  = pmax(first_dose_admin  - lag(first_dose_admin),  0, na.rm = TRUE),
         d_second = pmax(second_dose_admin - lag(second_dose_admin), 0, na.rm = TRUE),
         d_total  = d_first + d_second) |>
  mutate(d_first  = if_else(row_number()==1, pmax(first_dose_admin , 0, na.rm=TRUE), d_first),
         d_second = if_else(row_number()==1, pmax(second_dose_admin, 0, na.rm=TRUE), d_second),
         d_total  = d_first + d_second) |>
  ungroup()

## -- Four focal districts --
focal_ids <- c("322","325","327","339")
focal_lab <- c("322"="Bokaro","325"="Dhanbad",
               "327"="East Singhbhum","339"="Ranchi")

vac4 <- vac |>
  filter(lgd_state_id == "20", lgd_district_id %in% focal_ids) |>
  left_join(dc |> select(lgd_state_id, lgd_district_id, pc11_pca_tot_p),
            by = c("lgd_state_id","lgd_district_id")) |>
  mutate(district = factor(focal_lab[lgd_district_id],
                           levels = c("Ranchi","Dhanbad","Bokaro","East Singhbhum")),
         month    = floor_date(date, "month"))

## Monthly totals, normalised by district population ---------------
mthly <- vac4 |>
  group_by(month, district, pc11_pca_tot_p) |>
  summarise(doses_first  = sum(d_first,  na.rm = TRUE),
            doses_total  = sum(d_total,  na.rm = TRUE),
            .groups = "drop") |>
  mutate(vax_first_per_lakh = doses_first / pc11_pca_tot_p * 1e5,
         vax_total_per_lakh = doses_total / pc11_pca_tot_p * 1e5)

wide_vax <- mthly |>
  select(month, district, vax_total_per_lakh) |>
  pivot_wider(names_from = district, values_from = vax_total_per_lakh)

## Inequality metrics across the 4 districts per month --------------
ineq_mthly <- mthly |>
  group_by(month) |>
  summarise(mean_per_lakh = mean(vax_total_per_lakh),
            sd_per_lakh   = sd(vax_total_per_lakh),
            cv            = sd_per_lakh/mean_per_lakh,
            gini          = ineq::Gini(vax_total_per_lakh),
            theil         = ineq::Theil(vax_total_per_lakh),
            .groups = "drop")

print(ineq_mthly, n = 60)

write.csv(wide_vax,   file.path(out_dir, "tables", "q9_monthly_vax_per_lakh.csv"),
          row.names = FALSE)
write.csv(ineq_mthly, file.path(out_dir, "tables", "q9_monthly_inequality.csv"),
          row.names = FALSE)

## ---------- Plots --------------------------------------------------
g1 <- ggplot(mthly, aes(month, vax_total_per_lakh, colour = district)) +
  geom_line(linewidth = 0.8) + geom_point(size = 1.5) +
  scale_y_continuous(labels = comma) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b-%y") +
  labs(title = "Monthly COVID vaccinations per 100,000 population",
       y = "Doses administered (per 100,000 pop)", x = NULL, colour = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom",
                                        axis.text.x = element_text(angle = 30, hjust = 1))
ggsave(file.path(out_dir, "figures", "q9_monthly_vax_per_lakh.png"),
       g1, width = 9, height = 4.8, dpi = 150)

g2 <- ggplot(ineq_mthly, aes(month, gini)) +
  geom_line(colour = "#1f78b4", linewidth = 0.8) +
  geom_point(size = 1.8, colour = "#1f78b4") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b-%y") +
  labs(title = "Monthly Gini coefficient of vaccination (4 Jharkhand districts)",
       y = "Gini coefficient", x = NULL) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave(file.path(out_dir, "figures", "q9_gini_trend.png"),
       g2, width = 9, height = 4.5, dpi = 150)

cat("Monthly inequality of vaccination computed for the four focal districts.\n")
