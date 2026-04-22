## ---------------------------------------------------------------
## Q5 / Q6 / Q7  :: Daily COVID-19 cases and deaths for
## Ranchi, Dhanbad, Bokaro and East Singhbhum (+ pop-normalised).
## ---------------------------------------------------------------

.libPaths('/home/ankitsinghsisodya/R/library')
suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(lubridate)
  library(scales); library(tidyr); library(stringr); library(patchwork)
})

out_dir  <- "/home/ankitsinghsisodya/Desktop/joy/assgn/output"
fig_dir  <- file.path(out_dir, "figures")

merged <- readRDS(file.path(out_dir, "merged_covid.rds"))

focal_ids <- c("322", "325", "327", "339")  # Bokaro, Dhanbad, East Singhbhum, Ranchi
focal_lab <- c("322"="Bokaro", "325"="Dhanbad",
               "327"="East Singhbhum", "339"="Ranchi")

dat4 <- merged |>
  filter(lgd_state_id == "20", lgd_district_id %in% focal_ids) |>
  mutate(district = focal_lab[lgd_district_id],
         district = factor(district,
                           levels = c("Ranchi","Dhanbad","Bokaro","East Singhbhum")))

## 7-day rolling averages (to smooth reporting noise) ---------------
dat4 <- dat4 |>
  arrange(district, date) |>
  group_by(district) |>
  mutate(cases_ma7  = zoo::rollmean(daily_cases,  7, fill = NA, align = "right"),
         deaths_ma7 = zoo::rollmean(daily_deaths, 7, fill = NA, align = "right")) |>
  ungroup()

## ---------- Q5/Q6 :: Raw daily cases and deaths ------------------
make_plot <- function(df, dname){
  sc <- max(df$cases_ma7, na.rm = TRUE) /
        max(df$deaths_ma7, na.rm = TRUE)
  if(!is.finite(sc) || sc == 0) sc <- 1
  ggplot(df, aes(date)) +
    geom_col(aes(y = daily_cases), fill = "#4C9CD2", alpha = 0.35, width = 1) +
    geom_line(aes(y = cases_ma7,  colour = "Daily cases (7-day MA)"),
              linewidth = 0.7, na.rm = TRUE) +
    geom_line(aes(y = deaths_ma7 * sc, colour = "Daily deaths (7-day MA)"),
              linewidth = 0.7, na.rm = TRUE) +
    scale_y_continuous(labels = comma,
                       sec.axis = sec_axis(~./sc, name = "Daily deaths",
                                           labels = comma)) +
    scale_x_date(date_breaks = "3 months", date_labels = "%b-%y") +
    scale_colour_manual(values = c("Daily cases (7-day MA)"   = "#1f78b4",
                                   "Daily deaths (7-day MA)"  = "#e31a1c")) +
    labs(title = paste0("Daily COVID-19 cases and deaths — ", dname),
         x = NULL, y = "Daily cases", colour = NULL) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom",
          axis.text.x = element_text(angle = 30, hjust = 1))
}

for(d in levels(dat4$district)){
  g <- make_plot(dat4 |> filter(district == d), d)
  ggsave(file.path(fig_dir,
         paste0("q5_", str_replace_all(tolower(d)," ","_"),".png")),
         g, width = 8, height = 4.2, dpi = 150)
}

## Combined 2x2 panel for convenience --------------------------------
g_all <- (make_plot(dat4 |> filter(district=="Ranchi"),         "Ranchi")) +
         (make_plot(dat4 |> filter(district=="Dhanbad"),        "Dhanbad")) +
         (make_plot(dat4 |> filter(district=="Bokaro"),         "Bokaro")) +
         (make_plot(dat4 |> filter(district=="East Singhbhum"), "East Singhbhum")) +
         plot_layout(ncol = 2)
ggsave(file.path(fig_dir, "q5_combined.png"), g_all,
       width = 15, height = 9, dpi = 150)

## ---------- Q7 :: Cases / deaths normalised by population ---------
dat4_norm <- dat4 |>
  mutate(cases_per_lakh  = daily_cases  / pc11_pca_tot_p * 1e5,
         deaths_per_lakh = daily_deaths / pc11_pca_tot_p * 1e5) |>
  arrange(district, date) |>
  group_by(district) |>
  mutate(cases_per_lakh_ma7  = zoo::rollmean(cases_per_lakh,  7, fill = NA, align = "right"),
         deaths_per_lakh_ma7 = zoo::rollmean(deaths_per_lakh, 7, fill = NA, align = "right")) |>
  ungroup()

make_plot_norm <- function(df, dname){
  sc <- max(df$cases_per_lakh_ma7, na.rm = TRUE) /
        max(df$deaths_per_lakh_ma7, na.rm = TRUE)
  if(!is.finite(sc) || sc == 0) sc <- 1
  ggplot(df, aes(date)) +
    geom_col(aes(y = cases_per_lakh), fill = "#4C9CD2", alpha = 0.35, width = 1) +
    geom_line(aes(y = cases_per_lakh_ma7,
                  colour = "Cases per 100k (7-day MA)"),
              linewidth = 0.7, na.rm = TRUE) +
    geom_line(aes(y = deaths_per_lakh_ma7 * sc,
                  colour = "Deaths per 100k (7-day MA)"),
              linewidth = 0.7, na.rm = TRUE) +
    scale_y_continuous(sec.axis = sec_axis(~./sc,
                                           name = "Deaths per 100,000")) +
    scale_x_date(date_breaks = "3 months", date_labels = "%b-%y") +
    scale_colour_manual(values = c("Cases per 100k (7-day MA)"  = "#1f78b4",
                                   "Deaths per 100k (7-day MA)" = "#e31a1c")) +
    labs(title = paste0("Daily COVID-19 cases & deaths per 100,000 population — ", dname),
         x = NULL, y = "Cases per 100,000", colour = NULL) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom",
          axis.text.x = element_text(angle = 30, hjust = 1))
}

for(d in levels(dat4_norm$district)){
  g <- make_plot_norm(dat4_norm |> filter(district == d), d)
  ggsave(file.path(fig_dir,
         paste0("q7_", str_replace_all(tolower(d)," ","_"),".png")),
         g, width = 8, height = 4.2, dpi = 150)
}

g_all_n <- (make_plot_norm(dat4_norm |> filter(district=="Ranchi"),         "Ranchi")) +
           (make_plot_norm(dat4_norm |> filter(district=="Dhanbad"),        "Dhanbad")) +
           (make_plot_norm(dat4_norm |> filter(district=="Bokaro"),         "Bokaro")) +
           (make_plot_norm(dat4_norm |> filter(district=="East Singhbhum"), "East Singhbhum")) +
           plot_layout(ncol = 2)
ggsave(file.path(fig_dir, "q7_combined.png"), g_all_n,
       width = 15, height = 9, dpi = 150)

## ---------- Summary statistics (for the report) ------------------
sumry <- dat4 |>
  group_by(district) |>
  summarise(pop               = first(pc11_pca_tot_p),
            max_total_cases   = max(total_cases,  na.rm = TRUE),
            max_total_deaths  = max(total_deaths, na.rm = TRUE),
            peak_daily_cases  = max(daily_cases,  na.rm = TRUE),
            peak_daily_deaths = max(daily_deaths, na.rm = TRUE),
            cases_per_lakh    = max_total_cases  / pop * 1e5,
            deaths_per_lakh   = max_total_deaths / pop * 1e5)
print(sumry)
write.csv(sumry, file.path(out_dir, "tables", "q5_q7_summary.csv"), row.names = FALSE)

saveRDS(dat4,      file.path(out_dir, "focal4_raw.rds"))
saveRDS(dat4_norm, file.path(out_dir, "focal4_norm.rds"))
cat("\nFigures saved to ", fig_dir, "\n")
