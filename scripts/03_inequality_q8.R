## ---------------------------------------------------------------
## Q8 :: Inequality in the number of COVID cases across the four
##        districts across the three phases of the pandemic.
## ---------------------------------------------------------------

.libPaths('/home/ankitsinghsisodya/R/library')
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ineq); library(ggplot2)
  library(lubridate); library(scales); library(patchwork); library(stringr)
})

out_dir <- "/home/ankitsinghsisodya/Desktop/joy/assgn/output"

dat4 <- readRDS(file.path(out_dir, "focal4_raw.rds"))

## ------------------------------------------------------------------
## Step A :: Define the three COVID phases from the national curve
##           (peaks of the 7-day moving average across all districts).
## The official narrative of the COVID waves in India is:
##   * Wave-1 :: first national case (30-Jan-2020) → end of Jan-2021
##   * Wave-2 ("Delta") :: Feb-2021 → 30-Sep-2021
##   * Wave-3 ("Omicron") :: 01-Oct-2021 onward.
## We verify this by plotting the national 7-day MA and cutting the
## phases at the troughs between successive peaks.
## ------------------------------------------------------------------
merged <- readRDS(file.path(out_dir, "merged_covid.rds"))

nat <- merged |>
  group_by(date) |>
  summarise(cases = sum(daily_cases, na.rm = TRUE)) |>
  arrange(date) |>
  mutate(cases_ma7 = zoo::rollmean(cases, 7, fill = NA, align = "right"))

# Draw the national curve with the chosen cut-offs.
cut1 <- as.Date("2021-02-01")
cut2 <- as.Date("2021-10-01")

g_nat <- ggplot(nat, aes(date, cases_ma7)) +
  geom_line(colour = "#1f78b4", linewidth = 0.6) +
  geom_vline(xintercept = c(cut1, cut2), linetype = 2, colour = "red") +
  annotate("text", x = as.Date("2020-08-01"), y = Inf,
           label = "Phase 1 (Wave-1)",   vjust = 1.3) +
  annotate("text", x = as.Date("2021-06-01"), y = Inf,
           label = "Phase 2 (Delta)",    vjust = 1.3) +
  annotate("text", x = as.Date("2022-02-01"), y = Inf,
           label = "Phase 3 (Omicron+)", vjust = 1.3) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b-%y") +
  scale_y_continuous(labels = comma) +
  labs(title    = "National 7-day moving average of daily COVID-19 cases",
       subtitle = "Cut-off dates chosen at the troughs between successive waves",
       x = NULL, y = "Daily cases (7-day MA)") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

ggsave(file.path(out_dir, "figures", "q8_phase_cuts.png"),
       g_nat, width = 10, height = 4.5, dpi = 150)

## ------------------------------------------------------------------
## Step B :: Classify the 4-district data into phases
## ------------------------------------------------------------------
dat4 <- dat4 |>
  mutate(phase = case_when(
    date <  cut1 ~ "Phase 1 (Wave-1)",
    date <  cut2 ~ "Phase 2 (Delta)",
    TRUE         ~ "Phase 3 (Omicron+)"
  ))

## Phase-wise total cases per district ---------------------------------
phase_dist <- dat4 |>
  group_by(phase, district) |>
  summarise(cases = sum(daily_cases, na.rm = TRUE), .groups = "drop")
phase_dist_w <- phase_dist |> pivot_wider(names_from = district,
                                          values_from = cases)

## Inequality indices across the 4 districts per phase ----------------
gini_tab <- phase_dist |>
  group_by(phase) |>
  summarise(total_cases        = sum(cases),
            mean_cases         = mean(cases),
            sd_cases           = sd(cases),
            cv                 = sd_cases/mean_cases,
            gini               = ineq::Gini(cases),
            theil              = ineq::Theil(cases),
            atkinson_05         = ineq::Atkinson(cases, parameter = 0.5),
            .groups = "drop")

print(phase_dist_w)
print(gini_tab)

write.csv(phase_dist_w, file.path(out_dir, "tables", "q8_phase_cases_by_district.csv"),
          row.names = FALSE)
write.csv(gini_tab,     file.path(out_dir, "tables", "q8_phase_inequality.csv"),
          row.names = FALSE)

## Lorenz curves figure ---------------------------------------------
lor <- phase_dist |>
  group_by(phase) |>
  arrange(cases) |>
  mutate(cum_share_districts = row_number()/n(),
         cum_share_cases     = cumsum(cases)/sum(cases))
g_lor <- ggplot(lor, aes(cum_share_districts, cum_share_cases, colour = phase)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  geom_abline(linetype = 2, colour = "grey60") +
  coord_equal() +
  labs(title = "Lorenz curves — distribution of COVID cases across 4 districts by phase",
       x = "Cumulative share of districts", y = "Cumulative share of cases",
       colour = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave(file.path(out_dir, "figures", "q8_lorenz.png"), g_lor,
       width = 7.5, height = 5, dpi = 150)

cat("Phase cut-offs :", format(cut1), " and ", format(cut2), "\n")
