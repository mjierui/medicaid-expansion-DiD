#Create analysis-ready datset
library(dplyr)
library(sandwich)
library(ggplot2)
library(lmtest)

folder <- "Practice_Data"
data <- read_csv((paste0(folder, "/medicaid_states.csv")))
#1. ---- Remove 5 states with mid-year adoptions and add post-change dummy variable ----

data <- data |> 
  subset(
    (month(expansion_date) <= 2 & year(expansion_date) < 2015)| #Expansion prior to March and prior to 2015
      is.na(expansion_date) 
  ) |> 
  mutate(
    year = as.Date(paste0(year, "-01-01")),
    post = case_when(
      year >= expansion_date ~ 1,
       .default =  0
    )
  )
#2. ---- Run the model with state- and time-fixed controls ----
model <- lm(pct_uninsured ~ factor(state) + factor(year) + post, data = data)
summary(model)$coefficients["post",]

#3. ---- SEs with clustering by state ----

sqrt(vcovCL(model, cluster = ~state)["post", "post"]) 


# 4.1 ---- Prepare General Trend Graph ----
main <- data |>  # this adds a label based on if the state expanded Medicaid under ACA
  mutate(group = ifelse(is.na(expansion_date), "Comparison", "Expansion"))

trends <- main |>
  group_by(group, year) |>
  summarise( # collapses points to two points per year
    states  = n(),
    avg     = mean(pct_uninsured),
    se      = sd(pct_uninsured) / sqrt(n()),
    .groups = "drop"
  )

#4.2 ---- Prepare Event Study Graph ----
es_data <- main |>
  mutate(
    ev = ifelse(group == "Expansion", format(year, "%Y"), "2013"),
    ev = fct_relevel(ev, "2013")        # make 2013 the baseline
  )

es <- lm(pct_uninsured ~ ev + factor(state) + factor(year), data = es_data)

results <- es |>
  coefci(vcov = vcovCL(es, cluster = ~state), df = 45) |>   # clustered 95% intervals
  as.data.frame() |>
  rownames_to_column("term") |>
  mutate(estimate = coef(es)) |>
  filter(str_starts(term, "ev")) |>
  mutate(year = as.numeric(str_remove(term, "ev"))) |>
  select(year, estimate, low = `2.5 %`, high = `97.5 %`)


#5.1 Graph the general trend
ggplot(trends, aes(x = year, y = avg, color = group)) +
  geom_vline(xintercept = as.Date("2013-07-01"), linetype = "dashed") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  scale_color_manual(values = c("Comparison" = "#E69F00", "Expansion" = "#0072B2")) +
  coord_cartesian(ylim = c(0, 50)) +
  labs(
    title = "Uninsured rate among low-income adults",
    x     = NULL,
    y     = "Percent uninsured (state average)",
    color = NULL
  ) +
  theme_classic()
#5.2  Grapht the event study
results |>
  add_row(year = 2013, estimate = 0) |>
  ggplot(aes(x = year, y = estimate)) +
  geom_hline(yintercept = 0, color = "gray60") +
  geom_vline(xintercept = 2013.5, linetype = "dashed", color = "gray60") +
  geom_errorbar(aes(ymin = low, ymax = high), width = 0.12, na.rm = TRUE) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 2010:2015) +
  labs(
    title = "Change in the uninsured gap since 2013",
    x     = NULL,
    y     = "Percentage points"
  ) +
  theme_classic()
#6 ---- Pre-Trend Analysis ----
pre <- main |>
  filter(year < as.Date("2014-01-01")) |>
  mutate(
    t     = as.numeric(format(year, "%Y")) - 2010,
    drift = ifelse(group == "Expansion", t, 0),
    fake  = ifelse(group == "Expansion" & t >= 2, 1, 0)   # pretend expansion came in 2012
  )

diff_model <- lm(pct_uninsured ~ factor(state) + factor(year) + drift, data = pre)
summary(diff_model)$coefficients
     