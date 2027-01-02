#Create analysis-ready datset
library(dplyr)
library(sandwich)
library(ggplot2)
library(lmtest)
library(gt)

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
#5 ---- Shared figure style ----
theme_figure <- function() {
  theme_classic(base_size = 12, base_family = "Times New Roman") +
    theme(
      plot.title          = element_text(size = 12),
      plot.title.position = "plot",              # line the title up with the left edge
      axis.text           = element_text(color = "black", size = 11),
      axis.ticks          = element_line(color = "black"),
      axis.title.y        = element_text(margin = margin(r = 8)),
      legend.position     = "none"               # lines are labeled directly
    )
}

#5.1 ---- Trends ----
trend_plot <- trends |>
  ggplot(aes(x = year, y = avg, shape = group)) +
  geom_vline(xintercept = as.Date("2013-07-01"), linetype = "dashed", color = "gray60") +
  geom_line(linewidth = 0.6) +
  geom_point(size = 2.8, fill = "white") +
  geom_text(data = filter(trends, year == as.Date("2012-01-01")),   # label each line once
            aes(label = paste(group, "states")),
            vjust = -1.3, family = "Times New Roman", size = 4) +
  annotate("text", x = as.Date("2013-08-01"), y = 48, label = "Medicaid expansion",
           hjust = 0, family = "Times New Roman", size = 3.8) +
  scale_shape_manual(values = c("Comparison" = 21, "Expansion" = 16)) +   # open, filled
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(limits = c(0, 50), expand = c(0, 0)) +
  labs(title = expression(bold("Figure 1.") ~ "Uninsured rate among low-income adults, 2010–2015"),
       x = NULL, y = "Uninsured, %") +
  theme_figure()

trend_plot

#5.2 ---- Event study ----
es_plot <- results |>
  add_row(year = 2013, estimate = 0) |>
  ggplot(aes(x = year, y = estimate)) +
  geom_hline(yintercept = 0, color = "gray60") +
  geom_vline(xintercept = 2013.5, linetype = "dashed", color = "gray60") +
  geom_errorbar(aes(ymin = low, ymax = high), width = 0.1, linewidth = 0.5, na.rm = TRUE) +
  geom_point(size = 2.8) +
  annotate("text", x = 2013.58, y = 1.6, label = "Medicaid expansion",
           hjust = 0, family = "Times New Roman", size = 3.8) +
  scale_x_continuous(breaks = 2010:2015) +
  scale_y_continuous(limits = c(-9, 2), breaks = seq(-8, 2, 2),
                     labels = scales::label_number(style_negative = "minus")) +
  labs(title = expression(bold("Figure 2.") ~ "Change in the expansion–comparison gap since 2013"),
       x = NULL, y = "Difference, percentage points") +
  theme_figure()

es_plot

#6 ---- Pre-Trend Analysis ----
pre <- main |>
  filter(year < as.Date("2014-01-01")) |>
  mutate(
    t     = as.numeric(format(year, "%Y")) - 2010,
    drift = ifelse(group == "Expansion", t, 0),
    fake  = ifelse(group == "Expansion" & t >= 2, 1, 0)   # pretend expansion came in 2012
  )

diff_model <- lm(pct_uninsured ~ factor(state) + factor(year) + drift, data = pre)
summary(diff_model)$coefficients["drift", ]

diff_model |> coefci("drift", vcov = vcovCL(diff_model, cluster = ~state), df =45)

placebo <- lm(pct_uninsured ~ factor(state) + factor(year) + fake, data = pre)
summary(placebo)$coefficients["fake", ]

placebo |> coefci("fake", vcov = vcovCL(placebo, cluster = ~state), df = 45)

#7. --- Make a table ----
get_row <- function(model, term, label) {
  V  <- vcovCL(model, cluster = ~state)
  ci <- coefci(model, term, vcov. = V, df = 45)
  p  <- coeftest(model, vcov. = V, df = 45)[term, 4]     # 4th column is the P value
  
  tibble(
    analysis = label,
    estimate = sprintf("%.2f", coef(model)[term]),
    ci       = sprintf("%.2f to %.2f", ci[1], ci[2]),
    p_value  = ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
  )
}

my_table <- bind_rows(
  get_row(model,      "post",   "Average, 2014–2015"),
  get_row(es,         "ev2014", "2014 vs 2013"),
  get_row(es,         "ev2015", "2015 vs 2013"),
  get_row(diff_model, "drift",  "Pre-trend per year, 2010–2013")
) |>
  gt() |>
  tab_header(title = "Medicaid expansion and the uninsured rate among low-income adults") |>
  cols_label(
    analysis = "",
    estimate = "Difference (points)",
    ci       = "95% CI",
    p_value  = "P value"
  ) |>
  cols_align("right", columns = c(estimate, ci, p_value)) |>
  tab_source_note("Models include state and year fixed effects, with standard errors clustered by state (46 states, 2010–2015). Source: Census Bureau SAHIE; KFF.")

final_table <- my_table |> theme_article()

#8 ---- Sensitivity Analysis ----
# Exclude states that completely or partialy rolled out expansions prior to 2014
no_pre <- main |>
  filter(!state %in% c("Delaware", "District of Columbia", "Massachusetts",
           "New York", "Vermont")
  )

no_pre_model <- lm(pct_uninsured ~ post + factor(state) + factor(year), data = no_pre)
summary(no_pre_model)$coefficients["post", ]

no_pre_model |> coefci("post", vcov = vcovCL(no_pre_model, cluster = ~state), df = 40)
