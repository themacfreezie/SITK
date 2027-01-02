library(dplyr)
library(fixest)
library(here) # set working directory
library(patchwork)
library(tidyverse)

# set loc
here::i_am("code/development/DD/DD_autoregressiveSANDBOX.R")
options(max.print=2000)

# load data 
load(here("data", "clean", "DD_E1975.Rda"))
load(here("data", "clean", "DD_O1975.Rda"))

# generate treatment variable
DD_E1975$treated_post<- as.integer(DD_E1975$dIR == 1 & DD_E1975$dPost == 1)
DD_O1975$treated_post<- as.integer(DD_O1975$dIR == 1 & DD_O1975$dPost == 1)

# quick check
anyNA(DD_E1975$Observer)
anyNA(DD_E1975$lagPDO)
anyNA(DD_O1975$Observer)
anyNA(DD_O1975$lagPDO)


## EVEN YEARS

# which years have IR data?
treated_years <- DD_E1975 %>%
  filter(dIR == 1, !is.na(ct)) %>%
  pull(YEAR)

## fit two way fixed effects - even 
fit_base <- feols(ct ~ treated_post | STREAMID + YEAR, data = DD_E1975)
fit_obs  <- feols(ct ~ treated_post + i(Observer) | STREAMID + YEAR, data = DD_E1975, vcov = ~STREAMID)
wald(fit_obs, keep = "Observer")
  # wald f-test like observers
fit_real <- fit_obs

att_real <- coef(fit_real)["treated_post"]

# placebo intervention on control streams, same intervention year
intervention_year <- min(DD_E1975$YEAR[DD_E1975$treated_post == 1])
control_streams <- unique(DD_E1975$STREAMID[DD_E1975$dIR == 0])

placebo_atts <- sapply(control_streams, function(s) {
  DD_E1975_plac <- DD_E1975 %>%
    filter(dIR == 0) %>% # exclude actual treated stream
    filter(!(STREAMID == s & !(YEAR %in% treated_years))) %>% # remove years missing in IR data from placebo streams
    mutate(fake_post = as.integer(STREAMID == s & YEAR >= intervention_year))
  
  m <- feols(ct ~ fake_post + i(Observer) | STREAMID + YEAR, data = DD_E1975_plac)
  coef(m)["fake_post"]
})
placebo_atts <- na.omit(placebo_atts)

# exact two-sided randomization p-value
p_exact <- mean(abs(c(att_real, placebo_atts)) >= abs(att_real))
cat("EVEN years - Estimated Avg. Treatment Effect on the Treated:", round(att_real, 3), "| Exact Placebo p-value:", round(p_exact, 4), "\n")

## event study - even
ref_rel_year <- DD_E1975 %>%
  filter(dIR == 1, !is.na(ct), YEAR < intervention_year) %>%
  summarise(max_rel = max(YEAR - intervention_year)) %>%
  pull(max_rel)

DD_E1975_es <- DD_E1975 %>%
  mutate(rel_year = ifelse(dIR == 1, YEAR - intervention_year, ref_rel_year))

es_real <- feols(
  ct ~ i(rel_year, ref = ref_rel_year) + i(Observer)| STREAMID + YEAR,
  data = DD_E1975_es
)

iplot(es_real, main = "Event Study - Even Years: Treated Stream vs. Controls")

# extract year by year estimates
real_coefs <- data.frame(
  rel_year = as.numeric(gsub("rel_year::", "", names(coef(es_real)))),
  est = as.numeric(coef(es_real))
) %>%
  bind_rows(data.frame(rel_year = ref_rel_year, est = 0)) %>%
  arrange(rel_year)

# placebo event studies matching missing years
placebo_es_list <- lapply(control_streams, function(s) {
  df_plac <- DD_E1975 %>%
    filter(dIR == 0) %>%
    filter(!(STREAMID == s & !(YEAR %in% treated_years))) %>%
    mutate(rel_year = ifelse(STREAMID == s, YEAR - intervention_year, ref_rel_year))
  
  # skip if placebo stream is missing reference year
  if (!any(df_plac$STREAMID == s & df_plac$YEAR == (intervention_year + ref_rel_year) & !is.na(df_plac$ct))) {
    return(NULL)
  }
  
  m <- feols(ct ~ i(rel_year, ref = ref_rel_year) + i(Observer)| STREAMID + YEAR, data = df_plac)
  
  data.frame(
    stream = s,
    rel_year = as.numeric(gsub("rel_year::", "", names(coef(m)))),
    est = as.numeric(coef(m))
  ) %>%
    bind_rows(data.frame(stream = s, rel_year = ref_rel_year, est = 0))
})

placebo_es_df <- bind_rows(placebo_es_list)

kept_streams <- unique(placebo_es_df$stream)
skipped_streams <- setdiff(control_streams, kept_streams)

cat("Total control streams:", length(control_streams), "\n")
cat("Kept:", length(kept_streams), "| Skipped:", length(skipped_streams), "\n")

# 95% conf int
placebo_bands <- placebo_es_df %>%
  group_by(rel_year) %>%
  summarise(
    lower = quantile(est, 0.05, na.rm = TRUE),
    upper = quantile(est, 0.95, na.rm = TRUE),
    .groups = "drop"
  )

plot_dfE <- left_join(real_coefs, placebo_bands, by = "rel_year")
res_even <- ggplot(plot_dfE, aes(x = rel_year, y = est)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "grey70", alpha = 0.4) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  # geom_vline(xintercept = -1, linetype = "dotted", color = "firebrick") +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue", size = 2.5) +
  labs(
    # title = "Event Study with Empirical Placebo Band (Even Years)",
    # subtitle = "Shaded area = 5th–95th percentile of control stream placebo shifts",
    x = "Years Relative to Intervention",
    y = "Estimated Difference"
  ) +
  theme_minimal()


## ODD YEARS

# which years have IR data?
treated_years <- DD_O1975 %>%
  filter(dIR == 1, !is.na(ct)) %>%
  pull(YEAR)

## fit two way fixed effects - even 
fit_base <- feols(ct ~ treated_post | STREAMID + YEAR, data = DD_O1975)
fit_obs  <- feols(ct ~ treated_post + i(Observer) | STREAMID + YEAR, data = DD_O1975, vcov = ~STREAMID)
wald(fit_obs, keep = "Observer")
  # wald f-test like observers
fit_real <- fit_obs

att_real <- coef(fit_real)["treated_post"]

# placebo intervention on control streams, same intervention year
intervention_year <- min(DD_O1975$YEAR[DD_O1975$treated_post == 1])
control_streams <- unique(DD_O1975$STREAMID[DD_O1975$dIR == 0])

placebo_atts <- sapply(control_streams, function(s) {
  DD_O1975_plac <- DD_O1975 %>%
    filter(dIR == 0) %>% # exclude actual treated stream
    filter(!(STREAMID == s & !(YEAR %in% treated_years))) %>% # remove years missing in IR data from placebo streams
    mutate(fake_post = as.integer(STREAMID == s & YEAR >= intervention_year))
  
  m <- feols(ct ~ fake_post + i(Observer) | STREAMID + YEAR, data = DD_O1975_plac)
  coef(m)["fake_post"]
})
placebo_atts <- na.omit(placebo_atts)

# exact two-sided randomization p-value
p_exact <- mean(abs(c(att_real, placebo_atts)) >= abs(att_real))
cat("ODD years - Estimated Avg. Treatment Effect on the Treated:", round(att_real, 3), "| Exact Placebo p-value:", round(p_exact, 4), "\n")

## event study - even
ref_rel_year <- DD_O1975 %>%
  filter(dIR == 1, !is.na(ct), YEAR < intervention_year) %>%
  summarise(max_rel = max(YEAR - intervention_year)) %>%
  pull(max_rel)

DD_O1975_es <- DD_O1975 %>%
  mutate(rel_year = ifelse(dIR == 1, YEAR - intervention_year, ref_rel_year))

es_real <- feols(
  ct ~ i(rel_year, ref = ref_rel_year) + i(Observer) | STREAMID + YEAR,
  data = DD_O1975_es
)

iplot(es_real, main = "Event Study - Odd Years: Treated Stream vs. Controls")

# extract year by year estimates
real_coefs <- data.frame(
  rel_year = as.numeric(gsub("rel_year::", "", names(coef(es_real)))),
  est = as.numeric(coef(es_real))
) %>%
  bind_rows(data.frame(rel_year = ref_rel_year, est = 0)) %>%
  arrange(rel_year)

# placebo event studies matching missing years
placebo_es_list <- lapply(control_streams, function(s) {
  df_plac <- DD_O1975 %>%
    filter(dIR == 0) %>%
    filter(!(STREAMID == s & !(YEAR %in% treated_years))) %>%
    mutate(rel_year = ifelse(STREAMID == s, YEAR - intervention_year, ref_rel_year))
  
  # skip if placebo stream is missing reference year
  if (!any(df_plac$STREAMID == s & df_plac$YEAR == (intervention_year + ref_rel_year) & !is.na(df_plac$ct))) {
    return(NULL)
  }
  
  m <- feols(ct ~ i(rel_year, ref = ref_rel_year) + i(Observer) | STREAMID + YEAR, data = df_plac)
  
  data.frame(
    stream = s,
    rel_year = as.numeric(gsub("rel_year::", "", names(coef(m)))),
    est = as.numeric(coef(m))
  ) %>%
    bind_rows(data.frame(stream = s, rel_year = ref_rel_year, est = 0))
})

placebo_es_df <- bind_rows(placebo_es_list)

kept_streams <- unique(placebo_es_df$stream)
skipped_streams <- setdiff(control_streams, kept_streams)

cat("Total control streams:", length(control_streams), "\n")
cat("Kept:", length(kept_streams), "| Skipped:", length(skipped_streams), "\n")

# 90% conf int
placebo_bands <- placebo_es_df %>%
  group_by(rel_year) %>%
  summarise(
    lower = quantile(est, 0.05, na.rm = TRUE),
    upper = quantile(est, 0.95, na.rm = TRUE),
    .groups = "drop"
  )

plot_dfO <- left_join(real_coefs, placebo_bands, by = "rel_year")
res_odd <- ggplot(plot_dfO, aes(x = rel_year, y = est)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "grey70", alpha = 0.4) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  # geom_vline(xintercept = -1, linetype = "dotted", color = "firebrick") +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue", size = 2.5) +
  labs(
    x = "Years Relative to Intervention",
    y = "Estimated Difference"
  ) +
  theme_minimal()

shared_xlim <- range(
  c(plot_dfO$rel_year, plot_dfE$rel_year),
  na.rm = TRUE
)

combined_plot <- (
  res_odd +
    labs(
      title = "Odd Years",
      x = NULL
    )
) / (
  res_even +
    labs(title = "Even Years")
) +
  plot_layout(heights = c(1, 1),
              axis_titles = "collect"
              ) +
  plot_annotation(
    title = "Event Study (with placebo bands)"
    #, subtitle = "Shaded area = 5th–95th percentile of control stream placebo shifts"
    ,
    theme = theme(
      plot.title = element_text(size = 28, face = "bold")
      # , plot.subtitle = element_text(size = 16)
    )
  ) &
  coord_cartesian(xlim = shared_xlim) &
  theme(
    plot.title = element_text(size = 24),
    axis.title.y= element_text(size = 20),
    axis.title.x= element_text(size = 20),
    axis.text.x = element_text(size = 18, color = "black"),
    axis.text.y= element_text(size = 18, color = "black"),
  ) 

combined_plot
