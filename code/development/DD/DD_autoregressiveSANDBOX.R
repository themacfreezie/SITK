library(dplyr)
library(fixest)
library(here) # set working directory
# library(synthdid)

# set loc
here::i_am("code/development/DD/DD_autoregressiveSANDBOX.R")
options(max.print=2000)

# load data 
load(here("data", "clean", "DD_E1975.Rda"))
load(here("data", "clean", "DD_O1975.Rda"))

# generate treatment variable
DD_E1975$treated_post<- as.integer(DD_E1975$dIR == 1 & DD_E1975$dPost == 1)
DD_O1975$treated_post<- as.integer(DD_O1975$dIR == 1 & DD_O1975$dPost == 1)

# which years have IR data?
treated_years <- DD_E1975 %>%
  filter(dIR == 1, !is.na(ct)) %>%
  pull(YEAR)

## fit two way fixed effects - even 
fit_real <- feols(ct ~ treated_post | STREAMID + YEAR, data = DD_E1975)
att_real <- coef(fit_real)["treated_post"]

# placebo intervention on control streams, same intervention year
intervention_year <- min(DD_E1975$YEAR[DD_E1975$treated_post == 1])
control_streams <- unique(DD_E1975$STREAMID[DD_E1975$dIR == 0])

placebo_atts <- sapply(control_streams, function(s) {
  DD_E1975_plac <- DD_E1975 %>%
    filter(dIR == 0) %>% # exclude actual treated stream
    filter(!(STREAMID == s & !(YEAR %in% treated_years))) %>% # remove years missing in IR data from placebo streams
    mutate(fake_post = as.integer(STREAMID == s & YEAR >= intervention_year))
  
  m <- feols(ct ~ fake_post | STREAMID + YEAR, data = DD_E1975_plac)
  coef(m)["fake_post"]
})
placebo_atts <- na.omit(placebo_atts)

# exact two-sided randomization p-value
p_exact <- mean(abs(c(att_real, placebo_atts)) >= abs(att_real))
cat("EVEN years - Estimated ATT:", round(att_real, 3), "| Exact Placebo p-value:", round(p_exact, 4), "\n")

## event study - even
ref_rel_year <- DD_E1975 %>%
  filter(dIR == 1, !is.na(ct), YEAR < intervention_year) %>%
  summarise(max_rel = max(YEAR - intervention_year)) %>%
  pull(max_rel)

DD_E1975_es <- DD_E1975 %>%
  mutate(rel_year = ifelse(dIR == 1, YEAR - intervention_year, ref_rel_year))

es_real <- feols(
  ct ~ i(rel_year, ref = ref_rel_year) | STREAMID + YEAR,
  data = DD_E1975_es
)

iplot(es_real, main = "Event Study: Treated Stream vs. Controls")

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
  
  m <- feols(ct ~ i(rel_year, ref = ref_rel_year) | STREAMID + YEAR, data = df_plac)
  
  data.frame(
    stream = s,
    rel_year = as.numeric(gsub("rel_year::", "", names(coef(m)))),
    est = as.numeric(coef(m))
  ) %>%
    bind_rows(data.frame(stream = s, rel_year = ref_rel_year, est = 0))
})

placebo_es_df <- bind_rows(placebo_es_list)

# 95% conf int
placebo_bands <- placebo_es_df %>%
  group_by(rel_year) %>%
  summarise(
    lower_95 = quantile(est, 0.05, na.rm = TRUE),
    upper_95 = quantile(est, 0.95, na.rm = TRUE),
    .groups = "drop"
  )

plot_df <- left_join(real_coefs, placebo_bands, by = "rel_year")
ggplot(plot_df, aes(x = rel_year, y = est)) +
  geom_ribbon(aes(ymin = lower_95, ymax = upper_95), fill = "grey70", alpha = 0.4) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "firebrick") +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue", size = 2.5) +
  labs(
    title = "Event Study with Empirical Placebo Band (Even Years)",
    subtitle = "Shaded area = 5th–95th percentile of control stream placebo shifts",
    x = "Years Relative to Intervention",
    y = "Estimated Difference (ct)"
  ) +
  theme_minimal()




## fit two way fixed effects - odd
fit_real <- feols(ct ~ treated_post | STREAMID + YEAR, data = DD_O1975)
att_real <- coef(fit_real)["treated_post"]

# placebo intervention on control streams, same intervention year
intervention_year <- min(DD_O1975$YEAR[DD_O1975$treated_post == 1])
control_streams <- unique(DD_O1975$STREAMID[DD_O1975$dIR == 0])

placebo_atts <- sapply(control_streams, function(s) {
  DD_O1975_plac <- DD_O1975 %>%
    filter(dIR == 0) %>% # exclude actual treated stream
    mutate(fake_post = as.integer(STREAMID == s & YEAR >= intervention_year))
  
  m <- feols(ct ~ fake_post | STREAMID + YEAR, data = DD_O1975_plac)
  coef(m)["fake_post"]
})

# exact two-sided randomization p-value
p_exact <- mean(abs(c(att_real, placebo_atts)) >= abs(att_real))
cat("ODD years - Estimated ATT:", round(att_real, 3), "| Exact Placebo p-value:", round(p_exact, 4), "\n")