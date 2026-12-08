#RMIS GLMM
#Zoe Rand
#last updated 3 December 2026

library(tidyverse)
library(glmmTMB)
library(DHARMa)
library(emmeans)
library(patchwork)
library(broom.mixed)
library(modelsummary) #for supplement tables
library(MASS) #for multivariate normal distribution


# Data wrangling ---------------------------------------------------------

#read in data
rec <- read_csv("data/joined_data.csv")

#read in average total releases for predictions
avg_releases <- read_csv("data/avg_releases.csv")


#the recoveries are by fish so need to summarise for the model
#switching to using raw recoveries rather than the estimated ones
mod_dat_soos <- rec %>%
  filter(region == "Central Sound") %>%
  filter(brood_year <= 2022) %>%
  filter(brood_year >= 2011) %>%
  group_by(
    brood_year,
    fishery_region,
    treatment_control,
    period
  ) %>%
  summarise(n_recovered = n()) %>%
  add_column(model_group = "Soos") %>%
  add_column(region = "Central Sound") %>%
  ungroup()

mod_dat_naselle <- rec %>%
  filter(region == "Willapa") %>%
  filter(brood_year <= 2022) %>%
  filter(brood_year >= 2011) %>%
  group_by(
    brood_year,
    fishery_region,
    treatment_control,
    period
  ) %>%
  summarise(n_recovered = n()) %>%
  add_column(model_group = "Naselle") %>%
  add_column(region = "Willapa") %>%
  ungroup()

mod_dat_minter <- rec %>%
  filter(region == "South Sound") %>%
  filter(brood_year <= 2022) %>%
  filter(brood_year >= 2011) %>%
  group_by(
    brood_year,
    fishery_region,
    treatment_control,
    period
  ) %>%
  summarise(n_recovered = n()) %>%
  add_column(model_group = "Minter") %>%
  add_column(region = "South Sound") %>%
  ungroup()

#get total cwt releases
releases <- rec %>%
  group_by(region, treatment_control, brood_year) %>%
  summarise(release_total = sum(unique(cwt_total))) %>%
  mutate(log_releases = log(release_total))


# add to recovery data

mod_dat_soos <- mod_dat_soos %>%
  left_join(releases, by = c("region", "treatment_control", "brood_year"))

mod_dat_naselle <- mod_dat_naselle %>%
  left_join(releases, by = c("region", "treatment_control", "brood_year"))

mod_dat_minter <- mod_dat_minter %>%
  left_join(releases, by = c("region", "treatment_control", "brood_year"))


#checking that each combination has data
mod_dat_soos %>%
  group_by(fishery_region, treatment_control, period) %>%
  summarise(n = n())

mod_dat_naselle %>%
  group_by(fishery_region, treatment_control, period) %>%
  summarise(n = n())

mod_dat_minter %>%
  group_by(fishery_region, treatment_control, period) %>%
  summarise(n = n())

#removing regions that don't have enough data
#Soos removing Alaska because only no control recovery in the after
mod_dat_soos <- mod_dat_soos %>% filter(fishery_region != "Alaska")

#Naselle removing Oregon because there's no control-before for that region
mod_dat_naselle <- mod_dat_naselle %>% filter(fishery_region != "Oregon")

#Minter remvoing Alaska because only 1 recovery in treatment in the after
mod_dat_minter <- mod_dat_minter %>% filter(fishery_region != "Alaska")

#save model data frames
write_csv(mod_dat_soos, "data/model_data_soos.csv")
write_csv(mod_dat_naselle, "data/model_data_naselle.csv")
write_csv(mod_dat_minter, "data/model_data_minter.csv")
# Plotting model data ----------------------------------------------------
# colors
#hatch_col <- c('#1b9e77', '#d95f02', '#7570b3', '#e7298a', '#66a61e', '#e6ab02')
tc_col <- c("#1b9e77", "#7570b3")

#plotting function
plot_mod_dat <- function(dat, cutoff_yr, plot_title) {
  max_year <- max(dat$brood_year)
  print(max_year)
  plt2 <- ggplot(dat) +
    geom_line(aes(
      x = brood_year,
      y = n_recovered,
      group = treatment_control,
      color = treatment_control
    )) +
    geom_point(
      aes(x = brood_year, y = n_recovered, color = treatment_control)
      #shape = 21,
      #color = "transparent"
    ) +
    geom_vline(aes(xintercept = cutoff_yr), linetype = "dashed") +
    facet_grid(~fishery_region) +
    labs(
      x = "Brood year",
      y = "CWT Recoveries",
      color = NULL
    ) +
    scale_x_continuous(breaks = seq(2010, max_year, by = 4)) +
    scale_color_manual(values = tc_col) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90))

  release_dat <- dat %>%
    dplyr::select(
      brood_year,
      release_total,
      treatment_control
    ) %>%
    distinct()
  plt3 <- ggplot(release_dat) +
    geom_line(aes(
      x = brood_year,
      y = release_total,
      group = treatment_control,
      color = treatment_control
    )) +
    geom_point(
      aes(x = brood_year, y = release_total, color = treatment_control)
    ) +
    geom_vline(aes(xintercept = cutoff_yr), linetype = "dashed") +
    #facet_wrap(~treatment_control) +
    labs(
      x = "Brood year",
      y = "CWT Releases",
      color = NULL
    ) +
    scale_x_continuous(breaks = seq(2010, max_year, by = 4)) +
    scale_color_manual(values = tc_col) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90)) +
    ggtitle(plot_title)

  plt_tog <- plt3 +
    plt2 +
    plot_layout(guides = "collect", axes = "collect") &
    theme(legend.position = "bottom")
  print(plt_tog)
  return(plt_tog)
}


soos_recs <- plot_mod_dat(mod_dat_soos, 2019, "Mid Puget Sound")
naselle_recs <- plot_mod_dat(mod_dat_naselle, 2019, "Washington Coast")
minter_recs <- plot_mod_dat(mod_dat_minter, 2019, "South Puget Sound")

ggsave(
  "figures/soos_recs.png",
  soos_recs,
  dpi = 600,
  width = 8,
  height = 4,
  units = "in"
)
ggsave(
  "figures/naselle_recs.png",
  naselle_recs,
  dpi = 600,
  width = 8,
  height = 4,
  units = "in"
)
ggsave(
  "figures/minter_recs.png",
  minter_recs,
  dpi = 600,
  width = 8,
  height = 4,
  units = "in"
)

# Model ------------------------------------------------------------------

## Soos  ------------------------------------------------------------------

#making "before" the reference category for period
mod_dat_soos$period_f <- relevel(factor(mod_dat_soos$period), ref = "Before")

#making Washington the reference category for region (has the most recoveries)
mod_dat_soos$fishery_region_f <- relevel(
  factor(mod_dat_soos$fishery_region),
  ref = "Washington"
)

#model fit
fit2 <- glmmTMB(
  n_recovered ~ treatment_control *
    period_f *
    fishery_region_f +
    (1 | brood_year) +
    offset(log_releases),
  family = nbinom2,
  data = mod_dat_soos
)
summary(fit2)

#save fit
saveRDS(fit2, "results/Soos_fit.RDS")

#diagnostics

fit2_simres <- simulateResiduals(fit2)


plot(fit2_simres)


plotResiduals(fit2_simres, form = model.frame(fit2)$treatment_control)
plotResiduals(fit2_simres, form = model.frame(fit2)$fishery_region_f)
plotResiduals(fit2_simres, form = model.frame(fit2)$period_f)
testDispersion(fit2_simres)


#plotting results
plot_mod_results <- function(fit, dat) {
  EMM_2 <- emmeans(
    fit,
    ~ treatment_control * period_f * fishery_region_f,
    offset = log(1000),
    type = "response"
  )
  print(plot(EMM_2))

  offsets <- expand_grid(
    treatment_control = unique(dat$treatment_control),
    period_f = unique(dat$period_f),
    fishery_region_f = unique(dat$fishery_region_f)
  ) %>%
    arrange(fishery_region_f, period_f, treatment_control)
  #print(offsets)
  avg_offset_rel <- avg_releases %>%
    mutate(
      period_f = relevel(
        factor(avg_releases$period),
        ref = "Before"
      )
    ) %>%
    ungroup() %>%
    filter(Hatchery == dat$model_group[1]) %>%
    right_join(offsets, by = c('treatment_control', "period_f")) %>%
    arrange(fishery_region_f, period_f, treatment_control)

  print(avg_offset_rel)

  EMM_ip_2 <- emmip(
    fit,
    treatment_control ~ period_f | fishery_region_f,
    offset = log(avg_offset_rel$mean_releases),
    CIs = TRUE,
    plotit = FALSE,
    type = "response"
  )
  print(EMM_ip_2)
  comparison_plot <- ggplot(EMM_ip_2) +
    geom_linerange(
      aes(x = xvar, ymin = LCL, ymax = UCL, color = tvar),
      linewidth = 2,
      alpha = 0.5
    ) +
    geom_line(aes(x = xvar, y = yvar, color = tvar, group = tvar)) +
    geom_point(aes(x = xvar, y = yvar, color = tvar)) +
    facet_wrap(~fishery_region_f) +
    labs(y = "Predicted catches") +
    scale_color_manual(values = c("#1b9e77", "#7570b3")) +
    theme_bw() +
    theme(
      axis.title.x = element_blank(),
      legend.title = element_blank(),
      strip.background = element_rect(fill = "white")
    )
  return(print(comparison_plot))
}

soos_plot <- plot_mod_results(fit2, mod_dat_soos) + ggtitle("a) Soos creek")
soos_plot

## Naselle  ------------------------------------------------------------------

#making "before" the reference category for period
mod_dat_naselle$period_f <- relevel(
  factor(mod_dat_naselle$period),
  ref = "Before"
)

#making BC the reference category for region (has the most recoveries)
mod_dat_naselle$fishery_region_f <- relevel(
  factor(mod_dat_naselle$fishery_region),
  ref = "BC"
)


fit4 <- glmmTMB(
  n_recovered ~ treatment_control *
    period_f *
    fishery_region_f +
    (1 | brood_year) +
    offset(log_releases),
  family = nbinom2,
  data = mod_dat_naselle
)
summary(fit4)

#save model fit
saveRDS(fit4, "results/naselle_fit.RDS")

#diagnostics
fit4_simres <- simulateResiduals(fit4)


plot(fit4_simres)


testQuantiles(fit4_simres)

plotResiduals(fit4_simres, form = model.frame(fit4)$treatment_control)
plotResiduals(fit4_simres, form = model.frame(fit4)$fishery_region_f)
plotResiduals(fit4_simres, form = model.frame(fit4)$period_f)
testDispersion(fit4_simres)


#plotting results
#prints two different ways of looking at the plots
naselle_plot <- plot_mod_results(fit4, mod_dat_naselle) + ggtitle("b) Naselle")

## Minter  ------------------------------------------------------------------
#making "before" the reference category for period
mod_dat_minter$period_f <- relevel(
  factor(mod_dat_minter$period),
  ref = "Before"
)

#making Washington the reference category for region (has the most recoveries)
mod_dat_minter$fishery_region_f <- relevel(
  factor(mod_dat_minter$fishery_region),
  ref = "Washington"
)


fit6 <- glmmTMB(
  n_recovered ~ treatment_control *
    period_f *
    fishery_region_f +
    (1 | brood_year) +
    offset(log_releases),
  family = nbinom2,
  data = mod_dat_minter
)

summary(fit6)

#save model fit
saveRDS(fit6, "results/minter_fit.RDS")

#diagnostics
fit6_simres <- simulateResiduals(fit6)


plot(fit6_simres)


testQuantiles(fit6_simres)

plotResiduals(fit6_simres, form = model.frame(fit6)$treatment_control)
plotResiduals(fit6_simres, form = model.frame(fit6)$fishery_region_f)

plotResiduals(fit6_simres, form = model.frame(fit6)$period_f)


#plotting results
minter_plot <- plot_mod_results(fit6, mod_dat_minter) +
  ggtitle("c) Minter creek")


#plotting all three together
plot_tog <- soos_plot /
  naselle_plot /
  minter_plot +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

plot_tog

# ggsave(
#   "figures/mod_results.png",
#   plot_tog,
#   dpi = 300,
#   width = 6,
#   height = 10,
#   units = "in"
# )

# Quantitative comparison metrics ----------------------------------------
#Baci metrics based on equations from Chevalier et al. 2019

baci_calc <- function(m) {
  c(
    baci_contrast = (m[["IA"]] - m[["IB"]]) - (m[["CA"]] - m[["CB"]]),
    ci_contribution = abs(m[["IA"]] - m[["IB"]]) - abs(m[["CA"]] - m[["CB"]]),
    ci_divergence = abs(m[["IA"]] - m[["CA"]]) - abs(m[["IB"]] - m[["CB"]])
  )
}

#calculate metrics on real scale accounting for random effect variance
#caluclated as exp(X + sigma_RE/2) based on paper (explores changes in mean accounting for random effects on real scale)
#use draws from multivariate normal to get uncertainty in these metrics
baci_metrics <- function(fit, dat, model_name, nsim = 10000, seed = 123) {
  emm <- emmeans(
    fit,
    ~ treatment_control * period_f * fishery_region_f,
    offset = 0 #get the marginal means without the offset (offset incorporated later)
  )
  emm_df <- as_tibble(emm)
  emm_df$key <- paste0(
    #keys to match to the equations above
    ifelse(emm_df$treatment_control == "Treatment", "I", "C"),
    ifelse(emm_df$period_f == "After", "A", "B")
  )

  offsets <- expand_grid(
    #get the average total realeases (including CWT and non CWT for each combo)
    treatment_control = unique(dat$treatment_control),
    period_f = unique(dat$period_f),
    fishery_region_f = unique(dat$fishery_region_f)
  ) %>%
    arrange(fishery_region_f, period_f, treatment_control)

  avg_offset_rel <- avg_releases %>%
    mutate(
      period_f = relevel(
        factor(avg_releases$period),
        ref = "Before"
      )
    ) %>%
    ungroup() %>%
    filter(Hatchery == dat$model_group[1]) %>%
    right_join(offsets, by = c('treatment_control', "period_f")) %>%
    arrange(fishery_region_f, period_f, treatment_control)
  # print(avg_offset_rel)
  # print(emm_df)

  #brood year sigma
  sigma2 <- as.numeric(VarCorr(fit)$cond$brood_year)

  set.seed(seed)
  #point estimates
  est <- exp(emm_df$emmean + log(avg_offset_rel$mean_releases) + (sigma2 / 2))

  #simulate from a multivariate normal to get uncertainty
  draws <- mvrnorm(nsim, mu = emm_df$emmean, Sigma = vcov(emm))
  #estimates for each draw
  draws2 <- apply(draws, 1, function(x) {
    exp(x + log(avg_offset_rel$mean_releases) + (sigma2 / 2))
  })
  # print(est)
  # print(head(draws))
  # print(str(draws2))
  # print(head(draws2))

  #calculate metrics for each region
  regions <- unique(dat$fishery_region_f)
  nregion <- length(regions)
  out_df <- list()
  for (i in 1:nregion) {
    idx <- which(emm_df$fishery_region_f == regions[i])
    keys <- emm_df$key[idx]
    # print(keys)
    #print(setNames(est[idx], keys))
    #point estimates
    pt <- baci_calc(setNames(est[idx], keys))
    #print(pt)
    #for the full simulated draws for uncertainty
    sims <- (apply(draws2[idx, ], 2, function(x) baci_calc(setNames(x, keys))))
    #print(head(sims))
    #print(str(sims))
    #results for each region
    out_df[[i]] <- tibble(
      fishery_region = regions[i],
      metric = names(pt),
      estimate = unname(pt),
      lcl = apply(sims, 1, quantile, 0.025),
      ucl = apply(sims, 1, quantile, 0.975)
    )
  }

  out_all <- bind_rows(out_df) %>% add_column(model = model_name)
  return(out_all)
}

Naselle_baci <- baci_metrics(fit4, mod_dat_naselle, "Naselle")
Soos_baci <- baci_metrics(fit2, mod_dat_soos, "Soos")
Minter_baci <- baci_metrics(fit6, mod_dat_minter, "Minter")

#save BACI metrics
write_csv(Soos_baci, "results/Soos_baci.csv")
write_csv(Naselle_baci, "results/Naselle_baci.csv")
write_csv(Minter_baci, "results/Minter_baci.csv")

#BACI result table
BACI_all <- bind_rows(Soos_baci, Naselle_baci, Minter_baci) %>%
  pivot_wider(names_from = metric, values_from = c(estimate, lcl, ucl))
BACI_all
# New result plot --------------------------------------------------------
#slightly different plot from above
plot_mod_results_new <- function(fit, dat) {
  EMM_2 <- emmeans(
    fit,
    ~ treatment_control * period_f * fishery_region_f,
    offset = log(1000),
    type = "response"
  )
  print(plot(EMM_2))
  offsets <- expand_grid(
    treatment_control = unique(dat$treatment_control),
    period_f = unique(dat$period_f),
    fishery_region_f = unique(dat$fishery_region_f)
  ) %>%
    arrange(fishery_region_f, period_f, treatment_control)
  #print(offsets)
  avg_offset_rel <- avg_releases %>%
    mutate(
      period_f = relevel(
        factor(avg_releases$period),
        ref = "Before"
      )
    ) %>%
    ungroup() %>%
    filter(Hatchery == dat$model_group[1]) %>%
    right_join(offsets, by = c('treatment_control', "period_f")) %>%
    arrange(fishery_region_f, period_f, treatment_control)
  print(avg_offset_rel)

  EMM_ip_2 <- emmip(
    fit,
    treatment_control ~ period_f | fishery_region_f,
    offset = log(avg_offset_rel$mean_releases),
    CIs = TRUE,
    plotit = FALSE,
    type = "response"
  )
  print(EMM_ip_2)
  comparison_plot <- ggplot(EMM_ip_2) +
    geom_linerange(
      aes(x = xvar, ymin = LCL, ymax = UCL, color = tvar),
      linewidth = 2,
      alpha = 0.5
    ) +
    geom_line(aes(x = xvar, y = yvar, color = tvar, group = tvar)) +
    geom_point(aes(x = xvar, y = yvar, color = tvar)) +
    facet_wrap(
      ~ factor(
        fishery_region_f,
        levels = c("Alaska", "BC", "Washington", "Oregon")
      ),
      nrow = 3,
      scales = "free"
    ) +
    labs(y = "Predicted catch") +
    scale_color_manual(values = c("#1b9e77", "#7570b3")) +
    theme_bw() +
    theme(
      axis.title.x = element_blank(),
      legend.title = element_blank(),
      strip.background = element_rect(fill = "white")
    )
  return(print(comparison_plot))
}

soos_plot_new <- plot_mod_results_new(fit2, mod_dat_soos) #+ ggtitle("a) Mid Puget Sound")
naselle_plot_new <- plot_mod_results_new(fit4, mod_dat_naselle) #+
#ggtitle("b) Washington Coast")
minter_plot_new <- plot_mod_results_new(fit6, mod_dat_minter) #+
#ggtitle("c) South Puget Sound")

#plot BACI metrics
plot_BACI_metric <- function(BACI_res) {
  BACI_res$clr <- ifelse(BACI_res$lcl <= 0 & BACI_res$ucl >= 0, 0, 1)
  p1 <- ggplot(BACI_res) +
    geom_point(
      aes(x = metric, y = estimate, color = as.factor(clr)),
      shape = 1
    ) +
    geom_linerange(aes(
      x = metric,
      ymin = lcl,
      ymax = ucl,
      color = as.factor(clr)
    )) +
    facet_wrap(
      ~ factor(
        fishery_region,
        levels = c("Alaska", "BC", "Washington", "Oregon")
      ),
      nrow = 3
    ) +
    labs(x = NULL, y = "Change in catch") +
    geom_hline(aes(yintercept = 0), linetype = "dashed") +
    scale_x_discrete(
      labels = c("BACI contrast", "CI-contribution", "CI-divergence")
    ) +
    scale_color_manual(values = c("black", "blue")) +
    theme_bw() +
    theme(
      axis.title.x = element_blank(),
      legend.title = element_blank(),
      strip.background = element_rect(fill = "white"),
      legend.position = "none"
    )

  return(print(p1))
}

Naselle_baci_plot <- plot_BACI_metric(Naselle_baci) +
  ggtitle("b) Washington Coast")
Soos_baci_plot <- plot_BACI_metric(Soos_baci) + ggtitle("a) Mid Puget Sound")
Minter_baci_plot <- plot_BACI_metric(Minter_baci) +
  ggtitle("c) South Puget Sound")


#plot together
baci_tog <- Soos_baci_plot / Naselle_baci_plot / Minter_baci_plot

#plot with model results

des <- "
AACCEE
BBDDFF
"
result_plot <- Soos_baci_plot +
  soos_plot_new +
  Naselle_baci_plot +
  naselle_plot_new +
  Minter_baci_plot +
  minter_plot_new +
  plot_layout(design = des, guides = "collect", axes = "collect")
result_plot

ggsave(
  "figures/result_plot.pdf",
  result_plot,
  width = 12,
  height = 10,
  units = "in",
  dpi = 600
)

# Table for supplement ---------------------------------------------------

options(modelsummary_get = "broom")
mods <- list("Soos creek" = fit2, "Naselle" = fit4, "Minter creek" = fit6)
modelsummary(
  mods,
  shape = term ~ model + statistic,
  effects = "fixed",
  component = "cond",
  statistic = "conf.int",
  coef_rename = c(
    "(Intercept)" = "Intercept",
    "treatment_controlTreatment" = "Treatment",
    "period_fAfter" = "After",
    "fishery_region_fOregon" = "Oregon",
    "fishery_region_fBC" = "British Columbia",
    "fishery_region_fAlaska" = "Alaska",
    "fishery_region_fWashington" = "Washington"
  ),
  stars = TRUE,
  output = "modelsummary.docx"
)


# Random effects plot ----------------------------------------------------

re_Soos <- ranef(fit2, condVar = TRUE)
re_Soos_df <- as.data.frame(re_Soos) %>%
  add_column(trmt = "Soos creek") %>%
  mutate(brood_year = as.numeric(as.character(grp)))

re_Naselle <- ranef(fit4, condVar = TRUE)
re_Naselle_df <- as.data.frame(re_Naselle) %>%
  add_column(trmt = "Naselle") %>%
  mutate(brood_year = as.numeric(as.character(grp)))
re_Minter <- ranef(fit6, condVar = TRUE)
re_Minter_df <- as.data.frame(re_Minter) %>%
  add_column(trmt = "Minter creek") %>%
  mutate(brood_year = as.numeric(as.character(grp)))

#combine data frames for plotting
re_all <- bind_rows(re_Soos_df, re_Naselle_df, re_Minter_df)

#plots conditional mode and 2*conditional standard deviation
plt_all_re <- re_all %>%
  ggplot(aes(y = condval, x = brood_year)) +
  geom_point(aes(y = condval), size = 2) +
  geom_linerange(aes(
    ymin = condval - 2 * condsd,
    ymax = condval + 2 * condsd
  )) +
  facet_wrap(~trmt, nrow = 3) +
  xlab("Brood year \n") +
  ylab("\nConditional Mode") +
  scale_x_continuous(breaks = seq(2010, 2022, by = 2)) +
  theme_bw() +
  theme(
    legend.position = "none",
    legend.title = element_blank(),
    strip.background = element_rect(fill = "white")
  )

plt_all_re

ggsave(
  "figures/random_effects.png",
  plt_all_re,
  width = 6,
  height = 6,
  units = "in"
)

# Data summary for paper -------------------------------------------------
summ_soos <- mod_dat_soos %>%
  group_by(treatment_control, period) %>%
  summarise(
    n_rec_tot = sum(n_recovered),
    avg_rec = mean(n_recovered),
    tot_rel = sum(release_total),
    avg_rel = mean(release_total)
  ) %>%
  add_column(region = "Soos")

summ_naselle <- mod_dat_naselle %>%
  group_by(treatment_control, period) %>%
  summarise(
    n_rec_tot = sum(n_recovered),
    avg_rec = mean(n_recovered),
    tot_rel = sum(release_total),
    avg_rel = mean(release_total)
  ) %>%
  add_column(region = "Naselle")

summ_minter <- mod_dat_minter %>%
  group_by(treatment_control, period) %>%
  summarise(
    n_rec_tot = sum(n_recovered),
    avg_rec = mean(n_recovered),
    tot_rel = sum(release_total),
    avg_rel = mean(release_total)
  ) %>%
  add_column(region = "Minter")


summ_all <- bind_rows(summ_soos, summ_naselle, summ_minter)

#caluclate fraction tagged
rel <- read_csv("data/releases.csv")

total_releases_by_brood_year <- filter(
  rel,
  brood_year <= 2022,
  brood_year >= 2010
) %>%
  filter(!is.na(treatment_control)) %>%
  ungroup() %>%
  group_by(brood_year, period, region, release_year, treatment_control) %>%
  summarise(total_releases = sum(total_tags, na.rm = TRUE))

#CWT releases
releases <- rec %>%
  group_by(region, treatment_control, brood_year) %>%
  summarise(CWT_release_total = sum(unique(cwt_total)))

avg_fraction_tagged <- total_releases_by_brood_year %>%
  left_join(releases, by = c("region", "treatment_control", "brood_year")) %>%
  mutate(CWT_release_total = replace_na(CWT_release_total, 0)) %>%
  mutate(prop_tagged = CWT_release_total / total_releases) %>%
  ungroup() %>%
  group_by(period, region, treatment_control) %>%
  summarise(avg_fr_tagged = mean(prop_tagged))

avg_fraction_tagged$Hatchery <- "Naselle"
avg_fraction_tagged$Hatchery[which(
  avg_fraction_tagged$region == "South Sound"
)] <- "Minter"
avg_fraction_tagged$Hatchery[which(
  avg_fraction_tagged$region == "Central Sound"
)] <- "Soos"
avg_fraction_tagged <- avg_fraction_tagged %>%
  ungroup() %>%
  dplyr::select(-region)

summ_all <- summ_all %>%
  left_join(
    avg_fraction_tagged,
    by = c("period", "region" = "Hatchery", "treatment_control")
  )

write_csv(summ_all, "data_summary.csv")

mod_dat_soos %>%
  #group_by(hatchery_location_name_fac) %>%
  summarise(
    max = max(n_recovered),
    by = brood_year[which(n_recovered == max(n_recovered))]
  )
mod_dat_naselle %>%
  #group_by(hatchery_location_name_fac) %>%
  summarise(
    max = max(n_recovered),
    by = brood_year[which(n_recovered == max(n_recovered))]
  )
mod_dat_minter %>%
  #group_by(hatchery_location_name_fac) %>%
  summarise(
    max = max(n_recovered),
    by = brood_year[which(n_recovered == max(n_recovered))]
  )


# Recovery rates for paper supplement-----------------------------------------------

new_dat_soos <- expand_grid(
  treatment_control = c("Control", "Treatment"),
  period = c("Before", "After"),
  fishery_region = c("BC", "Oregon", "Washington"),
  brood_year = NA,
  log_releases = 0
) %>%
  mutate(
    period_f = relevel(
      factor(period),
      ref = "Before"
    ),
    fishery_region_f = relevel(
      factor(fishery_region),
      ref = "Washington"
    )
  )

#get predictions
pred_soos <- predict(
  fit2,
  newdata = new_dat_soos,
  type = "response",
  se.fit = TRUE
)
# add it to data frame
soos_tab <- new_dat_soos %>%
  add_column(predicted_rate = pred_soos$fit, se = pred_soos$se.fit)


new_dat_naselle <- expand_grid(
  treatment_control = c("Control", "Treatment"),
  period = c("Before", "After"),
  fishery_region = c("BC", "Alaska", "Washington"),
  brood_year = NA,
  log_releases = 0
) %>%
  mutate(
    period_f = relevel(
      factor(period),
      ref = "Before"
    ),
    fishery_region_f = relevel(
      factor(fishery_region),
      ref = "BC"
    )
  )

#get predictions
pred_naselle <- predict(
  fit4,
  newdata = new_dat_naselle,
  type = "response",
  se.fit = TRUE
)
# add it to data frame
naselle_tab <- new_dat_naselle %>%
  add_column(predicted_rate = pred_naselle$fit, se = pred_naselle$se.fit)

new_dat_minter <- expand_grid(
  treatment_control = c("Control", "Treatment"),
  period = c("Before", "After"),
  fishery_region = c("BC", "Oregon", "Washington"),
  brood_year = NA,
  log_releases = 0
) %>%
  mutate(
    period_f = relevel(
      factor(period),
      ref = "Before"
    ),
    fishery_region_f = relevel(
      factor(fishery_region),
      ref = "Washington"
    )
  )

#get predictions
pred_minter <- predict(
  fit6,
  newdata = new_dat_minter,
  type = "response",
  se.fit = TRUE
)
# add it to data frame
minter_tab <- new_dat_minter %>%
  add_column(predicted_rate = pred_minter$fit, se = pred_minter$se.fit)

soos_tab <- soos_tab %>% add_column("Model" = "Soos creek")
naselle_tab <- naselle_tab %>% add_column("Model" = "Naselle")
minter_tab <- minter_tab %>% add_column("Model" = "Minter creek")

tabs <- bind_rows(soos_tab, naselle_tab, minter_tab) %>%
  dplyr::select(-c(log_releases, period_f, fishery_region_f, brood_year)) %>%
  pivot_wider(
    id_cols = c(treatment_control, period, fishery_region),
    names_from = Model,
    values_from = c("predicted_rate", "se")
  )

tabs
write_csv(tabs, "model_predicted_rate.csv")
