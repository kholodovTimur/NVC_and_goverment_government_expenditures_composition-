library(tidyverse)
library(cbwsdid)
library(patchwork)
library(ggplot2)
library(fixest)

fit_success_with_defect_barnum <- cbwsdid(
  data = df,
  y = "log_milExp",
  d = "success_with_defect",
  id = c("COWcode", "year"),
  kappa = c(-3, 7), post_path = 'relaxed',
  history.length = 1,
  design = 'switch01',
  refinement.method = "weightit",
  covs.formula = ~ lag(log_milExp, 1:3) + lag(log_gdp, 1:3) + lag(conflict, 1:3) + lag(asinh_oil, 1:3),
  refinement.args = list(method = "ebal"),
  moderation.formula	= ~ lag(regime,1)
)

cbwsdid_subexperiments(fit_success_with_defect_barnum)$overall

cbwsdid_balance(fit_success_with_defect_barnum)$overall

model_success_with_defect_barnum <- attr(fit_success_with_defect_barnum, 'cbwsdid')

model_success_with_defect_barnum$pooled_moderation_model

fit_success_with_defect_barnum_qoi_simple <- cbwsdid_qoi(
  fit_success_with_defect_barnum,
  type = "simple",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy', 'Democracy'))
)

fit_success_with_defect_barnum_qoi_simple

fit_success_with_defect_barnum_qoi_pooled <- cbwsdid_qoi(
  fit_success_with_defect_barnum,
  type = "pooled",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy'))
)

fit_success_with_defect_barnum_qoi_pooled

fit_success_with_defect_barnum_qoi_dynamic <- cbwsdid_qoi(
  fit_success_with_defect_barnum,
  type = "dynamic",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy', 'Democracy'))
)

fit_success_with_defect_barnum_qoi_dynamic

###

fit_success_without_defect_barnum <- cbwsdid(
  data = df,
  y = "log_milExp",
  d = "success_without_defect",
  id = c("COWcode", "year"),
  kappa = c(-3, 7), post_path = 'relaxed',
  history.length = 1,
  design = 'switch01',
  refinement.method = "weightit",
  covs.formula = ~ lag(log_milExp, 1:3) + lag(log_gdp, 1:3) + lag(conflict, 1:3) + lag(asinh_oil, 1:3),
  refinement.args = list(method = "ebal"),
  moderation.formula	= ~ lag(regime,1)
)

cbwsdid_subexperiments(fit_success_without_defect_barnum)$overall

cbwsdid_balance(fit_success_without_defect_barnum)$overall

model_success_without_defect_barnum <- attr(fit_success_without_defect_barnum, 'cbwsdid')

model_success_without_defect_barnum$pooled_moderation_model

fit_success_without_defect_barnum_qoi_simple <- cbwsdid_qoi(
  fit_success_without_defect_barnum,
  type = "simple",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy', 'Democracy'))
)

fit_success_without_defect_barnum_qoi_simple

fit_success_without_defect_barnum_qoi_pooled <- cbwsdid_qoi(
  fit_success_without_defect_barnum,
  type = "pooled",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy', 'Democracy'))
)

fit_success_without_defect_barnum_qoi_pooled

fit_success_without_defect_barnum_qoi_dynamic <- cbwsdid_qoi(
  fit_success_without_defect_barnum,
  type = "dynamic",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy','Democracy'))
)

fit_success_without_defect_barnum_qoi_dynamic

###

fit_failure_without_defect_barnum <- cbwsdid(
  data = df,
  y = "log_milExp",
  d = "failure_without_defect",
  id = c("COWcode", "year"),
  kappa = c(-3, 7), post_path = 'relaxed',
  history.length = 1,
  design = 'switch01',
  refinement.method = "weightit",
  covs.formula = ~ lag(log_milExp, 1:3) + lag(log_gdp, 1:3) + lag(conflict, 1:3) + lag(asinh_oil, 1:3),
  refinement.args = list(method = "ebal"),
  moderation.formula	= ~ lag(regime,1)
)

cbwsdid_subexperiments(fit_failure_without_defect_barnum)$overall

cbwsdid_balance(fit_failure_without_defect_barnum)$overall

model_fit_failure_without_defect_barnum <- attr(fit_failure_without_defect_barnum, 'cbwsdid')

model_fit_failure_without_defect_barnum$pooled_moderation_model

fit_failure_without_defect_barnum_simple <- cbwsdid_qoi(
  fit_failure_without_defect_barnum,
  type = "simple",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy', 'Democracy'))
)

fit_failure_without_defect_barnum_simple

fit_failure_without_defect_barnum_qoi_pooled <- cbwsdid_qoi(
  fit_failure_without_defect_barnum,
  type = "pooled",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy', 'Democracy'))
)

fit_failure_without_defect_barnum_qoi_pooled

fit_failure_without_defect_barnum_qoi_dynamic <- cbwsdid_qoi(
  fit_failure_without_defect_barnum,
  type = "dynamic",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy','Democracy'))
)

fit_failure_without_defect_barnum_qoi_dynamic

###
library(ggh4x)

###
fit_failure_without_defect_barnum_qoi_dynamic |>
  mutate(result = 'Failure',
         defection = 'Defection = 0') |>
  rows_append(fit_success_with_defect_barnum_qoi_dynamic |>
                mutate(result = 'Success',
                       defection = 'Defection = 1')) |>
  rows_append(fit_success_without_defect_barnum_qoi_dynamic |>
                            mutate(result = 'Success',
                                   defection = 'Defection = 0')) |>
  ggplot() +
  facet_nested_wrap(regime_l1 ~ result + defection,  nest_line = element_line(colour = "black")) +
  geom_errorbar(aes(x = et, ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.7), width = 0.5) +
  geom_point(aes(x = et, y = estimate), position = position_dodge(width = 0.7)) +
  geom_vline(aes(xintercept = -1), linetype = 'dashed') +
  geom_hline(aes(yintercept = 0), linetype = 'dashed') +
  labs(title = 'Влияние ненасильственных кампаний\nна вооруженные расходы',
       caption = '95% Conf.int; Оценено с помощью CBWSDID; kappa = -3:7; Entropy balancing',
       x = 'Период',
       y = 'ATT (% Gov.Exp)') +
  theme_light()

###

cbwsdid_balance(fit_success_with_defect_barnum)


cbwsdid_covfit_success_with_defect_barnum


###


### HYP ABOUT DIF IN DEFECTION

dif_defection_pooled <- fit_success_with_defect_barnum_qoi_pooled |> mutate(Defection = 1) |>
  bind_rows(fit_success_without_defect_barnum_qoi_pooled |>
              mutate(Defection = 0)) |>
  filter(regime_l1 == 'autocracy') 

dif_defection_pooled


### SPEND ###

fit_success_spend <- cbwsdid(
  data = df,
  y = "spend",
  d = "treatment_success",
  id = c("COWcode", "year"),
  kappa = c(-3, 7), post_path = 'relaxed',
  history.length = 1,
  design = 'switch01',
  refinement.method = "weightit",
  covs.formula = ~ lag(spend, 1:3) + lag(log_gdp, 1:3) + lag(conflict, 1:3) + lag(asinh_oil, 1:3),
  refinement.args = list(method = "ebal"),
  moderation.formula	= ~ lag(regime,1)
  
)


cbwsdid_subexperiments(fit_success_spend)$overall

cbwsdid_balance(fit_success_spend)$overall


fit_success_spend_qoi_simple <- cbwsdid_qoi(
  fit_success_spend,
  type = "simple",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy','Democracy'))
)

fit_success_spend_qoi_simple

fit_success_spend_qoi_pooled <- cbwsdid_qoi(
  fit_success_spend,
  type = "pooled",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('autocracy','democracy'))
)

fit_success_spend_qoi_pooled

fit_success_spend_qoi_dynamic <- cbwsdid_qoi(
  fit_success_spend,
  type = "dynamic",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy','Democracy'))
)

fit_success_spend_qoi_dynamic

###

fit_failure_spend <- cbwsdid(
  data = df,
  y = "spend",
  d = "treatment_failure",
  id = c("COWcode", "year"),
  kappa = c(-3, 7), post_path = 'relaxed',
  history.length = 1,
  design = 'switch01',
  refinement.method = "weightit",
  covs.formula = ~ lag(spend, 1:3) + lag(log_gdp, 1:3) + lag(conflict, 1:3) + lag(asinh_oil, 1:3),
  refinement.args = list(method = "ebal"),
  moderation.formula	= ~ lag(regime,1)
  
)

cbwsdid_subexperiments(fit_failure_spend)$overall

cbwsdid_balance(fit_failure_spend)$overall


fit_failure_spend_qoi_simple <- cbwsdid_qoi(
  fit_failure_spend,
  type = "simple",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('autocracy','democracy'))
)

fit_failure_spend_qoi_simple

fit_failure_spend_qoi_pooled <- cbwsdid_qoi(
  fit_failure_spend,
  type = "pooled",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('autocracy','democracy'))
)

fit_failure_spend_qoi_pooled

fit_failure_spend_qoi_dynamic <- cbwsdid_qoi(
  fit_failure_spend,
  type = "dynamic",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy','Democracy'))
)

fit_failure_spend_qoi_dynamic


###
fit_failure_spend_qoi_dynamic |>
  mutate(result = 'Failure') |>
  rows_append(fit_success_spend_qoi_dynamic |>
                mutate(result = 'Success')) |>
  ggplot() +
  facet_grid(regime_l1 ~ result) +
  geom_errorbar(aes(x = et, ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.7), width = 0.5) +
  geom_point(aes(x = et, y = estimate), position = position_dodge(width = 0.7)) +
  geom_vline(aes(xintercept = -1), linetype = 'dashed') +
  geom_hline(aes(yintercept = 0), linetype = 'dashed') +
  labs(title = 'Влияние ненасильственных кампаний\nна социальные расходы',
       caption = '95% Conf.int; Оценено с помощью CBWSDID; kappa = -3:7; Entropy balancing',
       x = 'Период',
       y = 'ATT (% Gov. Exp)') +
  theme_light()

###

### ROBUST CHECK FOR SUCCESS WITH DEFECT

fit_success_with_defect_barnum_cbps_3_7 <- cbwsdid(
  data = df,
  y = "log_milExp",
  d = "success_with_defect",
  id = c("COWcode", "year"),
  kappa = c(-3, 7), post_path = 'relaxed',
  history.length = 1,
  design = 'switch01',
  refinement.method = "weightit",
  covs.formula = ~ lag(log_milExp, 1:3) + lag(log_gdp, 1:3) + lag(conflict, 1:3) + lag(asinh_oil, 1:3),
  refinement.args = list(method = "cbps"),
  moderation.formula	= ~ lag(regime,1)
)

fit_success_with_defect_barnum_cbps_3_7_qoi_dynamic <- cbwsdid_qoi(
  fit_success_with_defect_barnum_cbps_3_7,
  type = "dynamic",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy','Democracy'))
)

fit_success_without_defect_barnum_cbps_3_7 <- cbwsdid(
  data = df,
  y = "log_milExp",
  d = "success_without_defect",
  id = c("COWcode", "year"),
  kappa = c(-3, 7), post_path = 'relaxed',
  history.length = 1,
  design = 'switch01',
  refinement.method = "weightit",
  covs.formula = ~ lag(log_milExp, 1:3) + lag(log_gdp, 1:3) + lag(conflict, 1:3) + lag(asinh_oil, 1:3),
  refinement.args = list(method = "cbps"),
  moderation.formula	= ~ lag(regime,1)
)

fit_success_without_defect_barnum_cbps_3_7_qoi_dynamic <- cbwsdid_qoi(
  fit_success_without_defect_barnum_cbps_3_7,
  type = "dynamic",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy','Democracy'))
)

fit_failure_without_defect_barnum_cbps_3_7 <- cbwsdid(
  data = df,
  y = "log_milExp",
  d = "failure_without_defect",
  id = c("COWcode", "year"),
  kappa = c(-3, 7), post_path = 'relaxed',
  history.length = 1,
  design = 'switch01',
  refinement.method = "weightit",
  covs.formula = ~ lag(log_milExp, 1:3) + lag(log_gdp, 1:3) + lag(conflict, 1:3) + lag(asinh_oil, 1:3),
  refinement.args = list(method = "cbps"),
  moderation.formula	= ~ lag(regime,1)
)

fit_failure_without_defect_barnum_cbps_3_7_qoi_dynamic <- cbwsdid_qoi(
  fit_failure_without_defect_barnum_cbps_3_7,
  type = "dynamic",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy','Democracy'))
)

####

cbps_mil <- fit_failure_without_defect_barnum_cbps_3_7_qoi_dynamic |>
  mutate(result = 'Failure',
         defection = 'Defection = 0') |>
  rows_append(fit_success_with_defect_barnum_cbps_3_7_qoi_dynamic|>
                mutate(result = 'Success',
                       defection = 'Defection = 1')) |>
  rows_append(fit_success_without_defect_barnum_cbps_3_7_qoi_dynamic |>
                mutate(result = 'Success',
                       defection = 'Defection = 0')) |>
  ggplot() +
  facet_nested_wrap(regime_l1 ~ result + defection,  nest_line = element_line(colour = "black")) +
  geom_errorbar(aes(x = et, ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.7), width = 0.5) +
  geom_point(aes(x = et, y = estimate), position = position_dodge(width = 0.7)) +
  geom_vline(aes(xintercept = -1), linetype = 'dashed') +
  geom_hline(aes(yintercept = 0), linetype = 'dashed') +
  labs(title = 'Влияние ненасильственных кампаний\nна вооруженные расходы',
       caption = '95% Conf.int; Оценено с помощью CBWSDID; kappa = -3:7; Covariate Balancing Propensity Score',
       x = 'Период',
       y = 'ATT (% Gov.Exp)') +
  theme_light()




#### ROBUST CHECK FOR ####

fit_success_speed_cbps_3_7 <- cbwsdid(
  data = df,
  y = "log_milExp",
  d = "treatment_success",
  id = c("COWcode", "year"),
  kappa = c(-3, 7), post_path = 'relaxed',
  history.length = 1,
  design = 'switch01',
  refinement.method = "weightit",
  covs.formula = ~ lag(log_milExp, 1:3) + lag(log_gdp, 1:3) + lag(conflict, 1:3) + lag(asinh_oil, 1:3),
  refinement.args = list(method = "cbps"),
  moderation.formula	= ~ lag(regime,1)
)

fit_success_speed_cbps_3_7_cbps_3_7_qoi_dynamic <- cbwsdid_qoi(
  fit_success_speed_cbps_3_7,
  type = "dynamic",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy','Democracy'))
)

fit_failure_speed_cbps_3_7 <- cbwsdid(
  data = df,
  y = "log_milExp",
  d = "treatment_failure",
  id = c("COWcode", "year"),
  kappa = c(-3, 7), post_path = 'relaxed',
  history.length = 1,
  design = 'switch01',
  refinement.method = "weightit",
  covs.formula = ~ lag(log_milExp, 1:3) + lag(log_gdp, 1:3) + lag(conflict, 1:3) + lag(asinh_oil, 1:3),
  refinement.args = list(method = "cbps"),
  moderation.formula	= ~ lag(regime,1)
)

fit_failure_speed_cbps_3_7_qoi_dynamic <- cbwsdid_qoi(
  fit_failure_speed_cbps_3_7,
  type = "dynamic",
  model_type = "moderated",
  newdata = data.frame(regime_l1 = c('Autocracy','Democracy'))
)

cbps_speed <- fit_failure_speed_cbps_3_7_qoi_dynamic |>
  mutate(result = 'Failure') |>
  rows_append(fit_success_speed_cbps_3_7_cbps_3_7_qoi_dynamic |>
                mutate(result = 'Success')) |>
  ggplot() +
  facet_grid(regime_l1 ~ result) +
  geom_errorbar(aes(x = et, ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.7), width = 0.5) +
  geom_point(aes(x = et, y = estimate), position = position_dodge(width = 0.7)) +
  geom_vline(aes(xintercept = -1), linetype = 'dashed') +
  geom_hline(aes(yintercept = 0), linetype = 'dashed') +
  labs(title = 'Влияние ненасильственных кампаний\nна социальные расходы',
       caption = '95% Conf.int; Оценено с помощью CBWSDID; kappa = -3:7; Covariate Balancing Propensity Score',
       x = 'Период',
       y = 'ATT (% Gov. Exp)') +
  theme_light()

cbwsdid_balance(fit_success_speed_cbps_3_7)$overall


