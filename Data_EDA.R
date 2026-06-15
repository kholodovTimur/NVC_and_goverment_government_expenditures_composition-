library(tidyverse)
library(janitor)

library(panelView)

library(vdemdata)



library(modelsummary)
library(patchwork)
library(tinytable)

library(countrycode)

library(stargazer)

#### Подготовка датасета ####

data(vdem)

vdem <- tibble(vdem) 

vdem <- vdem |>
  select(
    country_name,
    COWcode,
    year,
    v2x_regime
  ) |>
  rename(
    country = country_name
  ) |> 
  mutate(
    regime = if_else((v2x_regime == 1) | (v2x_regime == 0), 'Autocracy', 'Democracy')
  ) |> 
  filter(year >= 1950) |>
  drop_na(COWcode)

###

barnum <- read_csv("https://ourworldindata.org/grapher/military-spending-as-a-share-of-gdp-gmsd.csv?v=1&csvType=full&useColumnShortNames=true")

barnum <- barnum |>
  select(!c(code, owid_region)) |>
  rename(country = entity,
         barnum_milExp = milexgdp) |>
  mutate(
    COWcode = countrycode(country, 'country.name', 'cown') # Aruba, Natal, Northern Ireland, Ottoman Empire, Palestine, Palestinian Territories, Serbia, Tibet, Western Sahara
  ) |>
  drop_na(COWcode) |>
  filter(year > 1949)

###

speed <- read_excel('SPEED2019.xls') |>
  filter(varname %in% c('edu_pctexp', 'hl_pctexp', 'sp_pctexp')) |>
  pivot_longer(y1980:last_col(), values_to = "spending", names_to = 'year') |>
  mutate(year = as.numeric(str_remove(year, pattern = 'y'))) |>
  select(isocode, year, varname, spending) |>
  pivot_wider(names_from = varname, values_from = spending) |>
  mutate(COWcode = countrycode(isocode, 'iso3c', 'cown')) |>
  select(!isocode) |>
  filter(is.na(hl_pctexp) == F, is.na(edu_pctexp) == F, is.na(sp_pctexp) == F) |>
  mutate(spend = hl_pctexp + edu_pctexp + sp_pctexp) |>
  select(!c(hl_pctexp, edu_pctexp, sp_pctexp))
  

###

maddison <- read_csv("https://ourworldindata.org/grapher/gdp-per-capita-maddison-project-database.csv?v=1&csvType=full&useColumnShortNames=true")

maddison <- maddison |>
  select(!c(gdp_per_capita__annotations, code)) |>
  rename(country = entity,
         maddison_gdp = gdp_per_capita) |>
  mutate(
    COWcode = countrycode(country, 'country.name', 'cown') # Aruba, Natal, Northern Ireland, Ottoman Empire, Palestine, Palestinian Territories, Serbia, Tibet, Western Sahara
  ) |>
  drop_na(COWcode) |> 
  filter(year >= 1950) 

maddison <- maddison |>
  group_by(year, COWcode) |>
  reframe(
    country = unique(country),
    year = unique(year),
    maddison_gdp = max(maddison_gdp),
    COWcode = COWcode
  )

###
  
oil <- read_csv("https://ourworldindata.org/grapher/oil-rents-as-a-share-of-gdp.csv?v=1&csvType=full&useColumnShortNames=true")

oil <- oil |> 
  select(!code) |>
  rename(country = entity,
         oil = ny_gdp_petr_rt_zs) |>
  mutate(
    COWcode = countrycode(country, 'country.name', 'cown')
  ) |>
  filter(year > 1949) |>
  drop_na(COWcode)

###

wars <- read_csv("https://ourworldindata.org/grapher/states-involved-in-interstate-conflicts.csv?v=1&csvType=full&useColumnShortNames=true")

wars <- wars |>
  select(!code) |>
  rename(
    country = entity,
    conflict = participated_in_conflict__hostlev_all
  ) |>
  mutate(
    COWcode = countrycode(country, 'country.name','cown')
  ) |>
  drop_na(COWcode)

###

navco_12 <- read_excel("NAVCO 1.2.xlsx") |>
  rename_with(tolower) |>
  rename(
    country = location
  ) |>
  mutate(
    COWcode = countrycode(country, 'country.name','cown')
  ) |>
  filter(byear < 1999) |>
  select(country, 
         start_year = byear,
         end_year = eyear,
         campaign,
         viol, nonviol,
         success, 
         limited, 
         failure,
         regchange, secession, fselfdet, other, defect, COWcode)

cisr <- read_excel("CISR_1.3.xlsx") |>
  select(country,
         start_year, end_year,
         campaign = name,
         viol = armed,
         nonviol = unarmed,
         iso3c, 
         success = successful, limited, 
         failure = failed,
         defect = military_defection,
         regchange = regime_change,
         islamistic, democratic, social,
         secession = separatism, other) |>
    mutate(
      COWcode = countrycode(iso3c, 'iso3c','cown')
    ) |>
  select(!iso3c)

navco_12 <- navco_12 |>
  bind_rows(cisr)

navco_12
  
###

df <- vdem |>
  left_join(barnum |> select(!country), by = join_by(COWcode, year)) |>
  left_join(speed, by = join_by(COWcode, year)) |>
  left_join(maddison |> select(!country), by = join_by(COWcode, year)) |>
  left_join(oil |> select(!country), by = join_by(COWcode, year)) |>
  left_join(wars |> select(!country), by = join_by(COWcode, year)) |>
  left_join(navco_12 |> select(!country), by = join_by(COWcode, between(year, start_year, end_year)))

df

###

df |>
  get_dupes(COWcode, year)

revs_collapse <- function(x,y) {
  if (count(x)[['n']] > 1) {
    x |> reframe(
      across(country:conflict, \(x) unique(x)),
      n_campaings = count(x)[['n']],
      start_year = min(start_year),
      end_year = max(end_year),
      campaign = str_flatten(campaign, collapse = '/'),
      across(viol:social, \(x) max(x))
    )
  } else {x |> mutate(n_campaings = if_else(is.na(campaign) == F, 1,0))}
}

df <- df |>
  group_by(COWcode, year) |>
  group_modify(\(x,y) revs_collapse(x,y)) |>
  ungroup()

df |>
  get_dupes(COWcode, year)

###

df <- df |>
  mutate(
    treatment_success = case_when(
      (nonviol == 1 & viol == 0) &
      (success == 1 & limited == 0 & failure == 0) &
      (regchange == 1 & (fselfdet == 0 | is.na(fselfdet))  &
      (secession == 0 | is.na(secession)) &
      (other == 0 | is.na(other)) &
      (islamistic == 0 | is.na(islamistic))) ~ 1,
      n_campaings == 0 ~ 0,
      .default = NA
    ),
    treatment_failure = case_when(
      (nonviol == 1 & viol == 0) &
      (success ==  0 & (limited == 1 | failure == 1)) &
      (regchange == 1 & (fselfdet == 0 | is.na(fselfdet)) & (secession == 0 | is.na(secession)) & (other == 0 | is.na(other)) & (islamistic == 0 | is.na(islamistic))) ~ 1,
      n_campaings == 0 ~ 0,
      .default = NA
    )
    )

df <- df |>
  mutate(
    success_with_defect = case_when(
      (treatment_success == 1) & (defect == 1) ~ 1,
      (treatment_success == 0) ~ 0,
      .default = NA
    ),
    success_without_defect = case_when(
      (treatment_success == 1) & (defect == 0) ~ 1,
      (treatment_success == 0) ~ 0,
      .default = NA
    ),
    failure_with_defect = case_when(
      (treatment_failure == 1) & (defect == 1) ~ 1,
      (treatment_failure == 0) ~ 0,
      .default = NA
    ),
    failure_without_defect = case_when(
      (treatment_failure == 1) & (defect == 0) ~ 1,
      (treatment_failure == 0) ~ 0,
      .default = NA
    )
  )

view(df)

#### EDA ####



hist(df$barnum_milExp)

df <- df |>
  mutate(log_milExp = log(barnum_milExp),
         log_gdp = log(maddison_gdp),
         asinh_oil = asinh(oil),
         log_spend = log(spend))

hist(df$log_barnum_milExp)

###

df |>
  distinct(campaign, .keep_all = TRUE) |>
  summarise(sum(success_with_defect, na.rm = T),
            sum(success_without_defect, na.rm = T),
            sum(failure_with_defect, na.rm = T),
            sum(failure_without_defect, na.rm = T))



df |>
  group_by(defect, treatment_success) |>
  count()

df |> distinct(campaign, .keep_all = TRUE) |>
  group_by(regime, treatment_success, treatment_failure) |>
  filter(is.na(barnum_milExp) == F) |>
  count()

df |> distinct(campaign, .keep_all = TRUE) |>
  group_by(regime, treatment_success, treatment_failure) |>
  filter(is.na(spend) == F) |>
  count()

###

df

df |>
  select(barnum_milExp, spend, maddison_gdp, oil) |>
  datasummary_skim(type = "numeric", histogram = FALSE, output = "latex_tabular")

###

panelview(df, sipri_milExp ~ treatment_success, index = c('COWcode','year')) + panelview(df, barnum_milExp ~ treatment_success, index = c('COWcode','year'))

panelview(df, barnum_milExp ~ treatment_success + maddison_gdp + oil + conflict + v2x_regime, index = c('COWcode','year')) + theme_minimal()

###

datasummary((`Успешная ненасильственная кампания / Тип режима` = Factor(treatment_success_start)) ~ Factor(regime), df, fmt = 0)

datasummary((`Неудачная ненасильственная кампания / Тип режима` = Factor(treatment_failure_start)) ~ Factor(regime), df, fmt = 0)

###

datasummary_skim(df, histogram = FALSE)

###

write_csv2(df)


