library(tidyverse)
library(lubridate)
library(tsibble)
library(rbcb)
library(ivreg)

exp_inf <- rbcb::get_twelve_months_inflation_expectations(indic = "IPCA") |>
  filter(base == 0) |>
  group_by(date_ref = format(date, "%Y-%m")) |>
  summarise(ipca_exp_12m = last(median)) |>
  ungroup()

copom_dates <- "https://www.bcb.gov.br/api/servico/sitebcb/copom/atas?quantidade=9999" |>
  jsonlite::fromJSON() |>
  chuck("conteudo") |>
  as_tibble()

copom_agenda <- "https://www.bcb.gov.br/api/servico/sitebcb/agendas/itemmaisvelho?lista=Reuni%C3%B5es%20do%20Copom" |>
  jsonlite::fromJSON() |>
  chuck("conteudo") |>
  as_tibble()

selic_expec <- get_selic_market_expectations() |>
  filter(base == 0)

selic_expec_dates <- selic_expec |>
  select(date, Reuniao) |>
  mutate(ano = str_extract(Reuniao, "(?<=/)\\d{4}") |> as.integer()) |>
  arrange(ano, date) |>
  distinct(Reuniao, ano) |>
  group_by(ano) |>
  mutate(id = row_number())

copom_dates_current_year <- copom_agenda |>
  filter(evento == "Reunião do Copom") |>
  mutate(data_reuniao = as_date(dataEvento)) |>
  group_by(ano_mes = yearmonth(data_reuniao)) |>
  filter(data_reuniao == max(data_reuniao)) |>
  ungroup() |>
  transmute(
    data_reuniao,
    ano = year(data_reuniao)
  ) |>
  filter(data_reuniao > max(as_date(copom_dates$dataReferencia)))

copom_dates <- copom_dates |>
  mutate(
    data_reuniao = as_date(dataReferencia),
    ano = year(data_reuniao)
  ) |>
  arrange(data_reuniao) |>
  select(-c(dataReferencia, dataPublicacao, titulo, nroReuniao)) |>
  filter(ano %in% selic_expec_dates$ano) |>
  bind_rows(copom_dates_current_year) |>
  group_by(ano) |>
  mutate(id = row_number()) |>
  ungroup() |>
  left_join(selic_expec_dates, by = c("ano", "id")) |>
  select(-c(id, ano))

selic_expec <- selic_expec |>
  select(data_expectativa = date, Reuniao, median) |>
  left_join(copom_dates, by = "Reuniao") |>
  arrange(data_expectativa) |>
  mutate(
    h = lubridate::interval(data_expectativa, data_reuniao) |> as.period()
  ) |>
  group_by(ano_mes = yearmonth(data_expectativa)) |>
  filter(
    h >= years(1) - days(15),
    h <= years(1) + days(15)
  ) |>
  group_by(date_ref = format(ano_mes, "%Y-%m")) |>
  filter(data_expectativa == max(data_expectativa)) |>
  ungroup() |>
  mutate(
    date_ref = date_ref,
    selic_expec = median,
    .keep = "none"
  )

metas_anuais <- tibble::tribble(
  ~ano, ~meta,
  1999, 8.00,
  2000, 6.00,
  2001, 4.00,
  2002, 3.50,
  2003, 4.00,
  2004, 5.50,
  2005, 4.50,
  2006, 4.50,
  2007, 4.50,
  2008, 4.50,
  2009, 4.50,
  2010, 4.50,
  2011, 4.50,
  2012, 4.50,
  2013, 4.50,
  2014, 4.50,
  2015, 4.50,
  2016, 4.50,
  2017, 4.50,
  2018, 4.50,
  2019, 4.25,
  2020, 4.00,
  2021, 3.75,
  2022, 3.50,
  2023, 3.25,
  2024, 3.00
)

datas_mensais <- tibble(
  data = seq(from = as.Date("1999-01-01"), to = as.Date("2024-12-01"), by = "month")
)

metas_mensais <- datas_mensais |> 
  mutate(
    ano = year(data),
    date_ref = format(data, "%Y-%m")) |> 
  left_join(metas_anuais, by = "ano") |> 
  select(date_ref, meta_ipca=meta)

selic1 <- rbcb::get_series(
    code = c("selic" = 432),
    start_date = "2001-01-01",
    end_date = "2005-12-31"
  ) |>
  mutate(
    date_ref = format(date, "%Y-%m")
  ) |>
  group_by(date_ref) |>
  summarise(
    selic = last(selic)
  ) |>
  ungroup()

selic2 <- rbcb::get_series(
    code = c("selic" = 432),
    start_date = "2006-01-01",
    end_date = "2010-12-31"
  ) |>
  mutate(
    date_ref = format(date, "%Y-%m")
  ) |>
  group_by(date_ref) |>
  summarise(
    selic = last(selic)
  ) |>
  ungroup()

selic3 <- rbcb::get_series(
    code = c("selic" = 432),
    start_date = "2011-01-01",
    end_date = "2015-12-31"
  ) |>
  mutate(
    date_ref = format(date, "%Y-%m")
  ) |>
  group_by(date_ref) |>
  summarise(
    selic = last(selic)
  ) |>
  ungroup()

selic4 <- rbcb::get_series(
    code = c("selic" = 432),
    start_date = "2016-01-01",
    end_date = "2020-12-31"
  ) |>
  mutate(
    date_ref = format(date, "%Y-%m")
  ) |>
  group_by(date_ref) |>
  summarise(
    selic = last(selic)
  ) |>
  ungroup()

selic5 <- rbcb::get_series(
    code = c("selic" = 432),
    start_date = "2021-01-01",
    end_date = "2025-08-29"
  ) |> 
  mutate(
    date_ref = format(date, "%Y-%m")
  ) |>
  group_by(date_ref) |>
  summarise(
    selic = last(selic)
  ) |>
  ungroup()

selic <- bind_rows(
  selic1,
  selic2,
  selic3,
  selic4,
  selic5
)

ibc <- rbcb::get_series(
  code = c(
    "ibc_ex_agro" = 29608,
    "ibc_br" = 24364
  )
) |>
  reduce(full_join, by = "date") |>
  mutate(
    date_ref = format(date, "%Y-%m"),
    ln_ibc_br = log(ibc_br),
    ln_ibc_ex_agro = log(ibc_ex_agro),
    hiato_ex_agro = mFilter::hpfilter(
      ln_ibc_ex_agro,
      freq = 129600
    )$cycle*100,
    hiato = mFilter::hpfilter(
      log(ibc_br),
      freq = 129600
    )$cycle*100
  )

dados_reg <- metas_mensais |> 
  left_join(selic, by = "date_ref") |> 
  left_join(exp_inf, by = "date_ref") |> 
  left_join(selic_expec, by = "date_ref") |> 
  left_join(ibc, by = "date_ref") |> 
  mutate(selic_expec = case_when(
    date_ref == "2006-09" ~ 12.88,
    .default = selic_expec
  )) |> 
  drop_na() |> 
  mutate(
    rr_ex_ante = selic_expec - ipca_exp_12m,
    rr_trend = mFilter::hpfilter(
      selic_expec - ipca_exp_12m,
      freq = 129600
    )$trend,
    selic_lag1 = lag(selic, 1),
    selic_lag2 = lag(selic, 2),
    juros_gap = selic - (rr_trend + meta_ipca),
    juros_gap_lag1 = selic_lag1 - (rr_trend + meta_ipca),
    juros_gap_lag2 = selic_lag2 - (rr_trend + meta_ipca),
    inf_gap = ipca_exp_12m - meta_ipca,
    inf_gap_lag1 = lag(inf_gap, 1),
    juros_gap_lag3 = lag(juros_gap, 3),
    hiato_lag1 = lag(hiato, 1),
    hiato_ex_agro_lag1 = lag(hiato_ex_agro, 1)
  ) |> 
  na.omit()

ols_model <- lm(juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap, data = dados_reg)
summary(ols_model)

coefs_ols <- coef(ols_model)
theta1_ols <- coefs_ols["juros_gap_lag1"]
theta2_ols <- coefs_ols["juros_gap_lag2"]
gamma_ols <- coefs_ols["inf_gap"]
theta3_ols <- gamma_ols / (1 - theta1_ols - theta2_ols)
cat("\n--- Parâmetros Estruturais (OLS) ---\n")
cat("Theta 1 (inércia 1):", round(theta1_ols, 3), "\n")
cat("Theta 2 (inércia 2):", round(theta2_ols, 3), "\n")
cat("Theta 3 (resposta à inflação):", round(theta3_ols, 3), "\n")


tsls_model <- ivreg(juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap | 
                                juros_gap_lag1 + juros_gap_lag2 + inf_gap_lag1 + juros_gap_lag3,
                    data = dados_reg)
summary(tsls_model)

# Recuperando os parâmetros estruturais a partir do 2SLS
coefs_2sls <- coef(tsls_model)
theta1_2sls <- coefs_2sls["juros_gap_lag1"]
theta2_2sls <- coefs_2sls["juros_gap_lag2"]
gamma_2sls <- coefs_2sls["inf_gap"]

theta3_2sls <- gamma_2sls / (1 - theta1_2sls - theta2_2sls)

cat("\n--- Parâmetros Estruturais (2SLS) ---\n")
cat("Theta 1 (inércia 1):", round(theta1_2sls, 3), "\n")
cat("Theta 2 (inércia 2):", round(theta2_2sls, 3), "\n")
cat("Theta 3 (resposta à inflação):", round(theta3_2sls, 3), "\n")








ols_model_hiato <- lm(juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap + hiato, 
                      data = dados_reg)
summary(ols_model_hiato)

# Recuperando os parâmetros
coefs_ols_h <- coef(ols_model_hiato)
theta1_ols_h <- coefs_ols_h["juros_gap_lag1"]
theta2_ols_h <- coefs_ols_h["juros_gap_lag2"]
gamma_pi_ols_h <- coefs_ols_h["inf_gap"]
gamma_y_ols_h <- coefs_ols_h["hiato"]

theta3_ols_h <- gamma_pi_ols_h / (1 - theta1_ols_h - theta2_ols_h)
theta4_ols_h <- gamma_y_ols_h / (1 - theta1_ols_h - theta2_ols_h)

cat("\n--- Parâmetros Estruturais (OLS) ---\n")
cat("Theta 1 (inércia 1):", round(theta1_ols_h, 3), "\n")
cat("Theta 2 (inércia 2):", round(theta2_ols_h, 3), "\n")
cat("Theta 3 (resposta à inflação):", round(theta3_ols_h, 3), "\n")
cat("Theta 4 (resposta ao hiato):", round(theta4_ols_h, 3), "\n")

lmtest::bptest(ols_model_hiato)
lmtest::dwtest(ols_model_hiato)


library(sandwich)
library(lmtest)

coeftest(ols_model_hiato, vcov = vcovHAC(ols_model_hiato))
