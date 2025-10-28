## packages
library(tidyverse)
library(lubridate)
library(tsibble)
library(rbcb)
library(ivreg)
library(sandwich)
library(lmtest)
library(quantreg)
library(gmm)

## inflation_expectations_12_months_ahead
exp_inf <- rbcb::get_twelve_months_inflation_expectations(indic = "IPCA") |> 
  filter(base == 0) |> 
  group_by(date_ref = format(date, "%Y-%m")) |>
  summarise(ipca_exp_12m = last(median)) |>
  ungroup()

## selic_expectations_per_meeting
selic_expec <- get_selic_market_expectations() |>
  filter(base == 0)

## selic_expectations_dates
selic_expec_dates <- selic_expec |>
  select(date, Reuniao) |>
  mutate(ano = str_extract(Reuniao, "(?<=/)\\d{4}") |> as.integer()) |>
  arrange(ano, date) |>
  distinct(Reuniao, ano) |>
  group_by(ano) |>
  mutate(id = row_number())

## copom_meetings_dates
copom_dates <- "https://www.bcb.gov.br/api/servico/sitebcb/copom/atas?quantidade=9999" |>
  jsonlite::fromJSON() |>
  chuck("conteudo") |>
  as_tibble()

## copom_agenda
copom_agenda <- "https://www.bcb.gov.br/api/servico/sitebcb/agendas/itemmaisvelho?lista=Reuni%C3%B5es%20do%20Copom" |>
  jsonlite::fromJSON() |>
  chuck("conteudo") |>
  as_tibble()

## copom_meetings_12_months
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

## copom_meetings_dates_adjustments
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

## selic_expectations_12_months_ahead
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

## inflation_targert_data
metas_anuais <- rbcb::get_series(
  code = c(
    "meta_ipca" = 13521
  )
  ) |>
  mutate(
    ano = year(date)
  )

## monthly_dates_for_inflation_target
datas_mensais <- tibble(
  date = seq(
    from = as.Date("1999-01-01"),
    to = as.Date("2025-12-01"),
    by = "month"
  )
)

## monthly_inflation_target
metas_mensais <- datas_mensais |>
  mutate(
    ano = year(date),
    date_ref = format(date, "%Y-%m")
  ) |>
  left_join(metas_anuais, by = "ano") |>
  select(date_ref, meta_ipca)

## selic_data_h1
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

## selic_data_h2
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

## selic_data_h3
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

## selic_data_h4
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

## selic_data_h5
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

## selic_data_total
selic <- bind_rows(
  selic1,
  selic2,
  selic3,
  selic4,
  selic5
)

## ibc_br_data_and_output_gap
ibc <- rbcb::get_series(
  code = c(
    "ibc_ex_agro" = 29608,
    "ibc_br" = 24364
  )) |>
  reduce(full_join, by = "date") |>
  mutate(
    date_ref = format(date, "%Y-%m"),
    ln_ibc_br = log(ibc_br),
    ln_ibc_ex_agro = log(ibc_ex_agro),
    hiato_ex_agro = mFilter::hpfilter(ln_ibc_ex_agro, freq = 129600)$cycle*100,
    hiato = mFilter::hpfilter(log(ibc_br), freq = 129600)$cycle*100
  )

## exchange_rate_daily
usd1 <- get_series(
  code = c("usdbrl" = 1),
  start_date = "2001-01-01",
  end_date = "2010-12-31"
)
usd2 <- get_series(
  code = c("usdbrl" = 1),
  start_date = "2011-01-01",
  end_date = "2020-12-31"
)
usd3 <- get_series(
  code = c("usdbrl" = 1),
  start_date = "2021-01-01",
  end_date = "2025-08-30"
)

## exchange_rate_monthly_variation_and_gap
usdbrl <- bind_rows(usd1, usd2, usd3) |> 
  mutate(
    date_ref = format(date, "%Y-%m")
  ) |> 
  group_by(date_ref) |> 
  summarise(
    usdbrl = last(usdbrl)
  ) |> ungroup() |> 
  mutate(
    usdbrl_var = (log(usdbrl)-log(lag(usdbrl,1)))*100,
    usdbrl_var_12m = (log(usdbrl) - log(lag(usdbrl, 12)))*100,
    usdbrl_trend = mFilter::hpfilter(log(usdbrl), freq = 129600)$trend,
    usdbrl_gap = mFilter::hpfilter(log(usdbrl), freq = 129600)$cycle*100
  )

## models_data_and_cutoff
dados_reg <- metas_mensais |>
  left_join(selic, by = "date_ref") |>
  left_join(exp_inf, by = "date_ref") |>
  left_join(selic_expec, by = "date_ref") |>
  left_join(ibc, by = "date_ref") |>
  left_join(usdbrl, by = "date_ref") |>
  mutate(
    selic_expec = case_when(
      date_ref == "2006-09" ~ 12.88,
      .default = selic_expec
    )
  ) |>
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
    juros_gap_lag1_model = selic_lag1 - (rr_trend + meta_ipca),
    juros_gap_lag2_model = selic_lag2 - (rr_trend + meta_ipca),
    inf_gap = ipca_exp_12m - meta_ipca,
    covid_dummy = if_else(
      date_ref >= "2020-03" & date_ref <= "2021-12", 1, 0
    )
  )

## lag_function
lag_functions <- set_names(1:12, ~paste0("lag", .x)) |> 
  map(~partial(lag, n = .x))

## vars_to_receive_lags
vars_w_lags <- c(
  "hiato_ex_agro",
  "hiato",
  "usdbrl_var",
  "usdbrl_var_12m",
  "usdbrl_gap",
  "juros_gap",
  "inf_gap"
)

## models_data_with_lags
dados_reg_adj <- dados_reg |> 
  mutate(
    across(
      vars_w_lags,
      lag_functions,
      .names = "{.col}_{.fn}"
    )
  ) |> 
  drop_na()

## ols_model1_response_to_inflation_gap
ols_model1 <- lm(
  juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap,
  data = dados_reg_adj
)
summary(ols_model1)

coefs_ols1 <- coef(ols_model1)
theta1_ols1 <- coefs_ols1["juros_gap_lag1"]
theta2_ols1 <- coefs_ols1["juros_gap_lag2"]
gamma_ols1 <- coefs_ols1["inf_gap"]
theta3_ols1 <- gamma_ols1 / (1 - theta1_ols1 - theta2_ols1)
cat("\n--- Parâmetros Estruturais (OLS) ---\n")
cat("Theta 1 (inércia 1):", round(theta1_ols1, 3), "\n")
cat("Theta 2 (inércia 2):", round(theta2_ols1, 3), "\n")
cat("Theta 3 (resposta à inflação):", round(theta3_ols1, 3), "\n")

lmtest::bptest(ols_model1)
lmtest::dwtest(ols_model1)
lmtest::bgtest(ols_model1)
shapiro.test(residuals(ols_model1))
coeftest(ols_model1, vcov = NeweyWest(ols_model1))

## ols_model2_response_to_inflation_gap_and_output_gap
ols_model2 <- lm(
  juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap + hiato_ex_agro_lag1,
  data = dados_reg_adj
)
summary(ols_model2)

coefs_ols2 <- coef(ols_model2)
theta1_ols2 <- coefs_ols2["juros_gap_lag1"]
theta2_ols2 <- coefs_ols2["juros_gap_lag2"]
gamma_pi_ols2 <- coefs_ols2["inf_gap"]
gamma_y_ols2 <- coefs_ols2["hiato_ex_agro_lag1"]

theta3_ols2 <- gamma_pi_ols2 / (1 - theta1_ols2 - theta2_ols2)
theta4_ols2 <- gamma_y_ols2 / (1 - theta1_ols2 - theta2_ols2)

cat("\n--- Parâmetros Estruturais (OLS) ---\n")
cat("Theta 1 (inércia 1):", round(theta1_ols2, 3), "\n")
cat("Theta 2 (inércia 2):", round(theta2_ols2, 3), "\n")
cat("Theta 3 (resposta à inflação):", round(theta3_ols2, 3), "\n")
cat("Theta 4 (resposta ao hiato):", round(theta4_ols2, 3), "\n")

lmtest::bptest(ols_model2)
lmtest::dwtest(ols_model2)
lmtest::bgtest(ols_model2)
shapiro.test(residuals(ols_model2))
coeftest(ols_model2, vcov = NeweyWest(ols_model2))

## ols_model3_response_to_all_before_and_exchange_rate_gap
ols_model3 <- lm(
  juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap + hiato_ex_agro_lag1 + usdbrl_gap_lag5,
  data = dados_reg_adj
)
summary(ols_model3)

# Recuperando os parâmetros
coefs_ols3 <- coef(ols_model3)
theta1_ols3 <- coefs_ols3["juros_gap_lag1"]
theta2_ols3 <- coefs_ols3["juros_gap_lag2"]
gamma_pi_ols3 <- coefs_ols3["inf_gap"]
gamma_y_ols3 <- coefs_ols3["hiato_ex_agro_lag1"]
gamma_er_ols3 <- coefs_ols3["usdbrl_gap_lag5"]

theta3_ols3 <- gamma_pi_ols3 / (1 - theta1_ols3 - theta2_ols3)
theta4_ols3 <- gamma_y_ols3 / (1 - theta1_ols3 - theta2_ols3)
theta5_ols3 <- gamma_er_ols3 / (1 - theta1_ols3 - theta2_ols3)

cat("\n--- Parâmetros Estruturais (OLS) ---\n")
cat("Theta 1 (inércia 1):", round(theta1_ols3, 3), "\n")
cat("Theta 2 (inércia 2):", round(theta2_ols3, 3), "\n")
cat("Theta 3 (resposta à inflação):", round(theta3_ols3, 3), "\n")
cat("Theta 4 (resposta ao hiato):", round(theta4_ols3, 3), "\n")
cat("Theta 5 (resposta ao desvio do câmbio):", round(theta5_ols3, 3), "\n")

lmtest::bptest(ols_model3)
lmtest::dwtest(ols_model3)
lmtest::bgtest(ols_model3)
shapiro.test(residuals(ols_model3))
coeftest(ols_model3, vcov = NeweyWest(ols_model3))

# ## ols_model1_response_to_inflation_gap
# ols_model1 <- lm(
#   juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap ,
#   data = dados_reg_adj
# )
# summary(ols_model1)

# coefs_ols1 <- coef(ols_model1)
# theta1_ols1 <- coefs_ols1["juros_gap_lag1"]
# theta2_ols1 <- coefs_ols1["juros_gap_lag2"]
# gamma_ols1 <- coefs_ols1["inf_gap"]
# theta3_ols1 <- gamma_ols1 / (1 - theta1_ols1 - theta2_ols1)
# cat("\n--- Parâmetros Estruturais (OLS) ---\n")
# cat("Theta 1 (inércia 1):", round(theta1_ols1, 3), "\n")
# cat("Theta 2 (inércia 2):", round(theta2_ols1, 3), "\n")
# cat("Theta 3 (resposta à inflação):", round(theta3_ols1, 3), "\n")

# lmtest::bptest(ols_model1)
# lmtest::dwtest(ols_model1)
# lmtest::bgtest(ols_model1)
# shapiro.test(residuals(ols_model1))
# coeftest(ols_model1, vcov = NeweyWest(ols_model1))

# ## ols_model2_response_to_inflation_gap_and_output_gap
# ols_model2 <- lm(
#   juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap + hiato_ex_agro_lag1,
#   data = dados_reg_adj
# )
# summary(ols_model2)

# coefs_ols2 <- coef(ols_model2)
# theta1_ols2 <- coefs_ols2["juros_gap_lag1"]
# theta2_ols2 <- coefs_ols2["juros_gap_lag2"]
# gamma_pi_ols2 <- coefs_ols2["inf_gap"]
# gamma_y_ols2 <- coefs_ols2["hiato_ex_agro_lag1"]

# theta3_ols2 <- gamma_pi_ols2 / (1 - theta1_ols2 - theta2_ols2)
# theta4_ols2 <- gamma_y_ols2 / (1 - theta1_ols2 - theta2_ols2)

# cat("\n--- Parâmetros Estruturais (OLS) ---\n")
# cat("Theta 1 (inércia 1):", round(theta1_ols2, 3), "\n")
# cat("Theta 2 (inércia 2):", round(theta2_ols2, 3), "\n")
# cat("Theta 3 (resposta à inflação):", round(theta3_ols2, 3), "\n")
# cat("Theta 4 (resposta ao hiato):", round(theta4_ols2, 3), "\n")

# lmtest::bptest(ols_model2)
# lmtest::dwtest(ols_model2)
# lmtest::bgtest(ols_model2)
# shapiro.test(residuals(ols_model2))
# coeftest(ols_model2, vcov = NeweyWest(ols_model2))

# ## ols_model3_response_to_all_before_and_exchange_rate_gap
# ols_model3 <- lm(
#   juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap + hiato_ex_agro_lag1 + usdbrl_gap_lag5,
#   data = dados_reg_adj
# )
# summary(ols_model3)

# # Recuperando os parâmetros
# coefs_ols3 <- coef(ols_model3)
# theta1_ols3 <- coefs_ols3["juros_gap_lag1"]
# theta2_ols3 <- coefs_ols3["juros_gap_lag2"]
# gamma_pi_ols3 <- coefs_ols3["inf_gap"]
# gamma_y_ols3 <- coefs_ols3["hiato_ex_agro_lag1"]
# gamma_er_ols3 <- coefs_ols3["usdbrl_gap_lag5"]

# theta3_ols3 <- gamma_pi_ols3 / (1 - theta1_ols3 - theta2_ols3)
# theta4_ols3 <- gamma_y_ols3 / (1 - theta1_ols3 - theta2_ols3)
# theta5_ols3 <- gamma_er_ols3 / (1 - theta1_ols3 - theta2_ols3)

# cat("\n--- Parâmetros Estruturais (OLS) ---\n")
# cat("Theta 1 (inércia 1):", round(theta1_ols3, 3), "\n")
# cat("Theta 2 (inércia 2):", round(theta2_ols3, 3), "\n")
# cat("Theta 3 (resposta à inflação):", round(theta3_ols3, 3), "\n")
# cat("Theta 4 (resposta ao hiato):", round(theta4_ols3, 3), "\n")
# cat("Theta 5 (resposta ao desvio do câmbio):", round(theta5_ols3, 3), "\n")

# lmtest::bptest(ols_model3)
# lmtest::dwtest(ols_model3)
# lmtest::bgtest(ols_model3)
# shapiro.test(residuals(ols_model3))
# coeftest(ols_model3, vcov = NeweyWest(ols_model3))

## qr_model1_response_to_inflation_gap
qr_model1 <- rq(
  juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap,
  data = dados_reg_adj,
  tau = c(.25,.5,.75)
)
summary(qr_model1)
summary(qr_model1, se = "boot", R = 2000, bsmethod = "xy")

coefs_qr1 <- coef(qr_model1)
theta1_qr1_25 <- coefs_qr1[2,1]
theta1_qr1_50 <- coefs_qr1[2,2]
theta1_qr1_75 <- coefs_qr1[2,3]
theta2_qr1_25 <- coefs_qr1[3,1]
theta2_qr1_50 <- coefs_qr1[3,2]
theta2_qr1_75 <- coefs_qr1[3,3]
gamma_qr1_25 <- coefs_qr1[4,1]
gamma_qr1_50 <- coefs_qr1[4,2]
gamma_qr1_75 <- coefs_qr1[4,3]
theta3_qr1_25 <- gamma_qr1_25 / (1 - theta1_qr1_25 - theta2_qr1_25)
theta3_qr1_50 <- gamma_qr1_50 / (1 - theta1_qr1_50 - theta2_qr1_50)
theta3_qr1_75 <- gamma_qr1_75 / (1 - theta1_qr1_75 - theta2_qr1_75)


cat("\n--- Parâmetros Estruturais (Quantile Regression) ---\n")
cat("Theta 1 (inércia 1) P25:", round(theta1_qr1_25, 3), "\n")
cat("Theta 1 (inércia 1) P50:", round(theta1_qr1_50, 3), "\n")
cat("Theta 1 (inércia 1) P75:", round(theta1_qr1_75, 3), "\n")
cat("Theta 2 (inércia 2) P25:", round(theta2_qr1_25, 3), "\n")
cat("Theta 2 (inércia 2) P50:", round(theta2_qr1_50, 3), "\n")
cat("Theta 2 (inércia 2) P75:", round(theta2_qr1_75, 3), "\n")
cat("Theta 3 (resposta à inflação) P25:", round(theta3_qr1_25, 3), "\n")
cat("Theta 3 (resposta à inflação) P50:", round(theta3_qr1_50, 3), "\n")
cat("Theta 3 (resposta à inflação) P50:", round(theta3_qr1_75, 3), "\n")

## qr_model2_response_to_inflation_gap_and_output_gap
qr_model2 <- rq(
  juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap + hiato_ex_agro_lag1,
  data = dados_reg_adj,
  tau = c(.25,.50,.75)
)
summary(qr_model2)
summary(qr_model2, se = "boot", R = 2000, bsmethod = "xy")

coefs_qr2 <- coef(qr_model2)

theta1_qr2_25 <- coefs_qr2[2,1]
theta1_qr2_50 <- coefs_qr2[2,2]
theta1_qr2_75 <- coefs_qr2[2,3]

theta2_qr2_25 <- coefs_qr2[3,1]
theta2_qr2_50 <- coefs_qr2[3,2]
theta2_qr2_75 <- coefs_qr2[3,3]

gamma_pi_qr2_25 <- coefs_qr2[4,1]
gamma_pi_qr2_50 <- coefs_qr2[4,2]
gamma_pi_qr2_75 <- coefs_qr2[4,3]

gamma_y_qr2_25 <- coefs_qr2[5,1]
gamma_y_qr2_50 <- coefs_qr2[5,2]
gamma_y_qr2_75 <- coefs_qr2[5,3]

theta3_qr2_25 <- gamma_pi_qr2_25 / (1 - theta1_qr2_25 - theta2_qr2_25)
theta3_qr2_50 <- gamma_pi_qr2_50 / (1 - theta1_qr2_50 - theta2_qr2_50)
theta3_qr2_75 <- gamma_pi_qr2_75 / (1 - theta1_qr2_75 - theta2_qr2_75)

theta4_qr2_25 <- gamma_y_qr2_25 / (1 - theta1_qr2_25 - theta2_qr2_25)
theta4_qr2_50 <- gamma_y_qr2_50 / (1 - theta1_qr2_50 - theta2_qr2_50)
theta4_qr2_75 <- gamma_y_qr2_75 / (1 - theta1_qr2_75 - theta2_qr2_75)

cat("\n--- Parâmetros Estruturais (qr) ---\n")
cat("Theta 1 (inércia 1) P25:", round(theta1_qr2_25, 3), "\n")
cat("Theta 1 (inércia 1) P50:", round(theta1_qr2_50, 3), "\n")
cat("Theta 1 (inércia 1) P75:", round(theta1_qr2_75, 3), "\n")
cat("Theta 2 (inércia 2) P25:", round(theta2_qr2_25, 3), "\n")
cat("Theta 2 (inércia 2) P50:", round(theta2_qr2_50, 3), "\n")
cat("Theta 2 (inércia 2) P75:", round(theta2_qr2_75, 3), "\n")
cat("Theta 3 (resposta à inflação) P25:", round(theta3_qr2_25, 3), "\n")
cat("Theta 3 (resposta à inflação) P50:", round(theta3_qr2_50, 3), "\n")
cat("Theta 3 (resposta à inflação) P75:", round(theta3_qr2_75, 3), "\n")
cat("Theta 4 (resposta ao hiato) P25:", round(theta4_qr2_25, 3), "\n")
cat("Theta 4 (resposta ao hiato) P50:", round(theta4_qr2_50, 3), "\n")
cat("Theta 4 (resposta ao hiato) P75:", round(theta4_qr2_75, 3), "\n")

## qr_model3_response_to_all_before_and_exchange_rate_gap
qr_model3 <- rq(
  juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap + hiato_ex_agro_lag1 + usdbrl_gap_lag5,
  data = dados_reg_adj,
  tau = c(.25, .50, .75)
)
summary(qr_model3)
summary(qr_model3, se = "boot", R = 2000, bsmethod = "xy")

coefs_qr3 <- coef(qr_model3)

theta1_qr3_25 <- coefs_qr3[2,1]
theta2_qr3_25 <- coefs_qr3[3,1]
gamma_pi_qr3_25 <- coefs_qr3[4,1]
gamma_y_qr3_25 <- coefs_qr3[5,1]
gamma_er_qr3_25 <- coefs_qr3[6,1]

theta1_qr3_50 <- coefs_qr3[2,2]
theta2_qr3_50 <- coefs_qr3[3,2]
gamma_pi_qr3_50 <- coefs_qr3[4,2]
gamma_y_qr3_50 <- coefs_qr3[5,2]
gamma_er_qr3_50 <- coefs_qr3[6,2]

theta1_qr3_75 <- coefs_qr3[2,3]
theta2_qr3_75 <- coefs_qr3[3,3]
gamma_pi_qr3_75 <- coefs_qr3[4,3]
gamma_y_qr3_75 <- coefs_qr3[5,3]
gamma_er_qr3_75 <- coefs_qr3[6,3]

theta3_qr3_25 <- gamma_pi_qr3_25 / (1 - theta1_qr3_25 - theta2_qr3_25)
theta4_qr3_25 <- gamma_y_qr3_25 / (1 - theta1_qr3_25 - theta2_qr3_25)
theta5_qr3_25 <- gamma_er_qr3_25 / (1 - theta1_qr3_25 - theta2_qr3_25)
theta3_qr3_50 <- gamma_pi_qr3_50 / (1 - theta1_qr3_50 - theta2_qr3_50)
theta4_qr3_50 <- gamma_y_qr3_50 / (1 - theta1_qr3_50 - theta2_qr3_50)
theta5_qr3_50 <- gamma_er_qr3_50 / (1 - theta1_qr3_50 - theta2_qr3_50)
theta3_qr3_75 <- gamma_pi_qr3_75 / (1 - theta1_qr3_75 - theta2_qr3_75)
theta4_qr3_75 <- gamma_y_qr3_75 / (1 - theta1_qr3_75 - theta2_qr3_75)
theta5_qr3_75 <- gamma_er_qr3_75 / (1 - theta1_qr3_75 - theta2_qr3_75)

cat("\n--- Parâmetros Estruturais (QR - Modelo 3) ---\n")
cat("Theta 1 (inércia 1) P25:", round(theta1_qr3_25, 3), "\n")
cat("Theta 1 (inércia 1) P50:", round(theta1_qr3_50, 3), "\n")
cat("Theta 1 (inércia 1) P75:", round(theta1_qr3_75, 3), "\n")
cat("Theta 2 (inércia 2) P25:", round(theta2_qr3_25, 3), "\n")
cat("Theta 2 (inércia 2) P50:", round(theta2_qr3_50, 3), "\n")
cat("Theta 2 (inércia 2) P75:", round(theta2_qr3_75, 3), "\n")
cat("Theta 3 (resposta à inflação) P25:", round(theta3_qr3_25, 3), "\n")
cat("Theta 3 (resposta à inflação) P50:", round(theta3_qr3_50, 3), "\n")
cat("Theta 3 (resposta à inflação) P75:", round(theta3_qr3_75, 3), "\n")
cat("Theta 4 (resposta ao hiato) P25:", round(theta4_qr3_25, 3), "\n")
cat("Theta 4 (resposta ao hiato) P50:", round(theta4_qr3_50, 3), "\n")
cat("Theta 4 (resposta ao hiato) P75:", round(theta4_qr3_75, 3), "\n")
cat("Theta 5 (resposta ao câmbio) P25:", round(theta5_qr3_25, 3), "\n")
cat("Theta 5 (resposta ao câmbio) P50:", round(theta5_qr3_50, 3), "\n")
cat("Theta 5 (resposta ao câmbio) P75:", round(theta5_qr3_75, 3), "\n")



## ==============================================================================
## GMM MODEL 1: Response to Inflation Gap
## ==============================================================================

# Define instruments: lags of endogenous variables + exogenous variables
# Instruments for inf_gap: lags 2-4 of inflation, lags 3-4 of juros_gap
# Keep juros_gap_lag1 and juros_gap_lag2 as predetermined (weakly exogenous)

gmm_model1 <- gmm(
  juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap,
  x = ~ juros_gap_lag1 + juros_gap_lag2 + juros_gap_lag3 + juros_gap_lag4 + 
       inf_gap_lag2 + inf_gap_lag3 + inf_gap_lag4,
  data = dados_reg_adj,
  vcov = "HAC",
  kernel = "Bartlett"
)

summary(gmm_model1)

# Extract coefficients
coefs_gmm1 <- coef(gmm_model1)
theta1_gmm1 <- coefs_gmm1["juros_gap_lag1"]
theta2_gmm1 <- coefs_gmm1["juros_gap_lag2"]
gamma_gmm1 <- coefs_gmm1["inf_gap"]

# Structural parameters
theta3_gmm1 <- gamma_gmm1 / (1 - theta1_gmm1 - theta2_gmm1)

cat("\n--- Parâmetros Estruturais (GMM Model 1) ---\n")
cat("Theta 1 (inércia 1):", round(theta1_gmm1, 3), "\n")
cat("Theta 2 (inércia 2):", round(theta2_gmm1, 3), "\n")
cat("Theta 3 (resposta à inflação):", round(theta3_gmm1, 3), "\n")

# Test of overidentifying restrictions (J-test / Hansen test)
cat("\n--- Teste J de Sobreidentificação ---\n")
specTest(gmm_model1)

# Compare with OLS
cat("\n--- Comparação OLS vs GMM (Modelo 1) ---\n")
cat("OLS - Theta 3:", round(theta3_ols1, 3), "\n")
cat("GMM - Theta 3:", round(theta3_gmm1, 3), "\n")
cat("Diferença (viés OLS):", round(theta3_ols1 - theta3_gmm1, 3), "\n")

## ==============================================================================
## GMM MODEL 2: Response to Inflation Gap and Output Gap
## ==============================================================================

gmm_model2 <- gmm(
  juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap + hiato_ex_agro_lag1,
  x = ~ juros_gap_lag1 + juros_gap_lag2 + juros_gap_lag3 + juros_gap_lag4 + 
       inf_gap_lag2 + inf_gap_lag3 + inf_gap_lag4 + 
       hiato_ex_agro_lag2 + hiato_ex_agro_lag3,
  data = dados_reg_adj,
  vcov = "HAC",
  kernel = "Bartlett"
)

summary(gmm_model2)

# Extract coefficients
coefs_gmm2 <- coef(gmm_model2)
theta1_gmm2 <- coefs_gmm2["juros_gap_lag1"]
theta2_gmm2 <- coefs_gmm2["juros_gap_lag2"]
gamma_pi_gmm2 <- coefs_gmm2["inf_gap"]
gamma_y_gmm2 <- coefs_gmm2["hiato_ex_agro_lag1"]

# Structural parameters
theta3_gmm2 <- gamma_pi_gmm2 / (1 - theta1_gmm2 - theta2_gmm2)
theta4_gmm2 <- gamma_y_gmm2 / (1 - theta1_gmm2 - theta2_gmm2)

cat("\n--- Parâmetros Estruturais (GMM Model 2) ---\n")
cat("Theta 1 (inércia 1):", round(theta1_gmm2, 3), "\n")
cat("Theta 2 (inércia 2):", round(theta2_gmm2, 3), "\n")
cat("Theta 3 (resposta à inflação):", round(theta3_gmm2, 3), "\n")
cat("Theta 4 (resposta ao hiato):", round(theta4_gmm2, 3), "\n")

# Test of overidentifying restrictions
cat("\n--- Teste J de Sobreidentificação ---\n")
specTest(gmm_model2)

# Compare with OLS
cat("\n--- Comparação OLS vs GMM (Modelo 2) ---\n")
cat("OLS - Theta 3:", round(theta3_ols2, 3), " | GMM:", round(theta3_gmm2, 3), 
    " | Diferença:", round(theta3_ols2 - theta3_gmm2, 3), "\n")
cat("OLS - Theta 4:", round(theta4_ols2, 3), " | GMM:", round(theta4_gmm2, 3), 
    " | Diferença:", round(theta4_ols2 - theta4_gmm2, 3), "\n")

## ==============================================================================
## GMM MODEL 3: Response to Inflation, Output Gap, and Exchange Rate
## ==============================================================================

gmm_model3 <- gmm(
  juros_gap ~ juros_gap_lag1 + juros_gap_lag2 + inf_gap + hiato_ex_agro_lag1 + usdbrl_gap_lag5,
  x = ~ juros_gap_lag1 + juros_gap_lag2 + juros_gap_lag3 + juros_gap_lag4 + 
       inf_gap_lag2 + inf_gap_lag3 + inf_gap_lag4 + 
       hiato_ex_agro_lag2 + hiato_ex_agro_lag3 + 
       usdbrl_gap_lag6 + usdbrl_gap_lag7 + usdbrl_gap_lag8,
  data = dados_reg_adj,
  vcov = "HAC",
  kernel = "Bartlett"
)

summary(gmm_model3)

# Extract coefficients
coefs_gmm3 <- coef(gmm_model3)
theta1_gmm3 <- coefs_gmm3["juros_gap_lag1"]
theta2_gmm3 <- coefs_gmm3["juros_gap_lag2"]
gamma_pi_gmm3 <- coefs_gmm3["inf_gap"]
gamma_y_gmm3 <- coefs_gmm3["hiato_ex_agro_lag1"]
gamma_er_gmm3 <- coefs_gmm3["usdbrl_gap_lag5"]

# Structural parameters
theta3_gmm3 <- gamma_pi_gmm3 / (1 - theta1_gmm3 - theta2_gmm3)
theta4_gmm3 <- gamma_y_gmm3 / (1 - theta1_gmm3 - theta2_gmm3)
theta5_gmm3 <- gamma_er_gmm3 / (1 - theta1_gmm3 - theta2_gmm3)

cat("\n--- Parâmetros Estruturais (GMM Model 3) ---\n")
cat("Theta 1 (inércia 1):", round(theta1_gmm3, 3), "\n")
cat("Theta 2 (inércia 2):", round(theta2_gmm3, 3), "\n")
cat("Theta 3 (resposta à inflação):", round(theta3_gmm3, 3), "\n")
cat("Theta 4 (resposta ao hiato):", round(theta4_gmm3, 3), "\n")
cat("Theta 5 (resposta ao câmbio):", round(theta5_gmm3, 3), "\n")

# Test of overidentifying restrictions
cat("\n--- Teste J de Sobreidentificação ---\n")
specTest(gmm_model3)

# Compare with OLS
cat("\n--- Comparação OLS vs GMM (Modelo 3) ---\n")
cat("OLS - Theta 3:", round(theta3_ols3, 3), " | GMM:", round(theta3_gmm3, 3), 
    " | Diferença:", round(theta3_ols3 - theta3_gmm3, 3), "\n")
cat("OLS - Theta 4:", round(theta4_ols3, 3), " | GMM:", round(theta4_gmm3, 3), 
    " | Diferença:", round(theta4_ols3 - theta4_gmm3, 3), "\n")
cat("OLS - Theta 5:", round(theta5_ols3, 3), " | GMM:", round(theta5_gmm3, 3), 
    " | Diferença:", round(theta5_ols3 - theta5_gmm3, 3), "\n")

## ==============================================================================
## INSTRUMENT STRENGTH TESTS (First Stage F-statistics approximation)
## ==============================================================================

# For GMM Model 3 - Test instrument strength manually
# First stage for inf_gap
first_stage_inf <- lm(
  inf_gap ~ juros_gap_lag1 + juros_gap_lag2 + juros_gap_lag3 + juros_gap_lag4 + 
           inf_gap_lag2 + inf_gap_lag3 + inf_gap_lag4 + 
           hiato_ex_agro_lag2 + hiato_ex_agro_lag3 + 
           usdbrl_gap_lag6 + usdbrl_gap_lag7 + usdbrl_gap_lag8,
  data = dados_reg_adj
)

# F-test for excluded instruments
excluded_instruments_inf <- c("inf_gap_lag2", "inf_gap_lag3", "inf_gap_lag4",
                              "juros_gap_lag3", "juros_gap_lag4")
waldtest(first_stage_inf, test = "F", 
         vcov = vcovHAC(first_stage_inf))

cat("\n--- Teste de Força dos Instrumentos (Primeira Etapa: inf_gap) ---\n")
cat("F-statistic:", round(summary(first_stage_inf)$fstatistic[1], 2), "\n")
cat("Regra prática: F > 10 indica instrumentos fortes\n")

# First stage for hiato_ex_agro_lag1
first_stage_hiato <- lm(
  hiato_ex_agro_lag1 ~ juros_gap_lag1 + juros_gap_lag2 + juros_gap_lag3 + juros_gap_lag4 + 
                       inf_gap_lag2 + inf_gap_lag3 + inf_gap_lag4 + 
                       hiato_ex_agro_lag2 + hiato_ex_agro_lag3 + 
                       usdbrl_gap_lag6 + usdbrl_gap_lag7 + usdbrl_gap_lag8,
  data = dados_reg_adj
)

cat("\n--- Teste de Força dos Instrumentos (Primeira Etapa: hiato) ---\n")
cat("F-statistic:", round(summary(first_stage_hiato)$fstatistic[1], 2), "\n")

## ==============================================================================
## SUMMARY TABLE: OLS vs GMM
## ==============================================================================

cat("\n")
cat("================================================================================\n")
cat("                    RESUMO COMPARATIVO: OLS vs GMM                             \n")
cat("================================================================================\n")
cat("\n")
cat("MODELO 1 (Inflação apenas)\n")
cat("----------------------------\n")
cat(sprintf("%-30s %8s %8s %10s\n", "Parâmetro", "OLS", "GMM", "Viés (%)"))
cat(sprintf("%-30s %8.3f %8.3f %10.1f%%\n", 
    "Theta 3 (resp. inflação)", theta3_ols1, theta3_gmm1, 
    100*(theta3_ols1/theta3_gmm1 - 1)))
cat("\n")

cat("MODELO 2 (Inflação + Hiato)\n")
cat("----------------------------\n")
cat(sprintf("%-30s %8s %8s %10s\n", "Parâmetro", "OLS", "GMM", "Viés (%)"))
cat(sprintf("%-30s %8.3f %8.3f %10.1f%%\n", 
    "Theta 3 (resp. inflação)", theta3_ols2, theta3_gmm2, 
    100*(theta3_ols2/theta3_gmm2 - 1)))
cat(sprintf("%-30s %8.3f %8.3f %10.1f%%\n", 
    "Theta 4 (resp. hiato)", theta4_ols2, theta4_gmm2, 
    100*(theta4_ols2/theta4_gmm2 - 1)))
cat("\n")

cat("MODELO 3 (Inflação + Hiato + Câmbio)\n")
cat("--------------------------------------\n")
cat(sprintf("%-30s %8s %8s %10s\n", "Parâmetro", "OLS", "GMM", "Viés (%)"))
cat(sprintf("%-30s %8.3f %8.3f %10.1f%%\n", 
    "Theta 3 (resp. inflação)", theta3_ols3, theta3_gmm3, 
    100*(theta3_ols3/theta3_gmm3 - 1)))
cat(sprintf("%-30s %8.3f %8.3f %10.1f%%\n", 
    "Theta 4 (resp. hiato)", theta4_ols3, theta4_gmm3, 
    100*(theta4_ols3/theta4_gmm3 - 1)))
cat(sprintf("%-30s %8.3f %8.3f %10.1f%%\n", 
    "Theta 5 (resp. câmbio)", theta5_ols3, theta5_gmm3, 
    100*(theta5_ols3/theta5_gmm3 - 1)))
cat("\n")
cat("================================================================================\n")
cat("Nota: Viés (%) = 100 × (OLS/GMM - 1)\n")
cat("      Valores positivos indicam que OLS superestima o parâmetro\n")
cat("================================================================================\n")

## ==============================================================================
## NOTES ON IMPLEMENTATION
## ==============================================================================
# 
# 1. INSTRUMENT CHOICE:
#    - inf_gap: instrumented with lags 2-4 (contemporary value is endogenous)
#    - hiato_ex_agro_lag1: instrumented with lags 2-3 (lag 1 may still be endogenous)
#    - usdbrl_gap_lag5: instrumented with lags 6-8 (lag 5 is already predetermined)
#    - juros_gap_lag1, lag2: treated as predetermined (weakly exogenous)
#    - juros_gap_lag3, lag4: used as additional instruments
#
# 2. HAC STANDARD ERRORS:
#    - Bartlett kernel with automatic bandwidth selection
#    - Robust to heteroskedasticity and autocorrelation
#
# 3. J-TEST INTERPRETATION:
#    - H0: overidentifying restrictions are valid (instruments are exogenous)
#    - Fail to reject H0 → instruments pass validity test
#    - Reject H0 → some instruments may be invalid
#
# 4. EXPECTED RESULTS:
#    - GMM should yield LOWER estimates for theta3 (inflation response)
#    - OLS upward bias is due to simultaneity: high inflation → high rates
#    - GMM corrects for this using lagged instruments
#