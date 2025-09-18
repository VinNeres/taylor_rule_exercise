library(tidyverse)
library(lubridate)
library(tsibble)
library(rbcb)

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
  ~ano, ~meta_pct,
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
    data_ref = format(data, "%Y-%m")) |> 
  left_join(metas_anuais, by = "ano") |> 
  select(data_ref, meta_ipca=meta)


