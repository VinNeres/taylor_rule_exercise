# Pacote para criar tabelas bem formatadas (opcional, mas recomendado)
# install.packages("knitr")
library(knitr)
library(dplyr)

# ==============================================================================
# TABELA 1: Resumo dos Modelos de Efeito Médio (OLS e GMM)
# ==============================================================================

# Coletando os parâmetros estruturais de cada modelo OLS e GMM
# (Estes objetos já devem existir no seu ambiente após rodar seu script)
summary_table_mean <- data.frame(
  Parametro = c(
    "Resp. Inflação (θ3)",
    "Resp. Hiato (θ4)",
    "Resp. Câmbio (θ5)",
    "Inércia Total (θ1+θ2)"
  ),

  # Modelo 1
  OLS_M1 = c(theta3_ols1, NA, NA, theta1_ols1 + theta2_ols1),
  GMM_M1 = c(theta3_gmm1, NA, NA, theta1_gmm1 + theta2_gmm1),

  # Modelo 2
  OLS_M2 = c(theta3_ols2, theta4_ols2, NA, theta1_ols2 + theta2_ols2),
  GMM_M2 = c(theta3_gmm2, theta4_gmm2, NA, theta1_gmm2 + theta2_gmm2),

  # Modelo 3
  OLS_M3 = c(theta3_ols3, theta4_ols3, theta5_ols3, theta1_ols3 + theta2_ols3),
  GMM_M3 = c(theta3_gmm3, theta4_gmm3, theta5_gmm3, theta1_gmm3 + theta2_gmm3)
)

# Arredondando os valores para 3 casas decimais
summary_table_mean <- summary_table_mean %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

cat(
  "\n\n--- Tabela 1: Resumo dos Parâmetros Estruturais - Modelos de Efeito Médio ---\n"
)
print(summary_table_mean)

# Opcional: Imprimir em formato markdown para fácil inclusão no README
cat("\n\n--- Tabela 1 em Formato Markdown ---\n")
kable(
  summary_table_mean,
  format = "pipe",
  caption = "Tabela 1: Parâmetros Estruturais - Efeito Médio (OLS vs. GMM)"
)


# Pacotes necessários
library(knitr)
library(dplyr)
library(tidyr)
library(tibble)

# ==============================================================================
# TABELA 2: Resumo dos Modelos Quantílicos (QR e QGMM)
# ==============================================================================

# --- Parte 1: Coletar os parâmetros da Regressão Quantílica (QR) ---
qr_results <- tibble::tribble(
  ~Parametro , ~Quantil , ~QR_M1        , ~QR_M2        , ~QR_M3        ,
  "theta3"   , "P25"    , theta3_qr1_25 , theta3_qr2_25 , theta3_qr3_25 ,
  "theta3"   , "P50"    , theta3_qr1_50 , theta3_qr2_50 , theta3_qr3_50 ,
  "theta3"   , "P75"    , theta3_qr1_75 , theta3_qr2_75 , theta3_qr3_75 ,
  "theta4"   , "P25"    , NA            , theta4_qr2_25 , theta4_qr3_25 ,
  "theta4"   , "P50"    , NA            , theta4_qr2_50 , theta4_qr3_50 ,
  "theta4"   , "P75"    , NA            , theta4_qr2_75 , theta4_qr3_75 ,
  "theta5"   , "P25"    , NA            , NA            , theta5_qr3_25 ,
  "theta5"   , "P50"    , NA            , NA            , theta5_qr3_50 ,
  "theta5"   , "P75"    , NA            , NA            , theta5_qr3_75
)

# --- Parte 2: Coletar e Reformatar os parâmetros do GMM Quantílico (QGMM) ---
# (Assumindo que o objeto 'all_qgmm_results' foi criado pelo seu loop)

# Transforma a lista de matrizes em um único dataframe longo
qgmm_long_df <- purrr::map_dfr(
  all_qgmm_results,
  ~ as_tibble(.x, rownames = "Quantil"),
  .id = "Modelo"
) %>%
  # Seleciona apenas os parâmetros de resposta, ignorando inércia
  dplyr::select(
    Modelo,
    Quantil,
    starts_with("theta3"),
    starts_with("theta4"),
    starts_with("theta5")
  ) %>%
  # Empilha os parâmetros em um formato longo
  pivot_longer(
    cols = -c(Modelo, Quantil),
    names_to = "Parametro",
    values_to = "Valor",
    values_drop_na = TRUE
  )

# Transforma o dataframe longo em um formato largo, pronto para juntar
qgmm_wide_df <- qgmm_long_df %>%
  mutate(Modelo = paste0("QGMM_", sub("Modelo ", "M", Modelo))) %>%
  pivot_wider(
    names_from = Modelo,
    values_from = Valor
  )

# --- Parte 3: Juntar e Finalizar a Tabela ---

# Define os nomes amigáveis para os parâmetros
param_names <- c(
  "theta3" = "Resp. Inflação (θ3)",
  "theta4" = "Resp. Hiato (θ4)",
  "theta5" = "Resp. Câmbio (θ5)"
)

# Junta os resultados de QR e QGMM
summary_table_quantile <- qr_results %>%
  full_join(qgmm_wide_df, by = c("Parametro", "Quantil")) %>%
  # Substitui os nomes técnicos pelos nomes amigáveis
  mutate(Parametro = recode(Parametro, !!!param_names)) %>%
  # Garante a ordem correta dos parâmetros
  arrange(factor(Parametro, levels = unname(param_names))) %>%
  # Reordena as colunas para a apresentação final
  dplyr::select(
    Parametro,
    Quantil,
    QR_M1,
    QGMM_M1,
    QR_M2,
    QGMM_M2,
    QR_M3,
    QGMM_M3
  ) %>%
  # Arredonda os valores numéricos
  mutate(across(where(is.numeric), ~ round(.x, 3)))


# --- Apresentação Final ---

cat(
  "\n\n--- Tabela 2: Resumo dos Parâmetros Estruturais - Modelos Quantílicos ---\n"
)
print(summary_table_quantile)

cat("\n\n--- Tabela 2 em Formato Markdown ---\n")
kable(
  summary_table_quantile,
  format = "pipe",
  caption = "Tabela 2: Parâmetros Estruturais - Efeito Quantílico (QR vs. QGMM)"
)
