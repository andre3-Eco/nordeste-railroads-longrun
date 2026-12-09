# ==============================================================================
# SECOND-STAGE IV (2SLS): ROBUSTEZ - DISTÂNCIA CONTÍNUA (Multidimensional)
# Outcomes: PIB Setorial, IDHM, Urbanização (2010/2022)
# ==============================================================================

library(tidyverse)
library(fixest)

if (!exists("data.wd")) data.wd <- getwd()
setwd(data.wd)

# 1. CARREGAR BASES
base <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
base_dist <- readRDS("01-dados/processados/base_distancia_continua.rds")

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
base <- base |> filter(state_abbr %in% ne_states) |> left_join(base_dist, by = "code_amc")

painel_pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)
pontas_por_ano <- painel_pontas |> select(code_amc, ano_corte) |> distinct()

fixed_controls <- paste("bio_1", "bio_12", "bio_15", "dist_rio_km", "densidade_hidro_km_km2", "pct_solo_latossolos", "pct_solo_neossolos", sep = " + ")

# Outcomes multidimensionais (usando os mesmos nomes da base integrada do autor)
outcomes_multi <- c("log(pibag_2010)", "log(pibi_2010)", "log(pibse_2010)", 
                    "adh_idhm_2010", "adh_idhm_r_2010", "tx_urbanizacao_2022")

# Selecionar apenas alguns anos-chave para avaliar a persistência multidimensional (ex: 1858, 1920, 1950)
years <- c(1858, 1920, 1950)
cols <- colnames(base)

rodar_2sls <- function(df, endo_var, inst_var, outcome_var, ano) {
  outcome_col <- gsub("log\\(|\\)", "", outcome_var)
  if (!(outcome_col %in% names(df))) return(NULL)
  
  df$endo_log <- log(df[[endo_var]] + 0.01)
  df$inst_log <- log(df[[inst_var]] + 0.01)
  
  form_str <- sprintf("%s ~ %s | state_abbr | endo_log ~ inst_log", outcome_var, fixed_controls)
  
  tryCatch({
    mod <- feols(as.formula(form_str), data = df, se = "hetero")
    ct <- summary(mod)$coeftable
    nome_coef <- "fit_endo_log"
    if (!(nome_coef %in% rownames(ct))) nome_coef <- "endo_log"
    if (!(nome_coef %in% rownames(ct))) return(NULL)
    
    tibble(
      ano = ano, outcome_var = outcome_var,
      coeficiente = ct[nome_coef, 1], erro_padrao = ct[nome_coef, 2], p_valor = ct[nome_coef, 4]
    )
  }, error = function(e) { NULL })
}

resultados <- list()

for (ano in years) {
  endo_var <- paste0("distancia_ferrovia_real_", ano)
  inst_var <- paste0("distancia_ferrovia_sintetica_", ano)
  
  if (!all(c(endo_var, inst_var) %in% cols)) next
  
  codes_pontas_ano <- pontas_por_ano |> filter(ano_corte == ano) |> pull(code_amc) |> unique()
  df <- base |> filter(!(code_amc %in% codes_pontas_ano), is.finite(.data[[endo_var]]), is.finite(.data[[inst_var]]), !is.na(state_abbr))
  
  for (oc_var in outcomes_multi) {
    res <- rodar_2sls(df, endo_var, inst_var, oc_var, ano)
    if (!is.null(res)) resultados[[paste0(ano, "_", oc_var)]] <- res
  }
}

resultados_df <- bind_rows(resultados)
write_csv(resultados_df, "03-resultados/csv/second_stage_distancia_multidimensional.csv")
cat("✓ Regressões multidimensionais com distância contínua salvas.\n")
