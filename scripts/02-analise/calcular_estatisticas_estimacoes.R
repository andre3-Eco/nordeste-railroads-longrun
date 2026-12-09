# ==============================================================================
# SCRIPT: calcular_estatisticas_estimacoes.R
# Objetivo: Calcular estatísticas descritivas rigorosas para as variáveis 
#           efetivamente utilizadas nas estimações econométricas (2SLS/OLS).
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
})

clean_sf_df <- function(d) {
  if (inherits(d, "sf")) d <- sf::st_drop_geometry(d)
  d <- as.data.frame(d)
  d <- d[, !sapply(d, function(col) inherits(col, "sfc")), drop = FALSE]
  as_tibble(d)
}

# 1. Carregamento dos dados
if (file.exists("01-dados/processados/base_completa_integrada_buffer_com_pib_recente.csv")) {
  base <- read_csv("01-dados/processados/base_completa_integrada_buffer_com_pib_recente.csv", show_col_types = FALSE)
} else {
  base <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
}
base <- clean_sf_df(base)

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
base <- base |> filter(state_abbr %in% ne_states)

# Integrar base de distância contínua
if (file.exists("01-dados/processados/base_distancia_continua.rds")) {
  base_dist <- readRDS("01-dados/processados/base_distancia_continua.rds") |> clean_sf_df()
  cols_dist <- setdiff(intersect(names(base), names(base_dist)), "code_amc")
  if (length(cols_dist) > 0) base <- base |> select(-all_of(cols_dist))
  base <- base |> left_join(base_dist, by = "code_amc")
}

# Integrar outcomes interpolados
if (file.exists("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")) {
  outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds") |> clean_sf_df()
  cols_interp <- setdiff(intersect(names(base), names(outcomes_interp)), "code_amc")
  if (length(cols_interp) > 0) base <- base |> select(-all_of(cols_interp))
  base <- base |> left_join(outcomes_interp, by = "code_amc")
}

# Integrar variáveis de mecanismo de 1920
if (file.exists("01-dados/processados/outcomes/interpolados/dados_1920_amc_interpolado.rds")) {
  outcomes_1920 <- readRDS("01-dados/processados/outcomes/interpolados/dados_1920_amc_interpolado.rds") |> clean_sf_df()
  outcomes_1920 <- outcomes_1920 |>
    mutate(
      pct_commaquinas = ifelse(numeroestabelecimento > 0, commaquinas / numeroestabelecimento, NA_real_),
      pct_cominstruagra = ifelse(numeroestabelecimento > 0, cominstruagra / numeroestabelecimento, NA_real_),
      pct_alfabetizacao_15a = ifelse(popu > 0, sabem_15a / popu, NA_real_),
      ln_commaquinas = log(commaquinas + 1),
      ln_fabeofi = log(fabeofi + 1),
      ln_casaneg = log(casaneg + 1)
    )
  cols_1920 <- setdiff(intersect(names(base), names(outcomes_1920)), "code_amc")
  if (length(cols_1920) > 0) base <- base |> select(-all_of(cols_1920))
  base <- base |> left_join(outcomes_1920, by = "code_amc")
}

# Harmonizar área territorial
if (!"area_km2" %in% names(base)) {
  if ("area_amc_km2.x" %in% names(base)) {
    base$area_km2 <- base$area_amc_km2.x
  } else if ("area_mapeada_km2" %in% names(base)) {
    base$area_km2 <- base$area_mapeada_km2
  }
}

# Pontas de 1950
painel_pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)
codes_pontas_1950 <- painel_pontas |> filter(ano_corte == 1950) |> pull(code_amc) |> unique()

base$is_ponta_1950 <- base$code_amc %in% codes_pontas_1950
base$amostra_estimacao_1950 <- !base$is_ponta_1950
base$tratado_1950 <- as.integer(base$densidade_buffer_real_1950 > 0)

# Criar variáveis em log para outcomes usados nas regressões
base <- base |>
  mutate(
    ln_pib_2010 = ifelse(pib_2010 > 0, log(pib_2010), NA_real_),
    ln_pop_total_2022 = ifelse(pop_total_2022 > 0, log(pop_total_2022), NA_real_),
    ln_pop_total_2010 = ifelse(pop_total_2010 > 0, log(pop_total_2010), NA_real_),
    ln_pibag_2010 = ifelse(pibag_2010 > 0, log(pibag_2010), NA_real_),
    ln_pibi_2010 = ifelse(pibi_2010 > 0, log(pibi_2010), NA_real_),
    ln_pibse_2010 = ifelse(pibse_2010 > 0, log(pibse_2010), NA_real_),
    ln_pib_1920 = ifelse(pib_1920 > 0, log(pib_1920), NA_real_),
    ln_pop_total_1940 = ifelse(pop_total_1940 > 0, log(pop_total_1940), NA_real_)
  )

df_est <- base |> filter(amostra_estimacao_1950)
cat(sprintf("Amostra de Estimação 1950: N = %d\n", nrow(df_est)))
cat(sprintf("  Tratadas (Buffer > 0): %d\n", sum(df_est$tratado_1950 == 1)))
cat(sprintf("  Controle (Buffer = 0): %d\n", sum(df_est$tratado_1950 == 0)))

# Salvar lista de variáveis e calcular
vars_estimacao <- tribble(
  ~painel, ~sigla, ~nome_pt, ~nome_en, ~unidade_pt, ~unidade_en, ~is_log,
  
  # PAINEL A: TRATAMENTO E INSTRUMENTO
  "Painel A: Tratamento e Instrumentos (1950)", "densidade_buffer_real_1950", "Densidade de Buffer Real (1950)", "Real Railway Buffer Density (1950)", "Proporção (0–1)", "Share (0–1)", FALSE,
  "Painel A: Tratamento e Instrumentos (1950)", "densidade_buffer_sintetica_1950", "Densidade de Buffer Sintético LCP (1950)", "Synthetic LCP Buffer Density (1950)", "Proporção (0–1)", "Share (0–1)", FALSE,
  "Painel A: Tratamento e Instrumentos (1950)", "distancia_ferrovia_real_1950", "Distância à Ferrovia Real (1950)", "Euclidean Distance to Real Railway (1950)", "km", "km", FALSE,
  "Painel A: Tratamento e Instrumentos (1950)", "distancia_ferrovia_sintetica_1950", "Distância à Rota Sintética LCP (1950)", "Euclidean Distance to Synthetic LCP Route (1950)", "km", "km", FALSE,
  
  # PAINEL B: CONTROLES FÍSICO-GEOGRÁFICOS PRÉ-DETERMINADOS
  "Painel B: Controles Pré-Determinados", "bio_1", "Temperatura Média Anual (Bio 1)", "Annual Mean Temperature (Bio 1)", "°C", "°C", FALSE,
  "Painel B: Controles Pré-Determinados", "bio_12", "Precipitação Anual Acumulada (Bio 12)", "Annual Precipitation (Bio 12)", "mm", "mm", FALSE,
  "Painel B: Controles Pré-Determinados", "bio_15", "Sazonalidade das Chuvas (Bio 15)", "Precipitation Seasonality (Bio 15)", "Índice (CV)", "Index (CV)", FALSE,
  "Painel B: Controles Pré-Determinados", "dist_rio_km", "Distância ao Rio Mais Próximo", "Distance to Nearest River", "km", "km", FALSE,
  "Painel B: Controles Pré-Determinados", "densidade_hidro_km_km2", "Densidade Hidrográfica", "Drainage Density", "km / km²", "km / km²", FALSE,
  "Painel B: Controles Pré-Determinados", "pct_solo_latossolos", "Proporção de Latossolos", "Share of Latosols", "%", "%", FALSE,
  "Painel B: Controles Pré-Determinados", "pct_solo_neossolos", "Proporção de Neossolos", "Share of Neosols", "%", "%", FALSE,
  "Painel B: Controles Pré-Determinados", "area_km2", "Área Territorial da AMC", "Territorial Area of MCA", "km²", "km²", FALSE,
  
  # PAINEL C: OUTCOMES PRINCIPAIS DE LONGO PRAZO
  "Painel C: Variáveis Dependentes Contemporâneas", "pib_2010", "PIB Total (2010)", "Total GDP (2010)", "R$ mil", "R$ 1,000s", FALSE,
  "Painel C: Variáveis Dependentes Contemporâneas", "ln_pib_2010", "Log do PIB Total (2010)", "Log Total GDP (2010)", "Log", "Log", TRUE,
  "Painel C: Variáveis Dependentes Contemporâneas", "pop_total_2022", "População Residente (2022)", "Resident Population (2022)", "Pessoas", "Inhabitants", FALSE,
  "Painel C: Variáveis Dependentes Contemporâneas", "ln_pop_total_2022", "Log da População (2022)", "Log Population (2022)", "Log", "Log", TRUE,
  "Painel C: Variáveis Dependentes Contemporâneas", "pop_total_2010", "População Residente (2010)", "Resident Population (2010)", "Pessoas", "Inhabitants", FALSE,
  "Painel C: Variáveis Dependentes Contemporâneas", "ln_pop_total_2010", "Log da População (2010)", "Log Population (2010)", "Log", "Log", TRUE,
  "Painel C: Variáveis Dependentes Contemporâneas", "pibag_2010", "PIB Agropecuário (2010)", "Agricultural GDP (2010)", "R$ mil", "R$ 1,000s", FALSE,
  "Painel C: Variáveis Dependentes Contemporâneas", "ln_pibag_2010", "Log do PIB Agropecuário (2010)", "Log Agricultural GDP (2010)", "Log", "Log", TRUE,
  "Painel C: Variáveis Dependentes Contemporâneas", "pibi_2010", "PIB Industrial (2010)", "Industrial GDP (2010)", "R$ mil", "R$ 1,000s", FALSE,
  "Painel C: Variáveis Dependentes Contemporâneas", "ln_pibi_2010", "Log do PIB Industrial (2010)", "Log Industrial GDP (2010)", "Log", "Log", TRUE,
  "Painel C: Variáveis Dependentes Contemporâneas", "pibse_2010", "PIB de Serviços (2010)", "Services GDP (2010)", "R$ mil", "R$ 1,000s", FALSE,
  "Painel C: Variáveis Dependentes Contemporâneas", "ln_pibse_2010", "Log do PIB de Serviços (2010)", "Log Services GDP (2010)", "Log", "Log", TRUE,
  "Painel C: Variáveis Dependentes Contemporâneas", "tx_urbanizacao_2022", "Taxa de Urbanização (2022)", "Urbanization Rate (2022)", "Proporção (0–1)", "Share (0–1)", FALSE,
  "Painel C: Variáveis Dependentes Contemporâneas", "tx_urbanizacao_2010", "Taxa de Urbanização (2010)", "Urbanization Rate (2010)", "Proporção (0–1)", "Share (0–1)", FALSE,
  "Painel C: Variáveis Dependentes Contemporâneas", "adh_idhm_2010", "IDHM Geral (2010)", "Municipal HDI (2010)", "Índice (0–1)", "Index (0–1)", FALSE,
  "Painel C: Variáveis Dependentes Contemporâneas", "adh_idhm_r_2010", "IDHM Dimensão Renda (2010)", "MHDI Income Component (2010)", "Índice (0–1)", "Index (0–1)", FALSE,
  
  # PAINEL D: MECANISMOS HISTÓRICOS (CENSO DE 1920)
  "Painel D: Mecanismos Históricos (Censo 1920)", "densidade_buffer_real_1920", "Densidade de Buffer Real (1920)", "Real Railway Buffer Density (1920)", "Proporção (0–1)", "Share (0–1)", FALSE,
  "Painel D: Mecanismos Históricos (Censo 1920)", "densidade_buffer_sintetica_1920", "Densidade de Buffer Sintético LCP (1920)", "Synthetic LCP Buffer Density (1920)", "Proporção (0–1)", "Share (0–1)", FALSE,
  "Painel D: Mecanismos Históricos (Censo 1920)", "pct_commaquinas", "Taxa de Adoção de Maquinário (1920)", "Share of Farms with Machinery (1920)", "Proporção (0–1)", "Share (0–1)", FALSE,
  "Painel D: Mecanismos Históricos (Censo 1920)", "commaquinas", "Estabelecimentos com Máquinas (1920)", "Farms with Machinery (1920)", "Unidades", "Units", FALSE,
  "Painel D: Mecanismos Históricos (Censo 1920)", "ln_commaquinas", "Log de Estabelecimentos com Máquinas", "Log Farms with Machinery", "Log", "Log", TRUE,
  "Painel D: Mecanismos Históricos (Censo 1920)", "pct_cominstruagra", "Taxa de Instrução Agrícola (1920)", "Share with Agricultural Instruction (1920)", "Proporção (0–1)", "Share (0–1)", FALSE,
  "Painel D: Mecanismos Históricos (Censo 1920)", "fabeofi", "Fábricas e Oficinas Industriais (1920)", "Industrial Factories and Workshops (1920)", "Unidades", "Units", FALSE,
  "Painel D: Mecanismos Históricos (Censo 1920)", "ln_fabeofi", "Log de Fábricas e Oficinas (1920)", "Log Factories and Workshops (1920)", "Log", "Log", TRUE,
  "Painel D: Mecanismos Históricos (Censo 1920)", "casaneg", "Casas Comerciais de Negócio (1920)", "Commercial Business Houses (1920)", "Unidades", "Units", FALSE,
  "Painel D: Mecanismos Históricos (Censo 1920)", "ln_casaneg", "Log de Casas Comerciais (1920)", "Log Commercial Houses (1920)", "Log", "Log", TRUE,
  "Painel D: Mecanismos Históricos (Censo 1920)", "pct_alfabetizacao_15a", "Taxa de Alfabetização 15+ anos (1920)", "Literacy Rate 15+ years (1920)", "Proporção (0–1)", "Share (0–1)", FALSE
)

# Computar estatísticas completas
calc_stats_df <- function(df, vars_spec) {
  res <- list()
  for (i in 1:nrow(vars_spec)) {
    v <- vars_spec$sigla[i]
    if (!v %in% names(df)) {
      cat(sprintf("Aviso: %s não está no dataframe!\n", v))
      next
    }
    vec <- df[[v]]
    valid <- vec[!is.na(vec) & is.finite(vec)]
    n_obs <- length(valid)
    if (n_obs == 0) next
    
    # Tratados vs Controle
    vec_t <- df |> filter(tratado_1950 == 1) |> pull(v)
    vec_t <- vec_t[!is.na(vec_t) & is.finite(vec_t)]
    vec_c <- df |> filter(tratado_1950 == 0) |> pull(v)
    vec_c <- vec_c[!is.na(vec_c) & is.finite(vec_c)]
    
    m_all <- mean(valid); s_all <- sd(valid)
    med_all <- median(valid); p25_all <- quantile(valid, 0.25); p75_all <- quantile(valid, 0.75)
    min_all <- min(valid); max_all <- max(valid)
    
    m_t <- mean(vec_t); s_t <- sd(vec_t); n_t <- length(vec_t)
    m_c <- mean(vec_c); s_c <- sd(vec_c); n_c <- length(vec_c)
    
    diff_m <- m_t - m_c
    denom_norm <- sqrt((s_t^2 + s_c^2) / 2)
    norm_diff <- ifelse(denom_norm > 0, diff_m / denom_norm, 0)
    
    ttest_p <- tryCatch({ t.test(vec_t, vec_c)$p.value }, error = function(e) NA_real_)
    
    res[[length(res) + 1]] <- tibble(
      painel = vars_spec$painel[i],
      sigla = v,
      nome_pt = vars_spec$nome_pt[i],
      nome_en = vars_spec$nome_en[i],
      unidade_pt = vars_spec$unidade_pt[i],
      unidade_en = vars_spec$unidade_en[i],
      is_log = vars_spec$is_log[i],
      n = n_obs,
      media = m_all,
      dp = s_all,
      p25 = p25_all,
      mediana = med_all,
      p75 = p75_all,
      min = min_all,
      max = max_all,
      n_trat = n_t,
      media_trat = m_t,
      dp_trat = s_t,
      n_ctrl = n_c,
      media_ctrl = m_c,
      dp_ctrl = s_c,
      diff_medias = diff_m,
      p_valor_t = ttest_p,
      norm_diff = norm_diff
    )
  }
  bind_rows(res)
}

stats_res <- calc_stats_df(df_est, vars_estimacao)
write_csv(stats_res, "03-resultados/csv/tabela_estatisticas_estimacoes.csv")
cat("✓ Arquivo salvo com sucesso: 03-resultados/csv/tabela_estatisticas_estimacoes.csv\n")
