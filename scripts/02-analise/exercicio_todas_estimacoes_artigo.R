# ==============================================================================
# EXERCÍCIO COMPLETO: TODAS AS ESTIMAÇÕES DO ARTIGO SOB DIFERENTES MÉTODOS
# 
# 1. Primeiro Estágio (First Stage)
#    - Buffer Density vs. Distância Contínua (Com FE vs. Sem FE) ao longo do tempo
# 2. Segundo Estágio: Persistência Temporal (Figura 2 do Artigo)
#    - Tratamentos: 1911, 1936, 1950
#    - Outcomes: Log PIB (1970–2021) e Log População (1970–2022)
#    - Métodos: 2SLS Buffer, OLS FE, OLS sem FE, 2SLS Distância Contínua
# 3. Segundo Estágio: Efeitos Multidimensionais (Figura 3 do Artigo)
#    - Tratamento: 1950
#    - Painel A: PIB Setorial (Agro, Indústria, Serviços 1970–2020)
#    - Painel B: IDH e Urbanização (1991, 2000, 2010)
#    - Métodos: 2SLS Buffer, OLS FE, OLS sem FE, 2SLS Distância Contínua
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(patchwork)
  library(scales)
})

if (!exists("data.wd")) {
  data.wd <- getwd()
}
setwd(data.wd)

cat("========================================================================\n")
cat("INICIANDO EXERCÍCIO INTEGRADO: TODAS AS ESTIMAÇÕES DO ARTIGO\n")
cat("========================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. CARREGAMENTO E PREPARAÇÃO DOS DADOS
# ------------------------------------------------------------------------------
cat("1. Carregando e integrando bases de dados...\n")

# Base unificada com PIB recente
if (file.exists("01-dados/processados/base_completa_integrada_buffer_com_pib_recente.csv")) {
  base <- read_csv("01-dados/processados/base_completa_integrada_buffer_com_pib_recente.csv", show_col_types = FALSE)
} else {
  base <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
}
if (inherits(base, "sf")) base <- sf::st_drop_geometry(base)

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
base <- base |> filter(state_abbr %in% ne_states)

# Integrar distância contínua
base_dist <- readRDS("01-dados/processados/base_distancia_continua.rds")
if (inherits(base_dist, "sf")) base_dist <- sf::st_drop_geometry(base_dist)
cols_dist <- setdiff(names(base_dist), "code_amc")
base <- base |> select(-any_of(cols_dist)) |> left_join(base_dist, by = "code_amc")

# Integrar outcomes interpolados
outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")
if (inherits(outcomes_interp, "sf")) outcomes_interp <- sf::st_drop_geometry(outcomes_interp)
outcomes_interp <- outcomes_interp |> select(-any_of(c("centroide", "geometry", "geom")))
colunas_sobrepostas <- setdiff(intersect(names(base), names(outcomes_interp)), "code_amc")
base <- base |> select(-all_of(colunas_sobrepostas)) |> left_join(outcomes_interp, by = "code_amc")

# Painel de pontas de linha
painel_pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)
pontas_por_ano <- painel_pontas |> select(code_amc, ano_corte) |> distinct()

# Controles fixos pré-determinados
fixed_controls <- paste(
  "bio_1", "bio_12", "bio_15",
  "dist_rio_km", "densidade_hidro_km_km2",
  "pct_solo_latossolos", "pct_solo_neossolos",
  sep = " + "
)

cat(sprintf("   Base unificada pronta: %d AMCs × %d colunas.\n\n", nrow(base), ncol(base)))

# Garantir diretórios de saída
dir.create("03-resultados/csv", showWarnings = FALSE, recursive = TRUE)
dir.create("03-resultados/figuras", showWarnings = FALSE, recursive = TRUE)
dir.create("03-resultados/tabelas", showWarnings = FALSE, recursive = TRUE)
dir.create("03-resultados/plots", showWarnings = FALSE, recursive = TRUE)

# ==============================================================================
# PARTE A: PRIMEIRO ESTÁGIO COMPARATIVO (ANO A ANO DA REDE)
# ==============================================================================
cat("------------------------------------------------------------------------\n")
cat("PARTE A: Estimando Primeiro Estágio Comparativo (4 Formas)\n")
cat("------------------------------------------------------------------------\n")

# Identificar anos históricos disponíveis comuns
cols_base <- names(base)
dens_real_cols <- grep("^densidade_buffer_real_[0-9]+$", cols_base, value = TRUE)
years_fs <- sort(as.integer(sub("densidade_buffer_real_", "", dens_real_cols)))

# Foco nos cortes de expansão (desde 1858 até 1970/2003)
res_fs <- list()

for (ano in years_fs) {
  b_real <- paste0("densidade_buffer_real_", ano)
  b_sint <- paste0("densidade_buffer_sintetica_", ano)
  d_real <- paste0("distancia_ferrovia_real_", ano)
  d_sint <- paste0("distancia_ferrovia_sintetica_", ano)
  
  if (!all(c(b_real, b_sint, d_real, d_sint) %in% cols_base)) next
  if (sum(base[[b_sint]], na.rm = TRUE) == 0) next
  
  codes_pontas <- pontas_por_ano |> filter(ano_corte == ano) |> pull(code_amc) |> unique()
  
  df_ano <- base |>
    filter(!(code_amc %in% codes_pontas)) |>
    filter(
      is.finite(.data[[b_real]]), is.finite(.data[[b_sint]]),
      is.finite(.data[[d_real]]), is.finite(.data[[d_sint]]),
      !is.na(state_abbr)
    )
  
  if (nrow(df_ano) < 20) next
  
  df_ano$log_d_real <- log(df_ano[[d_real]] + 0.01)
  df_ano$log_d_sint <- log(df_ano[[d_sint]] + 0.01)
  
  # 1. Buffer com FE de Estado (Baseline do Artigo)
  m1 <- tryCatch(feols(as.formula(sprintf("%s ~ %s + %s | state_abbr", b_real, b_sint, fixed_controls)), data = df_ano, se = "hetero"), error = function(e) NULL)
  if (!is.null(m1)) {
    cf <- coef(m1)[[b_sint]]; s_err <- se(m1)[[b_sint]]; t_val <- cf / s_err
    res_fs[[length(res_fs) + 1]] <- tibble(
      ano = ano, metodo = "2SLS Buffer (FE Estado)", tipo_instrumento = "Buffer Density",
      fe_estado = TRUE, coeficiente = cf, erro_padrao = s_err, t_stat = t_val,
      p_valor = 2 * pt(abs(t_val), df = nobs(m1) - length(coef(m1)), lower.tail = FALSE),
      f_stat = t_val^2, r2 = summary(m1)$r.squared, n_obs = nobs(m1)
    )
  }
  
  # 2. Buffer sem FE de Estado (OLS Pooled 1º Estágio)
  m2 <- tryCatch(feols(as.formula(sprintf("%s ~ %s + %s", b_real, b_sint, fixed_controls)), data = df_ano, se = "hetero"), error = function(e) NULL)
  if (!is.null(m2)) {
    cf <- coef(m2)[[b_sint]]; s_err <- se(m2)[[b_sint]]; t_val <- cf / s_err
    res_fs[[length(res_fs) + 1]] <- tibble(
      ano = ano, metodo = "Buffer (Sem FE)", tipo_instrumento = "Buffer Density",
      fe_estado = FALSE, coeficiente = cf, erro_padrao = s_err, t_stat = t_val,
      p_valor = 2 * pt(abs(t_val), df = nobs(m2) - length(coef(m2)), lower.tail = FALSE),
      f_stat = t_val^2, r2 = summary(m2)$r.squared, n_obs = nobs(m2)
    )
  }
  
  # 3. Distância Contínua com FE de Estado
  m3 <- tryCatch(feols(as.formula(sprintf("log_d_real ~ log_d_sint + %s | state_abbr", fixed_controls)), data = df_ano, se = "hetero"), error = function(e) NULL)
  if (!is.null(m3)) {
    cf <- coef(m3)[["log_d_sint"]]; s_err <- se(m3)[["log_d_sint"]]; t_val <- cf / s_err
    res_fs[[length(res_fs) + 1]] <- tibble(
      ano = ano, metodo = "2SLS Distância (FE Estado)", tipo_instrumento = "Continuous Distance",
      fe_estado = TRUE, coeficiente = cf, erro_padrao = s_err, t_stat = t_val,
      p_valor = 2 * pt(abs(t_val), df = nobs(m3) - length(coef(m3)), lower.tail = FALSE),
      f_stat = t_val^2, r2 = summary(m3)$r.squared, n_obs = nobs(m3)
    )
  }
  
  # 4. Distância Contínua sem FE de Estado
  m4 <- tryCatch(feols(as.formula(sprintf("log_d_real ~ log_d_sint + %s", fixed_controls)), data = df_ano, se = "hetero"), error = function(e) NULL)
  if (!is.null(m4)) {
    cf <- coef(m4)[["log_d_sint"]]; s_err <- se(m4)[["log_d_sint"]]; t_val <- cf / s_err
    res_fs[[length(res_fs) + 1]] <- tibble(
      ano = ano, metodo = "Distância (Sem FE)", tipo_instrumento = "Continuous Distance",
      fe_estado = FALSE, coeficiente = cf, erro_padrao = s_err, t_stat = t_val,
      p_valor = 2 * pt(abs(t_val), df = nobs(m4) - length(coef(m4)), lower.tail = FALSE),
      f_stat = t_val^2, r2 = summary(m4)$r.squared, n_obs = nobs(m4)
    )
  }
}

df_fs_total <- bind_rows(res_fs)
write_csv(df_fs_total, "03-resultados/csv/exercicio_primeiro_estagio_comparativo.csv")
cat(sprintf("   ✓ Primeiro estágio estimado: %d modelos salvos.\n\n", nrow(df_fs_total)))

# ==============================================================================
# PARTE B: SEGUNDO ESTÁGIO — PERSISTÊNCIA TEMPORAL (FIGURA 2 DO ARTIGO)
# ==============================================================================
cat("------------------------------------------------------------------------\n")
cat("PARTE B: Estimando Persistência Temporal (Figura 2: 1911, 1936, 1950)\n")
cat("------------------------------------------------------------------------\n")

tratamentos_fig2 <- c(1911, 1936, 1950)

# Anos de outcome analisados na Figura 2
outcomes_persistencia <- list(
  pib = c(1970, 1980, 1996, 2000, 2010, 2021),
  pop = c(1970, 1980, 1991, 1996, 2000, 2010, 2022)
)

res_persistencia <- list()

for (ano_trat in tratamentos_fig2) {
  b_real <- paste0("densidade_buffer_real_", ano_trat)
  b_sint <- paste0("densidade_buffer_sintetica_", ano_trat)
  d_real <- paste0("distancia_ferrovia_real_", ano_trat)
  d_sint <- paste0("distancia_ferrovia_sintetica_", ano_trat)
  
  codes_pontas <- pontas_por_ano |> filter(ano_corte == ano_trat) |> pull(code_amc) |> unique()
  
  df_trat <- base |>
    filter(!(code_amc %in% codes_pontas)) |>
    filter(
      is.finite(.data[[b_real]]), is.finite(.data[[b_sint]]),
      is.finite(.data[[d_real]]), is.finite(.data[[d_sint]]),
      !is.na(state_abbr)
    )
  
  df_trat$log_d_real <- log(df_trat[[d_real]] + 0.01)
  df_trat$log_d_sint <- log(df_trat[[d_sint]] + 0.01)
  
  # Iterar sobre outcomes de PIB e População
  for (tipo in c("pib", "pop")) {
    anos_alvo <- outcomes_persistencia[[tipo]]
    
    for (ano_out in anos_alvo) {
      if (tipo == "pib") {
        col_y <- paste0("pib_", ano_out)
        nome_tipo <- "GDP"
      } else {
        col_y <- paste0("pop_total_", ano_out)
        nome_tipo <- "Population"
      }
      
      if (!(col_y %in% names(df_trat))) next
      
      df_work <- df_trat |> filter(is.finite(.data[[col_y]]), .data[[col_y]] > 0)
      if (nrow(df_work) < 20) next
      
      df_work$y_log <- log(df_work[[col_y]])
      
      # 1. 2SLS Buffer Density (Método do Artigo)
      f_iv_buf <- sprintf("y_log ~ %s | state_abbr | %s ~ %s", fixed_controls, b_real, b_sint)
      m_iv_buf <- tryCatch(feols(as.formula(f_iv_buf), data = df_work, se = "hetero"), error = function(e) NULL)
      if (!is.null(m_iv_buf)) {
        cf <- coef(m_iv_buf)[[paste0("fit_", b_real)]]
        se_val <- se(m_iv_buf)[[paste0("fit_", b_real)]]
        f_stat <- tryCatch(fitstat(m_iv_buf, "ivf")[[1]]$stat, error = function(e) NA_real_)
        res_persistencia[[length(res_persistencia) + 1]] <- tibble(
          ano_tratamento = ano_trat, ano_outcome = ano_out, tipo_outcome = nome_tipo,
          metodo = "2SLS Buffer IV", coeficiente = cf, erro_padrao = se_val,
          f_stat_1estagio = f_stat, n_obs = nobs(m_iv_buf)
        )
      }
      
      # 2. OLS com Efeitos Fixos de Estado
      f_ols_fe <- sprintf("y_log ~ %s + %s | state_abbr", b_real, fixed_controls)
      m_ols_fe <- tryCatch(feols(as.formula(f_ols_fe), data = df_work, se = "hetero"), error = function(e) NULL)
      if (!is.null(m_ols_fe)) {
        cf <- coef(m_ols_fe)[[b_real]]
        se_val <- se(m_ols_fe)[[b_real]]
        res_persistencia[[length(res_persistencia) + 1]] <- tibble(
          ano_tratamento = ano_trat, ano_outcome = ano_out, tipo_outcome = nome_tipo,
          metodo = "OLS (FE Estado)", coeficiente = cf, erro_padrao = se_val,
          f_stat_1estagio = NA_real_, n_obs = nobs(m_ols_fe)
        )
      }
      
      # 3. OLS sem Efeitos Fixos (Simples)
      f_ols_nofe <- sprintf("y_log ~ %s + %s", b_real, fixed_controls)
      m_ols_nofe <- tryCatch(feols(as.formula(f_ols_nofe), data = df_work, se = "hetero"), error = function(e) NULL)
      if (!is.null(m_ols_nofe)) {
        cf <- coef(m_ols_nofe)[[b_real]]
        se_val <- se(m_ols_nofe)[[b_real]]
        res_persistencia[[length(res_persistencia) + 1]] <- tibble(
          ano_tratamento = ano_trat, ano_outcome = ano_out, tipo_outcome = nome_tipo,
          metodo = "OLS (Sem FE)", coeficiente = cf, erro_padrao = se_val,
          f_stat_1estagio = NA_real_, n_obs = nobs(m_ols_nofe)
        )
      }
      
      # 4. 2SLS Distância Contínua (Literatura Tradicional)
      f_iv_dist <- sprintf("y_log ~ %s | state_abbr | log_d_real ~ log_d_sint", fixed_controls)
      m_iv_dist <- tryCatch(feols(as.formula(f_iv_dist), data = df_work, se = "hetero"), error = function(e) NULL)
      if (!is.null(m_iv_dist)) {
        cf <- coef(m_iv_dist)[["fit_log_d_real"]]
        se_val <- se(m_iv_dist)[["fit_log_d_real"]]
        f_stat <- tryCatch(fitstat(m_iv_dist, "ivf")[[1]]$stat, error = function(e) NA_real_)
        res_persistencia[[length(res_persistencia) + 1]] <- tibble(
          ano_tratamento = ano_trat, ano_outcome = ano_out, tipo_outcome = nome_tipo,
          metodo = "2SLS Distância IV", coeficiente = cf, erro_padrao = se_val,
          f_stat_1estagio = f_stat, n_obs = nobs(m_iv_dist)
        )
      }
    }
  }
}

df_persistencia_total <- bind_rows(res_persistencia) |>
  mutate(
    ci_lower = coeficiente - (1.96 * erro_padrao),
    ci_upper = coeficiente + (1.96 * erro_padrao),
    p_valor = 2 * pt(abs(coeficiente / erro_padrao), df = n_obs - 10, lower.tail = FALSE)
  )

write_csv(df_persistencia_total, "03-resultados/csv/exercicio_persistencia_comparativo.csv")
cat(sprintf("   ✓ Persistência temporal estimada: %d modelos salvos.\n\n", nrow(df_persistencia_total)))

# ==============================================================================
# PARTE C: SEGUNDO ESTÁGIO — EFEITOS MULTIDIMENSIONAIS (FIGURA 3 DO ARTIGO)
# ==============================================================================
cat("------------------------------------------------------------------------\n")
cat("PARTE C: Estimando Efeitos Multidimensionais (Figura 3: Tratamento 1950)\n")
cat("------------------------------------------------------------------------\n")

ano_trat_multi <- 1950
b_real_50 <- paste0("densidade_buffer_real_", ano_trat_multi)
b_sint_50 <- paste0("densidade_buffer_sintetica_", ano_trat_multi)
d_real_50 <- paste0("distancia_ferrovia_real_", ano_trat_multi)
d_sint_50 <- paste0("distancia_ferrovia_sintetica_", ano_trat_multi)

codes_pontas_50 <- pontas_por_ano |> filter(ano_corte == ano_trat_multi) |> pull(code_amc) |> unique()

df_multi <- base |>
  filter(!(code_amc %in% codes_pontas_50)) |>
  filter(
    is.finite(.data[[b_real_50]]), is.finite(.data[[b_sint_50]]),
    is.finite(.data[[d_real_50]]), is.finite(.data[[d_sint_50]]),
    !is.na(state_abbr)
  )

df_multi$log_d_real <- log(df_multi[[d_real_50]] + 0.01)
df_multi$log_d_sint <- log(df_multi[[d_sint_50]] + 0.01)

# Lista de especificações multidimensionais (Painel A e Painel B)
multi_specs <- tribble(
  ~painel,   ~categoria,           ~prefixo,          ~anos,                                      ~needs_log,
  "Panel A", "Agriculture",        "pibag",           c(1970, 1980, 1990, 1996, 2000, 2010, 2020), TRUE,
  "Panel A", "Industry",           "pibi",            c(1970, 1980, 1990, 1996, 2000, 2010, 2020), TRUE,
  "Panel A", "Services",           "pibse",           c(1970, 1980, 1990, 1996, 2000, 2010, 2020), TRUE,
  "Panel B", "General HDI",        "adh_idhm",        c(1991, 2000, 2010),                        FALSE,
  "Panel B", "Income HDI",         "adh_idhm_r",      c(1991, 2000, 2010),                        FALSE,
  "Panel B", "Urbanization Rate",  "tx_urbanizacao",  c(1991, 2000, 2010),                        FALSE
)

res_multi <- list()

for (i in seq_len(nrow(multi_specs))) {
  spec <- multi_specs[i, ]
  pnl <- spec$painel
  cat_nome <- spec$categoria
  prf <- spec$prefixo
  anos_vec <- spec$anos[[1]]
  log_flag <- spec$needs_log
  
  for (ano_out in anos_vec) {
    col_out <- paste0(prf, "_", ano_out)
    if (!(col_out %in% names(df_multi))) next
    
    df_w <- df_multi |> filter(is.finite(.data[[col_out]]))
    if (log_flag) {
      df_w <- df_w |> filter(.data[[col_out]] > 0)
      df_w$y_var <- log(df_w[[col_out]])
    } else {
      df_w$y_var <- df_w[[col_out]]
    }
    if (nrow(df_w) < 20) next
    
    # 1. 2SLS Buffer Density
    f1 <- sprintf("y_var ~ %s | state_abbr | %s ~ %s", fixed_controls, b_real_50, b_sint_50)
    m1 <- tryCatch(feols(as.formula(f1), data = df_w, se = "hetero"), error = function(e) NULL)
    if (!is.null(m1)) {
      cf <- coef(m1)[[paste0("fit_", b_real_50)]]; s_err <- se(m1)[[paste0("fit_", b_real_50)]]
      f_stat <- tryCatch(fitstat(m1, "ivf")[[1]]$stat, error = function(e) NA_real_)
      res_multi[[length(res_multi) + 1]] <- tibble(
        painel = pnl, categoria = cat_nome, ano_outcome = ano_out,
        metodo = "2SLS Buffer IV", coeficiente = cf, erro_padrao = s_err,
        f_stat_1estagio = f_stat, n_obs = nobs(m1)
      )
    }
    
    # 2. OLS com FE de Estado
    f2 <- sprintf("y_var ~ %s + %s | state_abbr", b_real_50, fixed_controls)
    m2 <- tryCatch(feols(as.formula(f2), data = df_w, se = "hetero"), error = function(e) NULL)
    if (!is.null(m2)) {
      cf <- coef(m2)[[b_real_50]]; s_err <- se(m2)[[b_real_50]]
      res_multi[[length(res_multi) + 1]] <- tibble(
        painel = pnl, categoria = cat_nome, ano_outcome = ano_out,
        metodo = "OLS (FE Estado)", coeficiente = cf, erro_padrao = s_err,
        f_stat_1estagio = NA_real_, n_obs = nobs(m2)
      )
    }
    
    # 3. OLS sem FE de Estado
    f3 <- sprintf("y_var ~ %s + %s", b_real_50, fixed_controls)
    m3 <- tryCatch(feols(as.formula(f3), data = df_w, se = "hetero"), error = function(e) NULL)
    if (!is.null(m3)) {
      cf <- coef(m3)[[b_real_50]]; s_err <- se(m3)[[b_real_50]]
      res_multi[[length(res_multi) + 1]] <- tibble(
        painel = pnl, categoria = cat_nome, ano_outcome = ano_out,
        metodo = "OLS (Sem FE)", coeficiente = cf, erro_padrao = s_err,
        f_stat_1estagio = NA_real_, n_obs = nobs(m3)
      )
    }
    
    # 4. 2SLS Distância Contínua
    f4 <- sprintf("y_var ~ %s | state_abbr | log_d_real ~ log_d_sint", fixed_controls)
    m4 <- tryCatch(feols(as.formula(f4), data = df_w, se = "hetero"), error = function(e) NULL)
    if (!is.null(m4)) {
      cf <- coef(m4)[["fit_log_d_real"]]; s_err <- se(m4)[["fit_log_d_real"]]
      f_stat <- tryCatch(fitstat(m4, "ivf")[[1]]$stat, error = function(e) NA_real_)
      res_multi[[length(res_multi) + 1]] <- tibble(
        painel = pnl, categoria = cat_nome, ano_outcome = ano_out,
        metodo = "2SLS Distância IV", coeficiente = cf, erro_padrao = s_err,
        f_stat_1estagio = f_stat, n_obs = nobs(m4)
      )
    }
  }
}

df_multi_total <- bind_rows(res_multi) |>
  mutate(
    ci_lower = coeficiente - (1.96 * erro_padrao),
    ci_upper = coeficiente + (1.96 * erro_padrao),
    p_valor = 2 * pt(abs(coeficiente / erro_padrao), df = n_obs - 10, lower.tail = FALSE)
  )

write_csv(df_multi_total, "03-resultados/csv/exercicio_multidimensional_comparativo.csv")
cat(sprintf("   ✓ Efeitos multidimensionais estimados: %d modelos salvos.\n\n", nrow(df_multi_total)))

cat("✅ TODAS AS ESTIMAÇÕES CONCLUÍDAS COM SUCESSO!\n")
