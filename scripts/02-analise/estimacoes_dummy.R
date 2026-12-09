# ==============================================================================
# MÉTODO 5: TRATAMENTO POR DUMMY (VARIÁVEL BINÁRIA DE EXPOSIÇÃO FERROVIÁRIA)
#
# Adiciona dois novos estimadores ao exercício comparativo:
#   5a. OLS com Dummy (c/ FE Estado): y ~ dummy_real + controles | state_abbr
#   5b. 2SLS Dummy IV (c/ FE Estado): dummy_real ~ dummy_sintetica (1º estágio)
#                                     y ~ dummy_real_hat + controles | state_abbr
#
# Dummy = 1 se densidade_buffer_real_ano > 0 (qualquer exposição ferroviária)
#
# Lógica do instrumento (2SLS Dummy):
#   - Instrumento binário: dummy_sint = 1 se densidade_buffer_sintetica_ano > 0
#   - Similar ao Fogel (1964), Donaldson (2018), e à maior parte da literatura
#     que usa presença/ausência de linha ao invés de intensidade contínua
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(fixest)
  library(patchwork)
  library(scales)
})

if (!exists("data.wd")) data.wd <- getwd()
setwd(data.wd)

cat("========================================================================\n")
cat("MÉTODO 5: TRATAMENTO POR DUMMY DE EXPOSIÇÃO FERROVIÁRIA\n")
cat("========================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. CARREGAR DADOS
# ------------------------------------------------------------------------------
cat("1. Carregando dados...\n")
if (file.exists("01-dados/processados/base_completa_integrada_buffer_com_pib_recente.csv")) {
  base <- read_csv("01-dados/processados/base_completa_integrada_buffer_com_pib_recente.csv",
                   show_col_types = FALSE)
} else {
  base <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
}
if (inherits(base, "sf")) base <- sf::st_drop_geometry(base)

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
base <- base |> filter(state_abbr %in% ne_states)

base_dist <- readRDS("01-dados/processados/base_distancia_continua.rds")
if (inherits(base_dist, "sf")) base_dist <- sf::st_drop_geometry(base_dist)
cols_dist <- setdiff(names(base_dist), "code_amc")
base <- base |> select(-any_of(cols_dist)) |> left_join(base_dist, by = "code_amc")

outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")
if (inherits(outcomes_interp, "sf")) outcomes_interp <- sf::st_drop_geometry(outcomes_interp)
outcomes_interp <- outcomes_interp |> select(-any_of(c("centroide", "geometry", "geom")))
colunas_sobrepostas <- setdiff(intersect(names(base), names(outcomes_interp)), "code_amc")
base <- base |> select(-all_of(colunas_sobrepostas)) |> left_join(outcomes_interp, by = "code_amc")

painel_pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv",
                          show_col_types = FALSE)
pontas_por_ano <- painel_pontas |> select(code_amc, ano_corte) |> distinct()

fixed_controls <- paste(
  "bio_1", "bio_12", "bio_15",
  "dist_rio_km", "densidade_hidro_km_km2",
  "pct_solo_latossolos", "pct_solo_neossolos",
  sep = " + "
)

dir.create("03-resultados/csv", showWarnings = FALSE, recursive = TRUE)
dir.create("03-resultados/figuras", showWarnings = FALSE, recursive = TRUE)
dir.create("03-resultados/tabelas", showWarnings = FALSE, recursive = TRUE)
cat(sprintf("   Base pronta: %d AMCs × %d colunas.\n\n", nrow(base), ncol(base)))

# ==============================================================================
# PARTE A: PRIMEIRO ESTÁGIO DUMMY
# ==============================================================================
cat("------------------------------------------------------------------------\n")
cat("PARTE A: Primeiro Estágio Dummy (Força do Instrumento Binário)\n")
cat("------------------------------------------------------------------------\n")

cols_base <- names(base)
dens_real_cols <- grep("^densidade_buffer_real_[0-9]+$", cols_base, value = TRUE)
years_fs <- sort(as.integer(sub("densidade_buffer_real_", "", dens_real_cols)))

res_fs_dummy <- list()

for (ano in years_fs) {
  b_real <- paste0("densidade_buffer_real_", ano)
  b_sint <- paste0("densidade_buffer_sintetica_", ano)
  if (!all(c(b_real, b_sint) %in% cols_base)) next
  if (sum(base[[b_sint]], na.rm = TRUE) == 0) next

  codes_pontas <- pontas_por_ano |> filter(ano_corte == ano) |> pull(code_amc) |> unique()

  df_ano <- base |>
    filter(!(code_amc %in% codes_pontas)) |>
    filter(is.finite(.data[[b_real]]), is.finite(.data[[b_sint]]),
           !is.na(state_abbr))

  if (nrow(df_ano) < 20) next

  df_ano$dummy_real <- as.integer(df_ano[[b_real]] > 0)
  df_ano$dummy_sint <- as.integer(df_ano[[b_sint]] > 0)

  # Pular se dummy sintética for constante (sem variação)
  if (var(df_ano$dummy_sint) == 0) next

  # OLS Dummy → Dummy Real (1º estágio linear probability)
  m1 <- tryCatch(
    feols(as.formula(sprintf("dummy_real ~ dummy_sint + %s | state_abbr", fixed_controls)),
          data = df_ano, se = "hetero"),
    error = function(e) NULL
  )
  if (!is.null(m1)) {
    cf <- coef(m1)[["dummy_sint"]]
    se_v <- se(m1)[["dummy_sint"]]
    t_val <- cf / se_v
    res_fs_dummy[[length(res_fs_dummy) + 1]] <- tibble(
      ano = ano, metodo = "2SLS Dummy IV (FE Estado)", tipo_instrumento = "Dummy",
      fe_estado = TRUE, coeficiente = cf, erro_padrao = se_v, t_stat = t_val,
      p_valor = 2 * pt(abs(t_val), df = nobs(m1) - 10, lower.tail = FALSE),
      f_stat = t_val^2, n_obs = nobs(m1),
      share_exposed_real = mean(df_ano$dummy_real),
      share_exposed_sint = mean(df_ano$dummy_sint)
    )
  }

  # Sem FE
  m2 <- tryCatch(
    feols(as.formula(sprintf("dummy_real ~ dummy_sint + %s", fixed_controls)),
          data = df_ano, se = "hetero"),
    error = function(e) NULL
  )
  if (!is.null(m2)) {
    cf <- coef(m2)[["dummy_sint"]]
    se_v <- se(m2)[["dummy_sint"]]
    t_val <- cf / se_v
    res_fs_dummy[[length(res_fs_dummy) + 1]] <- tibble(
      ano = ano, metodo = "Dummy (Sem FE)", tipo_instrumento = "Dummy",
      fe_estado = FALSE, coeficiente = cf, erro_padrao = se_v, t_stat = t_val,
      p_valor = 2 * pt(abs(t_val), df = nobs(m2) - 8, lower.tail = FALSE),
      f_stat = t_val^2, n_obs = nobs(m2),
      share_exposed_real = mean(df_ano$dummy_real),
      share_exposed_sint = mean(df_ano$dummy_sint)
    )
  }
}

df_fs_dummy <- bind_rows(res_fs_dummy)
write_csv(df_fs_dummy, "03-resultados/csv/exercicio_dummy_primeiro_estagio.csv")
cat(sprintf("   ✓ Primeiro estágio Dummy: %d modelos.\n\n", nrow(df_fs_dummy)))

# ==============================================================================
# PARTE B: PERSISTÊNCIA TEMPORAL (FIGURA 2) — MÉTODOS DUMMY
# ==============================================================================
cat("------------------------------------------------------------------------\n")
cat("PARTE B: Persistência Temporal com Tratamento Dummy (Figura 2 análoga)\n")
cat("------------------------------------------------------------------------\n")

tratamentos_fig2 <- c(1911, 1936, 1950)

outcomes_persistencia <- list(
  pib = c(1970, 1980, 1996, 2000, 2010, 2021),
  pop = c(1970, 1980, 1991, 1996, 2000, 2010, 2022)
)

res_pers_dummy <- list()

for (ano_trat in tratamentos_fig2) {
  b_real <- paste0("densidade_buffer_real_", ano_trat)
  b_sint <- paste0("densidade_buffer_sintetica_", ano_trat)

  codes_pontas <- pontas_por_ano |> filter(ano_corte == ano_trat) |> pull(code_amc) |> unique()

  df_trat <- base |>
    filter(!(code_amc %in% codes_pontas)) |>
    filter(is.finite(.data[[b_real]]), is.finite(.data[[b_sint]]),
           !is.na(state_abbr))

  df_trat$dummy_real <- as.integer(df_trat[[b_real]] > 0)
  df_trat$dummy_sint <- as.integer(df_trat[[b_sint]] > 0)

  cat(sprintf("   Rede %d: %d AMCs, %.1f%% expostas (real), %.1f%% expostas (sint)\n",
              ano_trat, nrow(df_trat),
              100*mean(df_trat$dummy_real), 100*mean(df_trat$dummy_sint)))

  for (tipo in c("pib", "pop")) {
    anos_alvo <- outcomes_persistencia[[tipo]]

    for (ano_out in anos_alvo) {
      col_y <- if (tipo == "pib") paste0("pib_", ano_out) else paste0("pop_total_", ano_out)
      nome_tipo <- if (tipo == "pib") "GDP" else "Population"

      if (!(col_y %in% names(df_trat))) next
      df_work <- df_trat |> filter(is.finite(.data[[col_y]]), .data[[col_y]] > 0)
      if (nrow(df_work) < 20) next
      df_work$y_log <- log(df_work[[col_y]])

      # 5a. OLS Dummy com FE de Estado
      f_ols_dummy <- sprintf("y_log ~ dummy_real + %s | state_abbr", fixed_controls)
      m_ols_dummy <- tryCatch(
        feols(as.formula(f_ols_dummy), data = df_work, se = "hetero"),
        error = function(e) NULL
      )
      if (!is.null(m_ols_dummy)) {
        cf <- coef(m_ols_dummy)[["dummy_real"]]
        se_v <- se(m_ols_dummy)[["dummy_real"]]
        res_pers_dummy[[length(res_pers_dummy) + 1]] <- tibble(
          ano_tratamento = ano_trat, ano_outcome = ano_out, tipo_outcome = nome_tipo,
          metodo = "OLS Dummy (FE Estado)", coeficiente = cf, erro_padrao = se_v,
          f_stat_1estagio = NA_real_, n_obs = nobs(m_ols_dummy)
        )
      }

      # 5b. 2SLS Dummy IV com FE de Estado
      f_iv_dummy <- sprintf("y_log ~ %s | state_abbr | dummy_real ~ dummy_sint", fixed_controls)
      m_iv_dummy <- tryCatch(
        feols(as.formula(f_iv_dummy), data = df_work, se = "hetero"),
        error = function(e) NULL
      )
      if (!is.null(m_iv_dummy)) {
        cf <- coef(m_iv_dummy)[["fit_dummy_real"]]
        se_v <- se(m_iv_dummy)[["fit_dummy_real"]]
        f_stat <- tryCatch(fitstat(m_iv_dummy, "ivf")[[1]]$stat, error = function(e) NA_real_)
        res_pers_dummy[[length(res_pers_dummy) + 1]] <- tibble(
          ano_tratamento = ano_trat, ano_outcome = ano_out, tipo_outcome = nome_tipo,
          metodo = "2SLS Dummy IV", coeficiente = cf, erro_padrao = se_v,
          f_stat_1estagio = f_stat, n_obs = nobs(m_iv_dummy)
        )
      }
    }
  }
}

df_pers_dummy <- bind_rows(res_pers_dummy) |>
  mutate(
    ci_lower = coeficiente - 1.96 * erro_padrao,
    ci_upper = coeficiente + 1.96 * erro_padrao,
    p_valor = 2 * pt(abs(coeficiente / erro_padrao), df = n_obs - 10, lower.tail = FALSE)
  )
write_csv(df_pers_dummy, "03-resultados/csv/exercicio_dummy_persistencia.csv")
cat(sprintf("\n   ✓ Persistência Dummy: %d modelos salvos.\n\n", nrow(df_pers_dummy)))

# ==============================================================================
# PARTE C: EFEITOS MULTIDIMENSIONAIS (FIGURA 3) — MÉTODOS DUMMY
# ==============================================================================
cat("------------------------------------------------------------------------\n")
cat("PARTE C: Efeitos Multidimensionais com Dummy (Figura 3 análoga)\n")
cat("------------------------------------------------------------------------\n")

ano_trat_multi <- 1950
b_real_50 <- paste0("densidade_buffer_real_", ano_trat_multi)
b_sint_50 <- paste0("densidade_buffer_sintetica_", ano_trat_multi)
codes_pontas_50 <- pontas_por_ano |> filter(ano_corte == ano_trat_multi) |> pull(code_amc) |> unique()

df_multi <- base |>
  filter(!(code_amc %in% codes_pontas_50)) |>
  filter(is.finite(.data[[b_real_50]]), is.finite(.data[[b_sint_50]]),
         !is.na(state_abbr))

df_multi$dummy_real <- as.integer(df_multi[[b_real_50]] > 0)
df_multi$dummy_sint <- as.integer(df_multi[[b_sint_50]] > 0)

cat(sprintf("   Rede 1950: %d AMCs, %.1f%% expostas (real), %.1f%% expostas (sint)\n",
            nrow(df_multi), 100*mean(df_multi$dummy_real), 100*mean(df_multi$dummy_sint)))

multi_specs <- tribble(
  ~painel,   ~categoria,           ~prefixo,          ~anos,                                      ~needs_log,
  "Panel A", "Agriculture",        "pibag",           c(1970, 1980, 1990, 1996, 2000, 2010, 2020), TRUE,
  "Panel A", "Industry",           "pibi",            c(1970, 1980, 1990, 1996, 2000, 2010, 2020), TRUE,
  "Panel A", "Services",           "pibse",           c(1970, 1980, 1990, 1996, 2000, 2010, 2020), TRUE,
  "Panel B", "General HDI",        "adh_idhm",        c(1991, 2000, 2010),                        FALSE,
  "Panel B", "Income HDI",         "adh_idhm_r",      c(1991, 2000, 2010),                        FALSE,
  "Panel B", "Urbanization Rate",  "tx_urbanizacao",  c(1991, 2000, 2010),                        FALSE
)

res_multi_dummy <- list()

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

    # 5a. OLS Dummy
    f_ols <- sprintf("y_var ~ dummy_real + %s | state_abbr", fixed_controls)
    m_ols <- tryCatch(feols(as.formula(f_ols), data = df_w, se = "hetero"), error = function(e) NULL)
    if (!is.null(m_ols)) {
      cf <- coef(m_ols)[["dummy_real"]]
      se_v <- se(m_ols)[["dummy_real"]]
      res_multi_dummy[[length(res_multi_dummy) + 1]] <- tibble(
        painel = pnl, categoria = cat_nome, ano_outcome = ano_out,
        metodo = "OLS Dummy (FE Estado)", coeficiente = cf, erro_padrao = se_v,
        f_stat_1estagio = NA_real_, n_obs = nobs(m_ols)
      )
    }

    # 5b. 2SLS Dummy IV
    f_iv <- sprintf("y_var ~ %s | state_abbr | dummy_real ~ dummy_sint", fixed_controls)
    m_iv <- tryCatch(feols(as.formula(f_iv), data = df_w, se = "hetero"), error = function(e) NULL)
    if (!is.null(m_iv)) {
      cf <- coef(m_iv)[["fit_dummy_real"]]
      se_v <- se(m_iv)[["fit_dummy_real"]]
      f_stat <- tryCatch(fitstat(m_iv, "ivf")[[1]]$stat, error = function(e) NA_real_)
      res_multi_dummy[[length(res_multi_dummy) + 1]] <- tibble(
        painel = pnl, categoria = cat_nome, ano_outcome = ano_out,
        metodo = "2SLS Dummy IV", coeficiente = cf, erro_padrao = se_v,
        f_stat_1estagio = f_stat, n_obs = nobs(m_iv)
      )
    }
  }
}

df_multi_dummy <- bind_rows(res_multi_dummy) |>
  mutate(
    ci_lower = coeficiente - 1.96 * erro_padrao,
    ci_upper = coeficiente + 1.96 * erro_padrao,
    p_valor = 2 * pt(abs(coeficiente / erro_padrao), df = n_obs - 10, lower.tail = FALSE)
  )
write_csv(df_multi_dummy, "03-resultados/csv/exercicio_dummy_multidimensional.csv")
cat(sprintf("\n   ✓ Multidimensional Dummy: %d modelos salvos.\n\n", nrow(df_multi_dummy)))

cat("✅ ESTIMAÇÕES DUMMY CONCLUÍDAS COM SUCESSO!\n")
