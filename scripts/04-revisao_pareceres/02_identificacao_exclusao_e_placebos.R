# ==============================================================================
# MODULO 2 - SCRIPT 02: IDENTIFICACAO STEPWISE, MULE ROADS 1872 E PLACEBOS
# Revisao Metodologica (Pareceres) - Ferrovias Nordeste
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(fixest)
  library(ggplot2)
})

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

cat("=== INICIANDO MODULO 2 (02_identificacao_exclusao_e_placebos.R) ===\n")

out_dir <- "03-resultados/revisao_pareceres/modulo2"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------------------------
# 1. CARREGAR BASES E PREPARAR POLINOMIOS ESPACIAIS PADRONIZADOS
# ------------------------------------------------------------------------------
b1 <- readRDS("01-dados/processados/revisao_pareceres/base_mun2010_ne.rds") |>
  mutate(
    lat_z = as.numeric(scale(latitude)),
    lon_z = as.numeric(scale(longitude)),
    lat_z2 = lat_z^2,
    lon_z2 = lon_z^2,
    lat_lon_z = lat_z * lon_z
  )

b3 <- readRDS("01-dados/processados/revisao_pareceres/base_amc1872_placebo_ne.rds") |>
  mutate(
    lat_z = as.numeric(scale(latitude)),
    lon_z = as.numeric(scale(longitude)),
    lat_z2 = lat_z^2,
    lon_z2 = lon_z^2,
    lat_lon_z = lat_z * lon_z
  )

ctrl_geo_mun <- paste(
  "log_rug_median", "log_elev_median", "log_prec_median", "log_temp_median",
  "log_area", "log_dist_to_river", "log_dist_to_coast",
  "lat_z", "lon_z", "lat_z2", "lon_z2", "lat_lon_z", "semiarido_2022",
  sep = " + "
)

ctrl_geo_72 <- paste(
  "log_rug_median", "log_elev_median", "log_prec_median", "log_temp_median",
  "log_area", "log_dist_to_river", "log_dist_to_coast",
  "lat_z", "lon_z", "lat_z2", "lon_z2", "lat_lon_z",
  sep = " + "
)

extrair_vars_formula <- function(rhs) {
  if (rhs == "1") return(character(0))
  trimws(unlist(strsplit(rhs, "\\+")))
}

filtrar_amostra_comum <- function(df, vars_req) {
  vars_req <- unique(vars_req[vars_req %in% names(df)])
  keep <- rep(TRUE, nrow(df))
  for (v in vars_req) {
    x <- df[[v]]
    if (is.numeric(x)) {
      keep <- keep & is.finite(x)
    } else {
      keep <- keep & !is.na(x)
    }
  }
  df[keep, , drop = FALSE]
}

extrair_coef_seguro <- function(ct, cand_names) {
  for (nm in cand_names) {
    if (nm %in% rownames(ct)) {
      return(list(est = ct[nm, 1], se = ct[nm, 2], t = ct[nm, 3], p = ct[nm, 4]))
    }
  }
  list(est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_)
}

rodar_bloco_2sls_mun <- function(df, endo_var, inst_var, outcome_var, rhs_ctrl,
                                 ano_corte, spec_name, extra_tag = NA_character_) {
  ctrl_vars <- extrair_vars_formula(rhs_ctrl)
  vars_req <- c(outcome_var, endo_var, inst_var, "code_state", "CODAMC1872_1997", ctrl_vars)
  df_sub <- filtrar_amostra_comum(df, vars_req)

  if (nrow(df_sub) < 30 || var(df_sub[[inst_var]]) == 0 || var(df_sub[[endo_var]]) == 0) {
    return(NULL)
  }

  # 1) First Stage
  f_fs <- as.formula(sprintf("%s ~ %s + %s | code_state", endo_var, inst_var, rhs_ctrl))
  m_fs <- feols(f_fs, data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
  ct_fs <- summary(m_fs)$coeftable
  c_fs <- extrair_coef_seguro(ct_fs, inst_var)
  f_kp <- (c_fs$est / c_fs$se)^2

  # 2) Reduced Form
  f_rf <- as.formula(sprintf("%s ~ %s + %s | code_state", outcome_var, inst_var, rhs_ctrl))
  m_rf <- feols(f_rf, data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
  ct_rf <- summary(m_rf)$coeftable
  c_rf <- extrair_coef_seguro(ct_rf, inst_var)

  # 3) OLS
  f_ols <- as.formula(sprintf("%s ~ %s + %s | code_state", outcome_var, endo_var, rhs_ctrl))
  m_ols <- feols(f_ols, data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
  ct_ols <- summary(m_ols)$coeftable
  c_ols <- extrair_coef_seguro(ct_ols, endo_var)

  # 4) 2SLS
  f_iv <- as.formula(sprintf("%s ~ %s | code_state | %s ~ %s", outcome_var, rhs_ctrl, endo_var, inst_var))
  m_iv <- feols(f_iv, data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
  ct_iv <- summary(m_iv)$coeftable
  c_iv <- extrair_coef_seguro(ct_iv, c(paste0("fit_", endo_var), endo_var))

  c_mule <- extrair_coef_seguro(ct_iv, "tritimedensity")
  c_cent <- extrair_coef_seguro(ct_iv, "centrality")

  tibble(
    ano_corte     = ano_corte,
    spec          = spec_name,
    detalhe       = extra_tag,
    outcome       = outcome_var,
    endo_var      = endo_var,
    inst_var      = inst_var,
    n_obs         = nobs(m_iv),
    n_clusters    = n_distinct(df_sub$CODAMC1872_1997),
    fs_coef       = c_fs$est,
    fs_se         = c_fs$se,
    fs_pval       = c_fs$p,
    fs_fstat_kp   = f_kp,
    rf_coef       = c_rf$est,
    rf_se         = c_rf$se,
    rf_pval       = c_rf$p,
    ols_coef      = c_ols$est,
    ols_se        = c_ols$se,
    ols_pval      = c_ols$p,
    iv_coef       = c_iv$est,
    iv_se         = c_iv$se,
    iv_pval       = c_iv$p,
    iv_ci_low     = c_iv$est - 1.96 * c_iv$se,
    iv_ci_high    = c_iv$est + 1.96 * c_iv$se,
    mule_iv_coef  = c_mule$est,
    mule_iv_se    = c_mule$se,
    mule_iv_pval  = c_mule$p,
    cent_iv_coef  = c_cent$est,
    cent_iv_se    = c_cent$se,
    cent_iv_pval  = c_cent$p
  )
}

# ==============================================================================
# 2. BLOCO A: STEPWISE DA IDENTIFICACAO EM MUNICIPIOS 2010 (1920 & 1950)
# ==============================================================================
cat("\n--- Bloco A: Decomposicao Stepwise em Municipios 2010 ---\n")

outcomes_bloco_a <- c(
  "ln_popden_2010", "ln_pib_2010", "ln_pib_pc_2010", "log_lights_median",
  "tx_urb_2010", "adh_idhm_2010", "adh_idhm_r_2010",
  "ln_pibi_2010", "ln_pibse_2010", "ln_pibag_2010", "ln_pib_2021", "ln_pop_2022"
)

res_bloco_a <- list()

for (yr in c(1920L, 1950L)) {
  endo_v <- paste0("dens_real_5km_", yr)
  inst_v <- paste0("dens_sint_5km_", yr)

  specs_a <- list(
    list(nome = "S1_SemPontas_FE",            df = b1 |> filter(.data[[paste0("is_ponta_", yr)]] == 0L),                  rhs = "1"),
    list(nome = "S2_SemPontas_Geo",           df = b1 |> filter(.data[[paste0("is_ponta_", yr)]] == 0L),                  rhs = ctrl_geo_mun),
    list(nome = "S3_SemTodosNos_Geo",         df = b1 |> filter(.data[[paste0("is_any_rail_node_", yr)]] == 0L),          rhs = ctrl_geo_mun),
    list(nome = "S4_Limpa_SemSedes72_Geo",    df = b1 |> filter(.data[[paste0("exclude_nodes_and_seats72_", yr)]] == 0L), rhs = ctrl_geo_mun),
    list(nome = "S5_Limpa_Centralidade",      df = b1 |> filter(.data[[paste0("exclude_nodes_and_seats72_", yr)]] == 0L), rhs = paste(ctrl_geo_mun, "centrality", sep = " + ")),
    list(nome = "S6_Limpa_Completa_MuleRoads",df = b1 |> filter(.data[[paste0("exclude_nodes_and_seats72_", yr)]] == 0L), rhs = paste(ctrl_geo_mun, "centrality", "tritimedensity", sep = " + ")),
    list(nome = "S7_VizinhosCorredor_Completa",df = b1 |> filter(.data[[paste0("exclude_nodes_and_seats72_", yr)]] == 0L, .data[[paste0("rail_sint_neighbor_", yr)]] == 1L),
                                                                                                                           rhs = paste(ctrl_geo_mun, "centrality", "tritimedensity", sep = " + "))
  )

  for (sp in specs_a) {
    for (outc in outcomes_bloco_a) {
      r <- rodar_bloco_2sls_mun(sp$df, endo_v, inst_v, outc, sp$rhs, yr, sp$nome, "Baseline_5km")
      if (!is.null(r)) res_bloco_a[[length(res_bloco_a) + 1L]] <- r
    }
  }
}

tab_a <- bind_rows(res_bloco_a)
write_csv(tab_a, file.path(out_dir, "01_stepwise_mun2010.csv"))
cat(sprintf("✓ Bloco A salvo: %d estimacoes em 01_stepwise_mun2010.csv\n", nrow(tab_a)))

# ==============================================================================
# 3. BLOCO B: ROBUSTEZ NA ESPECIFICACAO COMPLETA (S6)
# ==============================================================================
cat("\n--- Bloco B: Robustez (raios 10km/20km, pos-1872 e 1958) ---\n")

outcomes_bloco_b <- c(
  "ln_popden_2010", "ln_pib_2010", "ln_pib_pc_2010", "log_lights_median",
  "tx_urb_2010", "adh_idhm_2010", "ln_pibi_2010"
)
rhs_s6 <- paste(ctrl_geo_mun, "centrality", "tritimedensity", sep = " + ")

configs_b <- list(
  list(yr = 1920L, nome = "R_10km_1920",    endo = "dens_real_10km_1920",       inst = "dens_sint_10km_1920",       df = b1 |> filter(exclude_nodes_and_seats72_1920 == 0L)),
  list(yr = 1950L, nome = "R_10km_1950",    endo = "dens_real_10km_1950",       inst = "dens_sint_10km_1950",       df = b1 |> filter(exclude_nodes_and_seats72_1950 == 0L)),
  list(yr = 1920L, nome = "R_20km_1920",    endo = "dens_real_20km_1920",       inst = "dens_sint_20km_1920",       df = b1 |> filter(exclude_nodes_and_seats72_1920 == 0L)),
  list(yr = 1950L, nome = "R_20km_1950",    endo = "dens_real_20km_1950",       inst = "dens_sint_20km_1950",       df = b1 |> filter(exclude_nodes_and_seats72_1950 == 0L)),
  list(yr = 1920L, nome = "R_Post72_1920",  endo = "dens_real_post72_5km_1920", inst = "dens_sint_post72_5km_1920", df = b1 |> filter(exclude_nodes_and_seats72_1920 == 0L, dens_real_5km_1872 == 0)),
  list(yr = 1950L, nome = "R_Post72_1950",  endo = "dens_real_post72_5km_1950", inst = "dens_sint_post72_5km_1950", df = b1 |> filter(exclude_nodes_and_seats72_1950 == 0L, dens_real_5km_1872 == 0)),
  list(yr = 1958L, nome = "R_5km_1958",     endo = "dens_real_5km_1958",        inst = "dens_sint_5km_1958",        df = b1 |> filter(exclude_nodes_and_seats72_1958 == 0L))
)

res_bloco_b <- list()
for (cf in configs_b) {
  for (outc in outcomes_bloco_b) {
    r <- rodar_bloco_2sls_mun(cf$df, cf$endo, cf$inst, outc, rhs_s6, cf$yr, cf$nome, "S6_Completa")
    if (!is.null(r)) res_bloco_b[[length(res_bloco_b) + 1L]] <- r
  }
}

tab_b <- bind_rows(res_bloco_b)
write_csv(tab_b, file.path(out_dir, "02_robustez_raios_post72_mun2010.csv"))
cat(sprintf("✓ Bloco B salvo: %d estimacoes em 02_robustez_raios_post72_mun2010.csv\n", nrow(tab_b)))

# ==============================================================================
# 4. BLOCO C: PLACEBOS ESPACIAIS (LCPs 1872 NAO CONECTADOS POR TRILHOS)
# ==============================================================================
cat("\n--- Bloco C: Placebos Espaciais de LCP sem Trilhos ---\n")

df_no_rail <- b1 |> filter(exclude_nodes_and_seats72_1950 == 0L, dens_real_5km_1950 == 0)
outcomes_bloco_c <- c("ln_popden_2010", "ln_pib_2010", "ln_pib_pc_2010", "log_lights_median", "tx_urb_2010", "adh_idhm_2010")

placebo_defs <- list(
  list(nome = "LCP1872_Puro_SemTrilho_SemTropa", var = "lcp1872_puro_sem_trilho_sem_tropa_1950_5km",
       df = df_no_rail |> filter(tritimedensity == 0), rhs3 = paste(ctrl_geo_mun, "centrality", sep = " + ")),
  list(nome = "LCP1872_SemTrilho_Todos",          var = "lcp1872_sem_trilho_1950_5km",
       df = df_no_rail,                               rhs3 = paste(ctrl_geo_mun, "centrality", "tritimedensity", sep = " + ")),
  list(nome = "OBG_FakeTimeDensity",              var = "faketimedensity",
       df = df_no_rail |> filter(tritimedensity == 0), rhs3 = paste(ctrl_geo_mun, "centrality", sep = " + "))
)

res_bloco_c <- list()
for (pd in placebo_defs) {
  espec_p <- list(
    list(estagio = "P1_Apenas_FE_UF", rhs = "1"),
    list(estagio = "P2_Geo",          rhs = ctrl_geo_mun),
    list(estagio = "P3_Completa",     rhs = pd$rhs3)
  )
  for (ep in espec_p) {
    for (outc in outcomes_bloco_c) {
      ctrl_vars <- extrair_vars_formula(ep$rhs)
      df_sub <- filtrar_amostra_comum(pd$df, c(outc, pd$var, "code_state", "CODAMC1872_1997", ctrl_vars))
      if (nrow(df_sub) < 30 || var(df_sub[[pd$var]]) == 0) next
      fml <- as.formula(sprintf("%s ~ %s + %s | code_state", outc, pd$var, ep$rhs))
      mod <- feols(fml, data = df_sub, cluster = ~CODAMC1872_1997, warn = FALSE, notes = FALSE)
      ct <- summary(mod)$coeftable
      cc <- extrair_coef_seguro(ct, pd$var)
      res_bloco_c[[length(res_bloco_c) + 1L]] <- tibble(
        placebo_tipo = pd$nome,
        variavel     = pd$var,
        especificacao = ep$estagio,
        outcome      = outc,
        n_obs        = nobs(mod),
        n_clusters   = n_distinct(df_sub$CODAMC1872_1997),
        coef         = cc$est,
        se           = cc$se,
        pval         = cc$p,
        ci_low       = cc$est - 1.96 * cc$se,
        ci_high      = cc$est + 1.96 * cc$se
      )
    }
  }
}

tab_c <- bind_rows(res_bloco_c)
write_csv(tab_c, file.path(out_dir, "03_placebos_espaciais_lcp_sem_trilho.csv"))
cat(sprintf("✓ Bloco C salvo: %d estimacoes em 03_placebos_espaciais_lcp_sem_trilho.csv\n", nrow(tab_c)))

# ==============================================================================
# 5. BLOCO D: PLACEBO TEMPORAL PRE-FERROVIA EM 1872 (BASE AMC 1872)
# ==============================================================================
cat("\n--- Bloco D: Placebo Temporal Pre-Ferrovia em 1872 (AMC 1872) ---\n")

b3_clean <- b3 |> filter(had_rail_1872 == 0L, is.finite(log_popden72))

rodar_bloco_d <- function(df, ano_corte, outcome_var, spec_name, rhs_ctrl, tipo_teste) {
  endo_v <- paste0("dens_real_post72_5km_", ano_corte)
  inst_v <- paste0("dens_sint_post72_5km_", ano_corte)
  ctrl_vars <- extrair_vars_formula(rhs_ctrl)
  df_sub <- filtrar_amostra_comum(df, c(outcome_var, endo_v, inst_v, "code_state", "latitude", "longitude", ctrl_vars))
  if (nrow(df_sub) < 30 || var(df_sub[[inst_v]]) == 0) return(NULL)

  # First stage
  m_fs <- feols(as.formula(sprintf("%s ~ %s + %s | code_state", endo_v, inst_v, rhs_ctrl)),
                data = df_sub, warn = FALSE, notes = FALSE)
  c_fs_h <- extrair_coef_seguro(summary(m_fs, se = "hetero")$coeftable, inst_v)
  c_fs_c <- extrair_coef_seguro(summary(m_fs, vcov = vcov_conley(m_fs, lat = "latitude", lon = "longitude", cutoff = 150))$coeftable, inst_v)

  # Reduced form
  m_rf <- feols(as.formula(sprintf("%s ~ %s + %s | code_state", outcome_var, inst_v, rhs_ctrl)),
                data = df_sub, warn = FALSE, notes = FALSE)
  c_rf_h <- extrair_coef_seguro(summary(m_rf, se = "hetero")$coeftable, inst_v)
  c_rf_c <- extrair_coef_seguro(summary(m_rf, vcov = vcov_conley(m_rf, lat = "latitude", lon = "longitude", cutoff = 150))$coeftable, inst_v)

  # 2SLS
  m_iv <- feols(as.formula(sprintf("%s ~ %s | code_state | %s ~ %s", outcome_var, rhs_ctrl, endo_v, inst_v)),
                data = df_sub, warn = FALSE, notes = FALSE)
  c_iv_h <- extrair_coef_seguro(summary(m_iv, se = "hetero")$coeftable, c(paste0("fit_", endo_v), endo_v))
  c_iv_c <- extrair_coef_seguro(summary(m_iv, vcov = vcov_conley(m_iv, lat = "latitude", lon = "longitude", cutoff = 150))$coeftable,
                                c(paste0("fit_", endo_v), endo_v))

  tibble(
    tipo_teste     = tipo_teste,
    ano_corte      = ano_corte,
    spec           = spec_name,
    outcome        = outcome_var,
    n_obs          = nobs(m_iv),
    fs_coef        = c_fs_h$est,
    fs_f_hetero    = (c_fs_h$est / c_fs_h$se)^2,
    fs_f_conley150 = (c_fs_c$est / c_fs_c$se)^2,
    rf_coef        = c_rf_h$est,
    rf_se_hetero   = c_rf_h$se,
    rf_pval_hetero = c_rf_h$p,
    rf_se_conley150 = c_rf_c$se,
    rf_pval_conley150 = c_rf_c$p,
    iv_coef        = c_iv_h$est,
    iv_se_hetero   = c_iv_h$se,
    iv_pval_hetero = c_iv_h$p,
    iv_se_conley150 = c_iv_c$se,
    iv_pval_conley150 = c_iv_c$p
  )
}

res_bloco_d <- list()
specs_d <- list(
  list(nome = "T1_Apenas_FE_UF",       rhs = "1"),
  list(nome = "T2_Geo",                rhs = ctrl_geo_72),
  list(nome = "T3_Geo_Centralidade",   rhs = paste(ctrl_geo_72, "centrality_w", sep = " + ")),
  list(nome = "T4_Completa_MuleRoads", rhs = paste(ctrl_geo_72, "centrality_w", "tritimedensity_w", sep = " + "))
)

# Parte D.1: Stepwise do placebo 1872
for (yr in c(1920L, 1950L)) {
  for (sp in specs_d) {
    r <- rodar_bloco_d(b3_clean, yr, "log_popden72", sp$nome, sp$rhs, "Placebo_1872_Stepwise")
    if (!is.null(r)) res_bloco_d[[length(res_bloco_d) + 1L]] <- r
  }
}

# Parte D.2: Comparacao 1872 vs 1920 vs 1950 vs 2010 (especificacao completa T4, com e sem controle log_popden72)
rhs_t4 <- paste(ctrl_geo_72, "centrality_w", "tritimedensity_w", sep = " + ")
rhs_t4_ctrl72 <- paste(rhs_t4, "log_popden72", sep = " + ")

for (yr in c(1920L, 1950L)) {
  for (outc in c("log_popden20", "log_popden50", "log_popden10")) {
    r_sem <- rodar_bloco_d(b3_clean, yr, outc, "T4_SemCtrl1872", rhs_t4, "Trajetoria_AMC1872")
    r_com <- rodar_bloco_d(b3_clean, yr, outc, "T4_ComCtrl1872", rhs_t4_ctrl72, "Trajetoria_AMC1872")
    if (!is.null(r_sem)) res_bloco_d[[length(res_bloco_d) + 1L]] <- r_sem
    if (!is.null(r_com)) res_bloco_d[[length(res_bloco_d) + 1L]] <- r_com
  }
}

tab_d <- bind_rows(res_bloco_d)
write_csv(tab_d, file.path(out_dir, "04_placebo_temporal_1872.csv"))
cat(sprintf("✓ Bloco D salvo: %d estimacoes em 04_placebo_temporal_1872.csv\n", nrow(tab_d)))

# ==============================================================================
# 6. BLOCO E: GRAFICOS DIAGNOSTICOS DO MODULO 2
# ==============================================================================
cat("\n--- Bloco E: Gerando graficos diagnosticos ---\n")

# Figura 1: Stepwise Coefplot (S2 a S7)
df_fig1 <- tab_a |>
  filter(
    spec != "S1_SemPontas_FE",
    outcome %in% c("ln_popden_2010", "ln_pib_2010", "ln_pib_pc_2010",
                   "log_lights_median", "tx_urb_2010", "adh_idhm_2010")
  ) |>
  mutate(
    spec_lbl = factor(spec,
      levels = c("S2_SemPontas_Geo", "S3_SemTodosNos_Geo", "S4_Limpa_SemSedes72_Geo",
                 "S5_Limpa_Centralidade", "S6_Limpa_Completa_MuleRoads", "S7_VizinhosCorredor_Completa"),
      labels = c("S2: Sem pontas\n+ Geo", "S3: Sem nos\n+ Geo", "S4: Sem sedes72\ne nos + Geo",
                 "S5: + Centralidade", "S6: + Mule Roads\n(Principal)", "S7: Vizinhos\ncorredor")
    ),
    outcome_lbl = factor(outcome,
      levels = c("ln_popden_2010", "ln_pib_2010", "ln_pib_pc_2010",
                 "log_lights_median", "tx_urb_2010", "adh_idhm_2010"),
      labels = c("Log Dens. Pop. (2010)", "Log PIB (2010)", "Log PIB per capita (2010)",
                 "Log Luzes Noturnas", "Taxa Urbanizacao (2010)", "IDHM (2010)")
    ),
    Corte = factor(ano_corte)
  )

p1 <- ggplot(df_fig1, aes(x = spec_lbl, y = iv_coef, color = Corte, group = Corte)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45", linewidth = 0.5) +
  geom_errorbar(aes(ymin = iv_ci_low, ymax = iv_ci_high),
                width = 0.18, position = position_dodge(width = 0.4), linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.4), size = 2.2) +
  facet_wrap(~outcome_lbl, scales = "free_y", ncol = 2) +
  scale_color_manual(values = c("1920" = "#1b4f72", "1950" = "#b03a2e")) +
  labs(
    title = "Sensibilidade do Efeito 2SLS (Municipios 2010, cluster AMC 1872)",
    subtitle = "Evolucao stepwise de S2 (apenas pontas removidas) ate S6/S7 (sem sedes 1872, sem nos, centralidade e mule roads 1872)",
    x = NULL, y = "Coeficiente 2SLS e IC 95%"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    axis.text.x = element_text(angle = 25, hjust = 1, size = 8),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold")
  )

ggsave(file.path(out_dir, "fig_mod2_stepwise_coefplot.png"), p1, width = 10.5, height = 8.5, dpi = 300, bg = "white")

# Figura 2: Colapso do vies nos Placebos (LCP sem trilho e 1872)
df_p_esp <- tab_c |>
  filter(outcome %in% c("ln_popden_2010", "log_lights_median", "ln_pib_pc_2010")) |>
  mutate(
    painel = "A. Placebo Espacial: LCPs sem Trilhos (Mun. 2010)",
    grupo  = paste0(placebo_tipo, "\n(", outcome, ")"),
    estagio = factor(especificacao,
      levels = c("P1_Apenas_FE_UF", "P2_Geo", "P3_Completa"),
      labels = c("1. Bruto (FE UF)", "2. + Geografia", "3. + Centralidade / Mule")
    ),
    est = coef, lo = ci_low, hi = ci_high
  ) |>
  select(painel, grupo, estagio, est, lo, hi)

df_p_tmp <- tab_d |>
  filter(tipo_teste == "Placebo_1872_Stepwise") |>
  mutate(
    painel = "B. Placebo Temporal: Dens. Pop. 1872 (AMC 1872)",
    grupo  = paste0("LCP Pos-1872 -> ", ano_corte),
    estagio = factor(spec,
      levels = c("T1_Apenas_FE_UF", "T2_Geo", "T3_Geo_Centralidade", "T4_Completa_MuleRoads"),
      labels = c("1. Bruto (FE UF)", "2. + Geografia", "3. + Centralidade", "4. + Mule Roads")
    ),
    est = rf_coef,
    lo  = rf_coef - 1.96 * rf_se_conley150,
    hi  = rf_coef + 1.96 * rf_se_conley150
  ) |>
  select(painel, grupo, estagio, est, lo, hi)

p_esp <- ggplot(df_p_esp, aes(x = estagio, y = est, color = grupo, group = grupo)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15, position = position_dodge(width = 0.5)) +
  geom_point(position = position_dodge(width = 0.5), size = 2) +
  labs(title = "A. Placebo Espacial: LCPs sem Trilho (Mun. 2010)", x = NULL, y = "Coeficiente Forma Reduzida / OLS", color = NULL) +
  theme_minimal(base_size = 9.5) +
  theme(axis.text.x = element_text(angle = 18, hjust = 1), legend.position = "bottom", legend.text = element_text(size = 7)) +
  guides(color = guide_legend(ncol = 2))

p_tmp <- ggplot(df_p_tmp, aes(x = estagio, y = est, color = grupo, group = grupo)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15, position = position_dodge(width = 0.35)) +
  geom_point(position = position_dodge(width = 0.35), size = 2.3) +
  labs(title = "B. Placebo Temporal: Pop. 1872 (AMC 1872, Conley 150km)", x = NULL, y = "Coeficiente Forma Reduzida (LCP -> Pop 1872)", color = NULL) +
  theme_minimal(base_size = 9.5) +
  theme(axis.text.x = element_text(angle = 18, hjust = 1), legend.position = "bottom")

p2 <- gridExtra::grid.arrange(p_esp, p_tmp, ncol = 2)
ggsave(file.path(out_dir, "fig_mod2_placebos_colapso_vies.png"), p2, width = 12, height = 5.5, dpi = 300, bg = "white")

cat("\n=== RESUMO RAPIDO NO CONSOLE ===\n")
cat("\n[1] Primeiro estagio e principais outcomes (S4 vs S5 vs S6 vs S7):\n")
print(as.data.frame(
  tab_a |>
    filter(
      spec %in% c("S2_SemPontas_Geo", "S4_Limpa_SemSedes72_Geo", "S5_Limpa_Centralidade",
                  "S6_Limpa_Completa_MuleRoads", "S7_VizinhosCorredor_Completa"),
      outcome %in% c("ln_popden_2010", "ln_pib_2010", "ln_pib_pc_2010", "log_lights_median", "tx_urb_2010", "adh_idhm_2010")
    ) |>
    select(ano_corte, spec, outcome, n_obs, n_clusters, fs_fstat_kp, iv_coef, iv_se, iv_pval) |>
    mutate(across(c(fs_fstat_kp, iv_coef, iv_se, iv_pval), ~ round(.x, 4)))
))

cat("\n[2] Placebo Temporal em 1872 (AMC 1872):\n")
print(as.data.frame(
  tab_d |>
    filter(tipo_teste == "Placebo_1872_Stepwise") |>
    select(ano_corte, spec, n_obs, fs_f_conley150, rf_coef, rf_se_conley150, rf_pval_conley150, iv_coef, iv_se_conley150, iv_pval_conley150) |>
    mutate(across(where(is.numeric), ~ round(.x, 4)))
))

cat("\n=== MODULO 2 CONCLUIDO ===\n")
