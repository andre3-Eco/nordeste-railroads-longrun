# ==============================================================================
# MODULO 5 - SCRIPT 05: MECANISMOS (1920), DINAMICA (1872-2023) E MEDIACAO CAUSAL
# - Parte A: Adocao tecnologica e estrutura produtiva no Censo de 1920
# - Parte B: Dinamica censo a censo (1872-2010 em AMC72; 1920-2023 em AMC20) e rodovias
# - Parte C: Mediacao causal formal via Sequential g-estimation (Acharya, Blackwell & Sen 2016)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(fixest)
  library(ggplot2)
  library(patchwork)
})

set.seed(20261208L)
setwd("C:/Users/André Elias/Documents/Pesquisa (Ferrovias)")

proc_dir <- "01-dados/processados/revisao_pareceres"
out_dir  <- "03-resultados/revisao_pareceres/modulo5"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cat("=== INICIANDO MODULO 5 (05_mecanismos_dinamica_e_mediacao.R) ===\n")
t_start <- proc.time()

# ------------------------------------------------------------------------------
# 1. CARREGAR BASES E CONSTRUIR CROSSWALKS EXATOS (MUN2010 -> AMC1920 e AMC1872)
# ------------------------------------------------------------------------------
cat("\n1. Carregando bases e enriquecendo AMCs de 1920 e 1872...\n")

b1 <- readRDS(file.path(proc_dir, "base_mun2010_ne.rds"))
mu <- readRDS(file.path(proc_dir, "mu_rail_borusyak_hull_mun2010.rds"))
b1 <- b1 |> left_join(mu, by = "code_muni")

a20_raw <- readRDS(file.path(proc_dir, "base_amc1920_painel_ne.rds"))
a72_raw <- readRDS(file.path(proc_dir, "base_amc1872_placebo_ne.rds"))
ma_amc  <- readRDS("01-dados/processados/base_acesso_mercado_amcs.rds")

# Crosswalk municipio 2010 -> AMC 1920
cw_rows <- lapply(seq_len(nrow(a20_raw)), function(i) {
  ms <- as.integer(trimws(unlist(strsplit(as.character(a20_raw$list_code_muni_2010[i]), ","))))
  data.frame(code_amc = a20_raw$code_amc[i], code_muni = ms, stringsAsFactors = FALSE)
})
cw20 <- bind_rows(cw_rows) |>
  left_join(b1, by = "code_muni")

agg_amc20 <- cw20 |>
  group_by(code_amc) |>
  summarise(
    n_mun_2010             = n(),
    dens_real_10km_1920    = weighted.mean(dens_real_10km_1920, area_mun_km2, na.rm = TRUE),
    dens_sint_10km_1920    = weighted.mean(dens_sint_10km_1920, area_mun_km2, na.rm = TRUE),
    dens_real_10km_1950    = weighted.mean(dens_real_10km_1950, area_mun_km2, na.rm = TRUE),
    dens_sint_10km_1950    = weighted.mean(dens_sint_10km_1950, area_mun_km2, na.rm = TRUE),
    mu_rail_5km_1920       = weighted.mean(mu_rail_5km_1920,  area_mun_km2, na.rm = TRUE),
    mu_rail_5km_1950       = weighted.mean(mu_rail_5km_1950,  area_mun_km2, na.rm = TRUE),
    mu_rail_10km_1920      = weighted.mean(mu_rail_10km_1920, area_mun_km2, na.rm = TRUE),
    mu_rail_10km_1950      = weighted.mean(mu_rail_10km_1950, area_mun_km2, na.rm = TRUE),
    has_seat72_any         = as.integer(any(hasSeat72_int == 1L, na.rm = TRUE)),
    share_area_seat72      = sum(area_mun_km2 * (hasSeat72_int == 1L), na.rm = TRUE) / sum(area_mun_km2, na.rm = TRUE),
    amc72_dom              = CODAMC1872_1997[which.max(area_mun_km2)],
    log_lights_median_w    = weighted.mean(log_lights_median, area_mun_km2, na.rm = TRUE),
    .groups = "drop"
  )

a20 <- a20_raw |>
  left_join(agg_amc20, by = "code_amc") |>
  left_join(ma_amc, by = "code_amc") |>
  mutate(
    lat_z     = as.numeric(scale(lat_amc20)),
    lon_z     = as.numeric(scale(lon_amc20)),
    lat_z2    = lat_z^2,
    lon_z2    = lon_z^2,
    lat_lon_z = lat_z * lon_z,
    log_area  = log(area_amc20_km2),
    # Derivadas Censo 1920 (mecanismos tecnologicos)
    ihs_commaquinas_1920   = asinh(commaquinas),
    any_maquinas_1920      = ifelse(is.finite(commaquinas), as.numeric(commaquinas > 0), NA_real_),
    ihs_cominstruagra_1920 = asinh(cominstruagra),
    any_instru_1920        = ifelse(is.finite(cominstruagra), as.numeric(cominstruagra > 0), NA_real_),
    ihs_fabeofi_1920       = asinh(fabeofi),
    ihs_fabeofi_dens_1920  = asinh(1000 * fabeofi / area_amc20_km2),
    ihs_casaneg_1920       = asinh(casaneg),
    ihs_estab_1920         = asinh(numeroestabelecimento),
    ln_pib_pc_1920         = ifelse(pib_1920 > 0 & pop_total_1920 > 0, log(pib_1920 / pop_total_1920), NA_real_),
    ln_pib_pc_1939         = ifelse(pib_1939 > 0 & pop_total_1940 > 0, log(pib_1939 / pop_total_1940), NA_real_),
    ln_pib_pc_1949         = ifelse(pib_1949 > 0 & pop_total_1950 > 0, log(pib_1949 / pop_total_1950), NA_real_),
    ln_pib_pc_1959         = ifelse(pib_1959 > 0 & pop_total_1960 > 0, log(pib_1959 / pop_total_1960), NA_real_),
    ln_pib_pc_1970         = ifelse(pib_1970 > 0 & pop_total_1970 > 0, log(pib_1970 / pop_total_1970), NA_real_),
    ln_pib_pc_1980         = ifelse(pib_1980 > 0 & pop_total_1980 > 0, log(pib_1980 / pop_total_1980), NA_real_),
    ln_pib_pc_2000         = ifelse(pib_2000 > 0 & pop_total_2000 > 0, log(pib_2000 / pop_total_2000), NA_real_),
    ln_pib_pc_2010         = ifelse(pib_2010 > 0 & pop_total_2010 > 0, log(pib_2010 / pop_total_2010), NA_real_),
    ln_pib_pc_2021         = ifelse(pib_2021 > 0 & pop_total_2022 > 0, log(pib_2021 / pop_total_2022), NA_real_),
    # Padronizar alias para codigo de UF e coordenadas (para Conley no fixest)
    code_state = codigo_estado,
    latitude   = lat_amc20,
    longitude  = lon_amc20
  )

# Enriquecer AMC 1872 com buffers de 10 km e mu_rail_10km
agg_amc72 <- b1 |>
  group_by(CODAMC1872_1997) |>
  summarise(
    dens_real_10km_1920 = weighted.mean(dens_real_10km_1920, area_mun_km2, na.rm = TRUE),
    dens_sint_10km_1920 = weighted.mean(dens_sint_10km_1920, area_mun_km2, na.rm = TRUE),
    dens_real_10km_1950 = weighted.mean(dens_real_10km_1950, area_mun_km2, na.rm = TRUE),
    dens_sint_10km_1950 = weighted.mean(dens_sint_10km_1950, area_mun_km2, na.rm = TRUE),
    mu_rail_5km_1920    = weighted.mean(mu_rail_5km_1920,    area_mun_km2, na.rm = TRUE),
    mu_rail_5km_1950    = weighted.mean(mu_rail_5km_1950,    area_mun_km2, na.rm = TRUE),
    mu_rail_10km_1920   = weighted.mean(mu_rail_10km_1920,   area_mun_km2, na.rm = TRUE),
    mu_rail_10km_1950   = weighted.mean(mu_rail_10km_1950,   area_mun_km2, na.rm = TRUE),
    .groups = "drop"
  )

a72 <- a72_raw |>
  left_join(agg_amc72, by = "CODAMC1872_1997") |>
  mutate(
    lat_z     = as.numeric(scale(latitude)),
    lon_z     = as.numeric(scale(longitude)),
    lat_z2    = lat_z^2,
    lon_z2    = lon_z^2,
    lat_lon_z = lat_z * lon_z
  )

cat(sprintf("   ✓ AMC 1920: %d linhas | match c/ b1=%d | has_seat72_any==0: %d\n",
            nrow(a20), sum(!is.na(a20$dens_sint_10km_1950)), sum(a20$has_seat72_any == 0)))
cat(sprintf("   ✓ AMC 1872: %d linhas | had_rail_1872==0: %d\n",
            nrow(a72), sum(a72$had_rail_1872 == 0L)))

# ------------------------------------------------------------------------------
# 2. FUNCOES ECONOMETRICAS PADRAO (FEOLS + CONLEY + ANDERSON-RUBIN + SEQ-G)
# ------------------------------------------------------------------------------
extrair_vars <- function(rhs) trimws(unlist(strsplit(rhs, "\\+")))

filtrar_comum <- function(df, vars_req) {
  vars_req <- unique(vars_req[vars_req %in% names(df)])
  keep <- rep(TRUE, nrow(df))
  for (v in vars_req) {
    x <- df[[v]]
    keep <- keep & if (is.numeric(x)) is.finite(x) else !is.na(x)
  }
  df[keep, , drop = FALSE]
}

extrair_coef <- function(ct, cands) {
  for (nm in cands) {
    if (nm %in% rownames(ct)) {
      return(list(est = unname(ct[nm, 1]), se = unname(ct[nm, 2]),
                  t = unname(ct[nm, 3]), p = unname(ct[nm, 4])))
    }
  }
  list(est = NA_real_, se = NA_real_, t = NA_real_, p = NA_real_)
}

resolver_quadratica_ic <- function(a, b, c) {
  disc <- b^2 - 4 * a * c
  if (abs(a) < 1e-14) {
    if (abs(b) < 1e-14) {
      if (c <= 0) return(list(tipo = "ilimitado", lo = -Inf, hi = Inf))
      return(list(tipo = "vazio", lo = NA_real_, hi = NA_real_))
    }
    x0 <- -c / b
    if (b > 0) return(list(tipo = "semi_inf", lo = -Inf, hi = x0))
    return(list(tipo = "semi_inf", lo = x0, hi = Inf))
  }
  if (a > 0) {
    if (disc < 0) return(list(tipo = "vazio", lo = NA_real_, hi = NA_real_))
    r1 <- (-b - sqrt(disc)) / (2 * a)
    r2 <- (-b + sqrt(disc)) / (2 * a)
    return(list(tipo = "fechado", lo = min(r1, r2), hi = max(r1, r2)))
  } else {
    if (disc <= 0) return(list(tipo = "ilimitado", lo = -Inf, hi = Inf))
    r1 <- (-b - sqrt(disc)) / (2 * a)
    r2 <- (-b + sqrt(disc)) / (2 * a)
    return(list(tipo = "disjunto", lo = min(r1, r2), hi = max(r1, r2)))
  }
}

calc_ar_cluster <- function(y_tilde, d_tilde, z_tilde, cl_idx, df_adj_cr1) {
  G <- max(cl_idx)
  A_g <- as.numeric(rowsum(z_tilde * y_tilde, cl_idx, reorder = TRUE))
  B_g <- as.numeric(rowsum(z_tilde * d_tilde, cl_idx, reorder = TRUE))
  SA  <- sum(A_g)
  SB  <- sum(B_g)
  t_ar0 <- abs(SA) / sqrt(df_adj_cr1 * sum(A_g^2))
  p_ar0 <- 2 * pt(-t_ar0, df = G - 1)
  crit2 <- qt(0.975, df = G - 1)^2
  a_q <- SB^2 - crit2 * df_adj_cr1 * sum(B_g^2)
  b_q <- -2 * SA * SB + 2 * crit2 * df_adj_cr1 * sum(A_g * B_g)
  c_q <- SA^2 - crit2 * df_adj_cr1 * sum(A_g^2)
  sol <- resolver_quadratica_ic(a_q, b_q, c_q)
  list(p0 = p_ar0, tipo = sol$tipo, lo = sol$lo, hi = sol$hi)
}

rodar_bloco_regressao <- function(df_in, outcome_v, endo_v, inst_v, rhs_str,
                                  fe_var = "code_state", cl_var = "amc72_dom") {
  vars_req <- c(outcome_v, endo_v, inst_v, fe_var, cl_var, "latitude", "longitude", extrair_vars(rhs_str))
  df_sub <- filtrar_comum(df_in, vars_req)
  N <- nrow(df_sub)
  G <- n_distinct(df_sub[[cl_var]])
  if (N < 40L || G < 10L) return(NULL)

  f_fs <- as.formula(sprintf("%s ~ %s + %s | %s", endo_v, inst_v, rhs_str, fe_var))
  f_rf <- as.formula(sprintf("%s ~ %s + %s | %s", outcome_v, inst_v, rhs_str, fe_var))
  f_iv <- as.formula(sprintf("%s ~ %s | %s | %s ~ %s", outcome_v, rhs_str, fe_var, endo_v, inst_v))

  cl_fml <- as.formula(paste0("~", cl_var))
  m_fs <- feols(f_fs, data = df_sub, cluster = cl_fml, warn = FALSE, notes = FALSE)
  m_rf <- feols(f_rf, data = df_sub, cluster = cl_fml, warn = FALSE, notes = FALSE)
  m_iv <- feols(f_iv, data = df_sub, cluster = cl_fml, warn = FALSE, notes = FALSE)

  c_fs    <- extrair_coef(summary(m_fs)$coeftable, inst_v)
  c_rf_cl <- extrair_coef(summary(m_rf)$coeftable, inst_v)
  c_rf_c150 <- extrair_coef(summary(m_rf, vcov = conley(cutoff = 150))$coeftable, inst_v)

  iv_nm <- c(paste0("fit_", endo_v), endo_v)
  c_iv_cl   <- extrair_coef(summary(m_iv)$coeftable, iv_nm)
  c_iv_c150 <- extrair_coef(summary(m_iv, vcov = conley(cutoff = 150))$coeftable, iv_nm)

  # FWL para Anderson-Rubin exato
  W <- model.matrix(as.formula(sprintf("~ %s + factor(%s)", rhs_str, fe_var)), data = df_sub)
  W_qr <- qr(W)
  y_t <- qr.resid(W_qr, df_sub[[outcome_v]])
  d_t <- qr.resid(W_qr, df_sub[[endo_v]])
  z_t <- qr.resid(W_qr, df_sub[[inst_v]])
  cl_vec <- as.integer(factor(df_sub[[cl_var]]))
  K_fwl <- W_qr$rank + 1L
  df_adj <- (G / (G - 1)) * ((N - 1) / (N - K_fwl))
  ar_cl <- calc_ar_cluster(y_t, d_t, z_t, cl_vec, df_adj)

  y_sd <- sd(df_sub[[outcome_v]], na.rm = TRUE)

  tibble(
    outcome = outcome_v, n_obs = N, n_clusters = G,
    outcome_mean = mean(df_sub[[outcome_v]], na.rm = TRUE),
    outcome_sd = y_sd,
    fs_coef = c_fs$est, fs_se_cl = c_fs$se, fs_fstat_kp = (c_fs$est / c_fs$se)^2,
    rf_coef = c_rf_cl$est, rf_se_cl = c_rf_cl$se, rf_p_cl = c_rf_cl$p,
    rf_se_con150 = c_rf_c150$se, rf_p_con150 = c_rf_c150$p,
    rf_std_beta = c_rf_cl$est * sd(df_sub[[inst_v]]) / y_sd,
    rf_std_se   = c_rf_cl$se  * sd(df_sub[[inst_v]]) / y_sd,
    iv_coef = c_iv_cl$est, iv_se_cl = c_iv_cl$se, iv_p_cl = c_iv_cl$p,
    iv_se_con150 = c_iv_c150$se, iv_p_con150 = c_iv_c150$p,
    iv_std_beta = c_iv_cl$est * sd(df_sub[[endo_v]]) / y_sd,
    iv_std_se   = c_iv_cl$se  * sd(df_sub[[endo_v]]) / y_sd,
    ar_cl_p0 = ar_cl$p0, ar_cl_tipo = ar_cl$tipo, ar_cl_lo = ar_cl$lo, ar_cl_hi = ar_cl$hi
  )
}

# Controles padrao AMC 1920
ctrl_amc20_base <- paste(
  "log_rug_median", "log_elev_median", "log_prec_median", "log_temp_median",
  "log_area", "log_dist_to_river", "log_dist_to_coast",
  "lat_z", "lon_z", "lat_z2", "lon_z2", "lat_lon_z", "semiarido", "has_seat72_any",
  sep = " + "
)

# ------------------------------------------------------------------------------
# 3. PARTE A: MECANISMOS DIRETOS DE ADOCAO TECNOLOGICA NO CENSO DE 1920
# ------------------------------------------------------------------------------
cat("\n2. Parte A: Estimando efeitos sobre mecanismos tecnologicos do Censo de 1920...\n")

outcomes_1920 <- tibble(
  var   = c("ihs_commaquinas_1920", "any_maquinas_1920", "prop_estab_maquinas_1920",
            "ihs_cominstruagra_1920", "any_instru_1920", "prop_estab_instru_1920",
            "ihs_fabeofi_1920", "ihs_fabeofi_dens_1920", "fabricas_oficinas_pc_1920",
            "log_industry_density1920", "ihs_pibi_1920", "ihs_casaneg_1920",
            "log_services_density1920", "log_agriculture_density1920",
            "taxa_alfab_15a_1920", "taxa_alfab_7a14_1920",
            "ln_ma_real_1920", "delta_ln_ma_real_1920"),
  label = c("IHS Estab. c/ Maquinario Agricola (1920)", "Dummy Algum Maquinario Agricola (1920)",
            "% Estab. c/ Maquinario (condicional, 1920)", "IHS Estab. c/ Instrumentos Agrarios (1920)",
            "Dummy Instrumentos Agrarios (1920)", "% Estab. c/ Instrumentos (condicional, 1920)",
            "IHS Fabricas e Oficinas (1920)", "IHS Densidade Fabricas/Oficinas (1920)",
            "Fabricas/Oficinas por mil hab. (1920)", "Log Densidade Emprego Industrial (OBG 1920)",
            "IHS VAB Industrial (1920)", "IHS Casas de Comercio (1920)",
            "Log Densidade Emprego Servicos (OBG 1920)", "Log Densidade Emprego Agro (OBG 1920)",
            "Taxa Alfabetizacao >=15 anos (%, 1920)", "Taxa Alfabetizacao 7-14 anos (%, 1920)",
            "Log Acesso a Mercado Real (1920)", "Ganho Log Acesso a Mercado (1920 vs 0)"),
  grupo = c(rep("Maquinario Agricola (1920)", 6),
            rep("Proto-Industria (1920)", 5),
            rep("Comercio, Servicos & Capital Humano", 5),
            rep("Acesso a Mercado (1920)", 2))
)

df_a20_1920_clean <- a20 |> filter(is_any_rail_node_1920 == 0L)
df_a20_1920_noseat <- a20 |> filter(is_any_rail_node_1920 == 0L, has_seat72_any == 0L)

res_m1920 <- list()
for (rk in c("10km", "5km")) {
  endo_v <- paste0("dens_real_", rk, "_1920")
  inst_v <- paste0("dens_sint_", rk, "_1920")
  mu_v   <- paste0("mu_rail_", rk, "_1920")

  specs_20 <- list(
    list(nome = "BH2_AMC20", df = df_a20_1920_clean,
         rhs = paste(ctrl_amc20_base, mu_v, "centrality", "tritimedensity", sep = " + ")),
    list(nome = "S6_AMC20",  df = df_a20_1920_clean,
         rhs = paste(ctrl_amc20_base, "centrality", "tritimedensity", sep = " + "))
  )
  if (rk == "10km") {
    rhs_ns <- paste(setdiff(extrair_vars(ctrl_amc20_base), "has_seat72_any"), collapse = " + ")
    specs_20[[3]] <- list(nome = "BH2_AMC20_SemSede72", df = df_a20_1920_noseat,
                          rhs = paste(rhs_ns, mu_v, "centrality", "tritimedensity", sep = " + "))
  }

  for (sp in specs_20) {
    for (i in seq_len(nrow(outcomes_1920))) {
      ov <- outcomes_1920$var[i]
      if (sp$nome == "BH2_AMC20_SemSede72" && !(ov %in% c("ihs_commaquinas_1920", "ihs_fabeofi_1920",
          "log_industry_density1920", "ihs_pibi_1920", "taxa_alfab_15a_1920", "ln_ma_real_1920"))) next
      tb <- rodar_bloco_regressao(sp$df, ov, endo_v, inst_v, sp$rhs)
      if (!is.null(tb)) {
        res_m1920[[length(res_m1920) + 1L]] <- tb |>
          mutate(ano_corte = 1920L, raio = rk, spec = sp$nome,
                 outcome_label = outcomes_1920$label[i], grupo = outcomes_1920$grupo[i],
                 .before = 1)
      }
    }
  }
}

tab_m1920 <- bind_rows(res_m1920)
write_csv(tab_m1920, file.path(out_dir, "01_mecanismos_tecnologia_1920.csv"))
cat("✓ Tabela 01_mecanismos_tecnologia_1920.csv salva (", nrow(tab_m1920), "linhas).\n")

# ------------------------------------------------------------------------------
# 4. PARTE B1: DINAMICA LONGA 1872-2010 EM AMCs DE 1872 (PLACEBO -> PERSISTENCIA)
# ------------------------------------------------------------------------------
cat("\n3. Parte B1: Dinamica 1872-2010 em AMCs de 1872 (base_amc1872_placebo_ne)...\n")

ctrl_a72 <- paste(
  "log_rug_median", "log_elev_median", "log_prec_median", "log_temp_median",
  "log_area", "log_dist_to_river", "log_dist_to_coast",
  "lat_z", "lon_z", "lat_z2", "lon_z2", "lat_lon_z",
  sep = " + "
)

pop_a72_vars <- tibble(
  var = c("log_popden72", "log_popden20", "log_popden40", "log_popden50",
          "log_popden60", "log_popden70", "log_popden80", "log_popden90",
          "log_popden00", "log_popden10"),
  ano_outcome = c(1872L, 1920L, 1940L, 1950L, 1960L, 1970L, 1980L, 1991L, 2000L, 2010L)
)

df_a72_clean <- a72 |> filter(had_rail_1872 == 0L)
res_din72 <- list()

for (cfg72 in list(list(yr = 1950L, rk = "10km"), list(yr = 1950L, rk = "5km"), list(yr = 1920L, rk = "10km"))) {
  yr <- cfg72$yr; rk <- cfg72$rk
  endo_v <- paste0("dens_real_", rk, "_", yr)
  inst_v <- paste0("dens_sint_", rk, "_", yr)
  mu_v   <- paste0("mu_rail_", rk, "_", yr)

  rhs_incond <- paste(ctrl_a72, mu_v, "centrality_w", "tritimedensity_w", sep = " + ")
  rhs_cond72 <- paste(rhs_incond, "log_popden72", sep = " + ")

  for (i in seq_len(nrow(pop_a72_vars))) {
    ov <- pop_a72_vars$var[i]
    yo <- pop_a72_vars$ano_outcome[i]

    tb1 <- rodar_bloco_regressao(df_a72_clean, ov, endo_v, inst_v, rhs_incond,
                                 fe_var = "code_state", cl_var = "CODAMC1872_1997")
    if (!is.null(tb1)) {
      res_din72[[length(res_din72) + 1L]] <- tb1 |>
        mutate(ano_corte = yr, raio = rk, spec = "Incondicional_BH2", ano_outcome = yo, .before = 1)
    }

    if (yo > 1872L) {
      tb2 <- rodar_bloco_regressao(df_a72_clean, ov, endo_v, inst_v, rhs_cond72,
                                   fe_var = "code_state", cl_var = "CODAMC1872_1997")
      if (!is.null(tb2)) {
        res_din72[[length(res_din72) + 1L]] <- tb2 |>
          mutate(ano_corte = yr, raio = rk, spec = "Condicional_PopDen1872", ano_outcome = yo, .before = 1)
      }
    }
  }
}

tab_din72 <- bind_rows(res_din72)
write_csv(tab_din72, file.path(out_dir, "02_dinamica_amc1872_1872_2010.csv"))
cat("✓ Tabela 02_dinamica_amc1872_1872_2010.csv salva (", nrow(tab_din72), "linhas).\n")

# ------------------------------------------------------------------------------
# 5. PARTE B2: DINAMICA CENSO A CENSO (1920-2023) EM AMCs DE 1920
# ------------------------------------------------------------------------------
cat("\n4. Parte B2: Dinamica censo a censo (1920-2023) em AMCs de 1920...\n")

series_amc20 <- bind_rows(
  tibble(dimensao = "PIB Total (ln)", var = c("ln_pib_1920","ln_pib_1939","ln_pib_1949","ln_pib_1959","ln_pib_1970","ln_pib_1980","ln_pib_1996","ln_pib_2000","ln_pib_2010","ln_pib_2021","ln_pib_2023"),
         ano_outcome = c(1920,1939,1949,1959,1970,1980,1996,2000,2010,2021,2023)),
  tibble(dimensao = "VAB Industria (IHS)", var = c("ihs_pibi_1920","ihs_pibi_1939","ihs_pibi_1949","ihs_pibi_1959","ihs_pibi_1970","ihs_pibi_1980","ihs_pibi_1996","ihs_pibi_2000","ihs_pibi_2010","ihs_pibi_2021"),
         ano_outcome = c(1920,1939,1949,1959,1970,1980,1996,2000,2010,2021)),
  tibble(dimensao = "VAB Industria (ln>0)", var = c("ln_pibi_1920","ln_pibi_1939","ln_pibi_1949","ln_pibi_1959","ln_pibi_1970","ln_pibi_1980","ln_pibi_1996","ln_pibi_2000","ln_pibi_2010","ln_pibi_2021"),
         ano_outcome = c(1920,1939,1949,1959,1970,1980,1996,2000,2010,2021)),
  tibble(dimensao = "VAB Servicos (IHS)", var = c("ihs_pibse_1920","ihs_pibse_1939","ihs_pibse_1949","ihs_pibse_1959","ihs_pibse_1970","ihs_pibse_1980","ihs_pibse_1996","ihs_pibse_2000","ihs_pibse_2010","ihs_pibse_2021"),
         ano_outcome = c(1920,1939,1949,1959,1970,1980,1996,2000,2010,2021)),
  tibble(dimensao = "VAB Agropecuaria (IHS)", var = c("ihs_pibag_1920","ihs_pibag_1939","ihs_pibag_1949","ihs_pibag_1959","ihs_pibag_1970","ihs_pibag_1980","ihs_pibag_1996","ihs_pibag_2000","ihs_pibag_2010","ihs_pibag_2021"),
         ano_outcome = c(1920,1939,1949,1959,1970,1980,1996,2000,2010,2021)),
  tibble(dimensao = "Densidade Pop. (ln)", var = c("ln_popden_1920","ln_popden_1940","ln_popden_1950","ln_popden_1960","ln_popden_1970","ln_popden_1980","ln_popden_1991","ln_popden_2000","ln_popden_2010","ln_popden_2022"),
         ano_outcome = c(1920,1940,1950,1960,1970,1980,1991,2000,2010,2022)),
  tibble(dimensao = "Taxa de Urbanizacao", var = c("tx_urb_1940","tx_urb_1950","tx_urb_1960","tx_urb_1970","tx_urb_1980","tx_urb_1991","tx_urb_2000","tx_urb_2010","tx_urb_2022"),
         ano_outcome = c(1940,1950,1960,1970,1980,1991,2000,2010,2022)),
  tibble(dimensao = "PIB per capita (ln)", var = c("ln_pib_pc_1920","ln_pib_pc_1939","ln_pib_pc_1949","ln_pib_pc_1959","ln_pib_pc_1970","ln_pib_pc_1980","ln_pib_pc_2000","ln_pib_pc_2010","ln_pib_pc_2021"),
         ano_outcome = c(1920,1939,1949,1959,1970,1980,2000,2010,2021))
)

df_a20_1950_clean <- a20 |> filter(is_any_rail_node_1950 == 0L)

res_din20 <- list()
for (cfg20 in list(
  list(yr = 1950L, rk = "10km", df = df_a20_1950_clean, sp = "BH2_AMC20"),
  list(yr = 1920L, rk = "10km", df = df_a20_1920_clean, sp = "BH2_AMC20")
)) {
  yr <- cfg20$yr; rk <- cfg20$rk
  endo_v <- paste0("dens_real_", rk, "_", yr)
  inst_v <- paste0("dens_sint_", rk, "_", yr)
  mu_v   <- paste0("mu_rail_", rk, "_", yr)
  rhs_20 <- paste(ctrl_amc20_base, mu_v, "centrality", "tritimedensity", sep = " + ")

  for (i in seq_len(nrow(series_amc20))) {
    tb <- rodar_bloco_regressao(cfg20$df, series_amc20$var[i], endo_v, inst_v, rhs_20)
    if (!is.null(tb)) {
      res_din20[[length(res_din20) + 1L]] <- tb |>
        mutate(ano_corte = yr, raio = rk, spec = cfg20$sp,
               dimensao = series_amc20$dimensao[i],
               ano_outcome = as.integer(series_amc20$ano_outcome[i]), .before = 1)
    }
  }
}

tab_din20 <- bind_rows(res_din20)
write_csv(tab_din20, file.path(out_dir, "03_dinamica_censo_a_censo_amc1920.csv"))
cat("✓ Tabela 03_dinamica_censo_a_censo_amc1920.csv salva (", nrow(tab_din20), "linhas).\n")

# ------------------------------------------------------------------------------
# 6. PARTE B3: DEPENDENCIA DE TRAJETORIA EM RODOVIAS FEDERAIS E ACESSO A MERCADO
# ------------------------------------------------------------------------------
cat("\n5. Parte B3: Rodovias federais (1940-2010) e acesso a mercado...\n")

series_infra <- bind_rows(
  tibble(dimensao = "Rodovias Federais (OBG)", var = c("road40density","road50density","road60density","road70density","road80density","road90density","road00density","road10density"),
         ano_outcome = c(1940,1950,1960,1970,1980,1990,2000,2010)),
  tibble(dimensao = "Acesso Mercado Ferroviario", var = c("ln_ma_real_1911","ln_ma_real_1920","ln_ma_real_1936","ln_ma_real_1950","delta_ln_ma_real_1920","delta_ln_ma_real_1950"),
         ano_outcome = c(1911,1920,1936,1950,1920,1950)),
  tibble(dimensao = "Acesso Mercado Rodoviario (OMA)", var = c("OMA1980","OMA2000","OMA2010"),
         ano_outcome = c(1980,2000,2010))
)

res_infra <- list()
for (cfg20 in list(
  list(yr = 1950L, rk = "10km", df = df_a20_1950_clean),
  list(yr = 1920L, rk = "10km", df = df_a20_1920_clean)
)) {
  yr <- cfg20$yr; rk <- cfg20$rk
  endo_v <- paste0("dens_real_", rk, "_", yr)
  inst_v <- paste0("dens_sint_", rk, "_", yr)
  mu_v   <- paste0("mu_rail_", rk, "_", yr)
  rhs_20 <- paste(ctrl_amc20_base, mu_v, "centrality", "tritimedensity", sep = " + ")

  for (i in seq_len(nrow(series_infra))) {
    tb <- rodar_bloco_regressao(cfg20$df, series_infra$var[i], endo_v, inst_v, rhs_20)
    if (!is.null(tb)) {
      res_infra[[length(res_infra) + 1L]] <- tb |>
        mutate(ano_corte = yr, raio = rk, spec = "BH2_AMC20",
               dimensao = series_infra$dimensao[i],
               ano_outcome = as.integer(series_infra$ano_outcome[i]), .before = 1)
    }
  }
}

tab_infra <- bind_rows(res_infra)
write_csv(tab_infra, file.path(out_dir, "04_dinamica_rodovias_e_acesso_mercado.csv"))
cat("✓ Tabela 04_dinamica_rodovias_e_acesso_mercado.csv salva (", nrow(tab_infra), "linhas).\n")

# ------------------------------------------------------------------------------
# 7. PARTE C: MEDIACAO CAUSAL FORMAL (SEQUENTIAL G-ESTIMATION + CLUSTER BOOTSTRAP)
# Acharya, Blackwell & Sen (2016) - Forma Reduzida (ITT) e 2SLS
# ------------------------------------------------------------------------------
cat("\n6. Parte C: Mediacao Causal Formal (Sequential g-estimation, B=1.000 bootstrap clusters)...\n")

# Solucionador rapido e seguro para regressao OLS/2SLS por matrizes dentro do bootstrap
ols_fit_safe <- function(X, y) {
  qr_x <- qr(X)
  b <- unname(qr.coef(qr_x, y))
  b[!is.finite(b)] <- 0
  b
}

# Funcao exata de Sequential g-estimation para 1 ponto (RF + 2SLS + ingenuo)
seq_g_ponto <- function(y, d, z, X_base, M_mat, Zpost_mat) {
  # Total RF e 2SLS (sem M nem Zpost)
  X_tot <- cbind(z, X_base)
  b_tot_rf <- ols_fit_safe(X_tot, y)[1]

  b_fs <- ols_fit_safe(X_tot, d)[1]
  b_tot_iv <- b_tot_rf / b_fs

  # Estagio 1 RF: Y ~ z + M + Zpost + X_base
  X_s1 <- cbind(z, M_mat, X_base)
  if (!is.null(Zpost_mat) && ncol(Zpost_mat) > 0L) {
    X_s1 <- cbind(z, M_mat, Zpost_mat, X_base)
  }
  b_s1_rf <- ols_fit_safe(X_s1, y)
  idx_M   <- 1L + seq_len(ncol(M_mat))
  gamma_M_rf <- b_s1_rf[idx_M]

  y_demed_rf <- y - as.numeric(M_mat %*% gamma_M_rf)
  acde_rf <- ols_fit_safe(X_tot, y_demed_rf)[1]
  med_rf  <- b_tot_rf - acde_rf

  # Estagio 1 2SLS condicional: D ~ z + M + Zpost + X_base (para d_hat), depois Y ~ d_hat + M + Zpost + X_base
  # (Por FWL, d_tilde_cond = resid(D | M, Zpost, X_base) e z_tilde_cond = resid(Z | M, Zpost, X_base))
  X_cond_w <- cbind(M_mat, X_base)
  if (!is.null(Zpost_mat) && ncol(Zpost_mat) > 0L) {
    X_cond_w <- cbind(M_mat, Zpost_mat, X_base)
  }
  qr_cw <- qr(X_cond_w)
  d_c_t <- qr.resid(qr_cw, d)
  z_c_t <- qr.resid(qr_cw, z)
  # 2SLS exact fit via control/fitted Dhat
  pi_c <- sum(z_c_t * d_c_t) / sum(z_c_t^2)
  # X_s1_iv projeta D usando instrumento z condicional a M, Zpost, X_base
  d_hat_s1 <- d - qr.resid(qr_cw, d) + pi_c * z_c_t # = P_[z,M,Zpost,X_base] D
  # Ou simplesmente D_hat = X_s1 %*% ols_fit_safe(X_s1, d)
  d_hat_full <- as.numeric(X_s1 %*% ols_fit_safe(X_s1, d))
  X_s1_iv <- X_s1
  X_s1_iv[, 1] <- d_hat_full
  b_s1_iv <- ols_fit_safe(X_s1_iv, y)
  gamma_M_iv <- b_s1_iv[idx_M]

  y_demed_iv <- y - as.numeric(M_mat %*% gamma_M_iv)
  acde_iv <- ols_fit_safe(X_tot, y_demed_iv)[1] / b_fs
  med_iv  <- b_tot_iv - acde_iv

  c(
    tot_rf = b_tot_rf, acde_rf = acde_rf, med_rf = med_rf, ingenuo_rf = b_s1_rf[1],
    tot_iv = b_tot_iv, acde_iv = acde_iv, med_iv = med_iv, ingenuo_iv = b_s1_iv[1],
    fs_base = b_fs, pi_cond = pi_c
  )
}

rodar_mediacao_bloco <- function(df_in, outc, endo_v, inst_v, rhs_base_str,
                                 fe_var, cl_var, bloco_nome, m_vars, zpost_vars,
                                 B_boot = 1000L, seed_val = 20261208L) {
  vars_req <- unique(c(outc, endo_v, inst_v, fe_var, cl_var, m_vars, zpost_vars, extrair_vars(rhs_base_str)))
  df_sub <- filtrar_comum(df_in, vars_req)
  N <- nrow(df_sub)
  G <- n_distinct(df_sub[[cl_var]])

  y <- df_sub[[outc]]
  d <- df_sub[[endo_v]]
  z <- df_sub[[inst_v]]
  X_base <- model.matrix(as.formula(sprintf("~ %s + factor(%s)", rhs_base_str, fe_var)), data = df_sub)
  M_mat  <- as.matrix(df_sub[, m_vars, drop = FALSE])
  Zpost_mat <- if (length(zpost_vars) > 0L) as.matrix(df_sub[, zpost_vars, drop = FALSE]) else NULL

  est_pt <- seq_g_ponto(y, d, z, X_base, M_mat, Zpost_mat)

  # F-stat condicional no Estagio 1 2SLS (checar estabilidade do 2SLS condicional)
  f_s1_fs <- as.formula(sprintf("%s ~ %s + %s + %s | %s", endo_v, inst_v,
                                paste(c(m_vars, zpost_vars), collapse = " + "), rhs_base_str, fe_var))
  m_s1_fs <- feols(f_s1_fs, data = df_sub, cluster = as.formula(paste0("~", cl_var)), warn = FALSE, notes = FALSE)
  ct_s1 <- extrair_coef(summary(m_s1_fs)$coeftable, inst_v)
  f_cond_2sls <- (ct_s1$est / ct_s1$se)^2

  # Cluster Bootstrap (B = 1.000) reamostrando clusters de AMC 1872
  cl_f <- factor(df_sub[[cl_var]])
  rows_by_cl <- split(seq_len(N), cl_f)
  set.seed(seed_val)
  boot_mat <- matrix(NA_real_, nrow = B_boot, ncol = length(est_pt))
  colnames(boot_mat) <- names(est_pt)

  for (b in seq_len(B_boot)) {
    g_s <- sample.int(G, G, replace = TRUE)
    idx_b <- unlist(rows_by_cl[g_s], use.names = FALSE)
    Zp_b <- if (!is.null(Zpost_mat)) Zpost_mat[idx_b, , drop = FALSE] else NULL
    boot_mat[b, ] <- seq_g_ponto(y[idx_b], d[idx_b], z[idx_b],
                                 X_base[idx_b, , drop = FALSE],
                                 M_mat[idx_b, , drop = FALSE], Zp_b)
  }

  # Resumir SEs, ICs percentis 95% e p-valores (normal + bootstrap simetrico)
  se_vec <- apply(boot_mat, 2, sd, na.rm = TRUE)
  ci_lo  <- apply(boot_mat, 2, quantile, probs = 0.025, na.rm = TRUE, names = FALSE)
  ci_hi  <- apply(boot_mat, 2, quantile, probs = 0.975, na.rm = TRUE, names = FALSE)
  p_fun  <- function(nm) {
    vals <- boot_mat[, nm]
    vals <- vals[is.finite(vals)]
    2 * min(mean(vals >= 0), mean(vals <= 0))
  }

  tibble(
    bloco = bloco_nome, outcome = outc, n_obs = N, n_clusters = G,
    mediadores = paste(m_vars, collapse = "; "),
    z_post = ifelse(length(zpost_vars) == 0L, "(nenhum)", paste(zpost_vars, collapse = "; ")),
    fs_f_cond_2sls = f_cond_2sls,
    # Forma Reduzida (ITT)
    rf_total = est_pt["tot_rf"], rf_total_se = se_vec["tot_rf"],
    rf_acde  = est_pt["acde_rf"], rf_acde_se = se_vec["acde_rf"],
    rf_acde_ci_lo = ci_lo["acde_rf"], rf_acde_ci_hi = ci_hi["acde_rf"],
    rf_acde_p = 2 * pnorm(-abs(est_pt["acde_rf"] / se_vec["acde_rf"])),
    rf_mediado = est_pt["med_rf"], rf_mediado_se = se_vec["med_rf"],
    rf_mediado_ci_lo = ci_lo["med_rf"], rf_mediado_ci_hi = ci_hi["med_rf"],
    rf_mediado_p_norm = 2 * pnorm(-abs(est_pt["med_rf"] / se_vec["med_rf"])),
    rf_mediado_p_boot = p_fun("med_rf"),
    rf_pct_mediada = 100 * est_pt["med_rf"] / est_pt["tot_rf"],
    rf_ingenuo = est_pt["ingenuo_rf"],
    # 2SLS
    iv_total = est_pt["tot_iv"], iv_total_se = se_vec["tot_iv"],
    iv_acde  = est_pt["acde_iv"], iv_acde_se = se_vec["acde_iv"],
    iv_acde_ci_lo = ci_lo["acde_iv"], iv_acde_ci_hi = ci_hi["acde_iv"],
    iv_acde_p = 2 * pnorm(-abs(est_pt["acde_iv"] / se_vec["acde_iv"])),
    iv_mediado = est_pt["med_iv"], iv_mediado_se = se_vec["med_iv"],
    iv_mediado_ci_lo = ci_lo["med_iv"], iv_mediado_ci_hi = ci_hi["med_iv"],
    iv_mediado_p_norm = 2 * pnorm(-abs(est_pt["med_iv"] / se_vec["med_iv"])),
    iv_mediado_p_boot = p_fun("med_iv"),
    iv_pct_mediada = 100 * est_pt["med_iv"] / est_pt["tot_iv"],
    iv_ingenuo = est_pt["ingenuo_iv"]
  )
}

# Teste unitario da identidade Sequential g-estimation sem Z_post (ACDE == ingenuo)
df_chk <- filtrar_comum(
  df_a20_1950_clean,
  c("ln_pibi_2010", "dens_real_10km_1950", "dens_sint_10km_1950", "code_state",
    "log_industry_density1920", "ihs_commaquinas_1920", "mu_rail_10km_1950",
    "centrality", "tritimedensity", extrair_vars(ctrl_amc20_base))
)
chk_test <- seq_g_ponto(
  y = df_chk$ln_pibi_2010,
  d = df_chk$dens_real_10km_1950,
  z = df_chk$dens_sint_10km_1950,
  X_base = model.matrix(as.formula(paste("~", ctrl_amc20_base, "+ mu_rail_10km_1950 + centrality + tritimedensity + factor(code_state)")),
                        data = df_chk),
  M_mat = as.matrix(df_chk[, c("log_industry_density1920", "ihs_commaquinas_1920")]),
  Zpost_mat = NULL
)
cat(sprintf("   [Unit test Seq-G sem Zpost] diff(ACDE_RF - ingenuo_RF) = %.2e | diff(Total - ACDE - Med) = %.2e\n",
            abs(chk_test["acde_rf"] - chk_test["ingenuo_rf"]),
            abs(chk_test["tot_rf"] - chk_test["acde_rf"] - chk_test["med_rf"])))
stopifnot(abs(chk_test["acde_rf"] - chk_test["ingenuo_rf"]) < 1e-10,
          abs(chk_test["tot_rf"] - chk_test["acde_rf"] - chk_test["med_rf"]) < 1e-10)

# --- 7A. Mediacao em AMC 1920 (corte 1950 10km e 1920 10km) ---
blocos_amc20 <- list(
  list(nome = "M1_Tec_e_Ind_1920",
       m    = c("log_industry_density1920", "ihs_fabeofi_1920", "ihs_commaquinas_1920", "taxa_alfab_15a_1920"),
       zpost = c("ln_popden_1920")),
  list(nome = "M2_Acesso_Mercado_1950",
       m    = c("ln_ma_real_1950"),
       zpost = c("ln_popden_1920", "log_industry_density1920", "taxa_alfab_15a_1920")),
  list(nome = "M3_Aglomeracao_Ind_1950",
       m    = c("ln_popden_1950", "tx_urb_1950", "ihs_pibi_1949"),
       zpost = c("ln_popden_1920", "log_industry_density1920", "taxa_alfab_15a_1920", "ln_ma_real_1950")),
  list(nome = "M4_Rodovias_1970_2010",
       m    = c("road70density", "road10density", "OMA2010"),
       zpost = c("ln_popden_1920", "log_industry_density1920", "ln_ma_real_1950", "ln_popden_1950", "tx_urb_1950")),
  list(nome = "M5_Conjunto_Completo",
       m    = c("log_industry_density1920", "ihs_fabeofi_1920", "ihs_commaquinas_1920",
                "taxa_alfab_15a_1920", "ln_ma_real_1950", "ln_popden_1950", "tx_urb_1950",
                "ihs_pibi_1949", "road70density", "road10density"),
       zpost = character(0))
)

outcomes_med20 <- c("ln_pibi_2010", "ln_pib_2010", "ln_pibse_2010", "ln_popden_2010", "log_lights_median_w")
res_med20 <- list()

for (cfg_m in list(
  list(yr = 1950L, rk = "10km", df = df_a20_1950_clean),
  list(yr = 1920L, rk = "10km", df = df_a20_1920_clean)
)) {
  yr <- cfg_m$yr; rk <- cfg_m$rk
  endo_v <- paste0("dens_real_", rk, "_", yr)
  inst_v <- paste0("dens_sint_", rk, "_", yr)
  mu_v   <- paste0("mu_rail_", rk, "_", yr)
  rhs_b  <- paste(ctrl_amc20_base, mu_v, "centrality", "tritimedensity", sep = " + ")

  for (outc in outcomes_med20) {
    for (bl in blocos_amc20) {
      # Para corte 1920, M2 usa ln_ma_real_1920 se quisermos, mas manter blocos padrao permite comparar diretamente
      tb <- rodar_mediacao_bloco(cfg_m$df, outc, endo_v, inst_v, rhs_b,
                                 fe_var = "code_state", cl_var = "amc72_dom",
                                 bloco_nome = bl$nome, m_vars = bl$m, zpost_vars = bl$zpost,
                                 B_boot = 1000L, seed_val = 20261208L)
      res_med20[[length(res_med20) + 1L]] <- tb |>
        mutate(ano_corte = yr, raio = rk, spec = "BH2_AMC20", .before = 1)
    }
  }
}

tab_med20 <- bind_rows(res_med20)
write_csv(tab_med20, file.path(out_dir, "05_mediacao_sequential_g_amc1920.csv"))
cat("✓ Tabela 05_mediacao_sequential_g_amc1920.csv salva (", nrow(tab_med20), "linhas).\n")

# --- 7B. Validacao em Municipios 2010 (BH2 1950 10km, F_KP = 15,39) ---
cat("   Rodando validacao de mediacao no nivel municipal 2010 (1950 10km BH2)...\n")

# Mapear variaveis da AMC 1920 (mecanismos 1920, acesso mercado 1950, rodovias) para cada municipio 2010
cw_muni_amc20 <- cw20 |>
  select(code_muni, code_amc) |>
  distinct(code_muni, .keep_all = TRUE) |>
  left_join(
    a20 |> select(code_amc, log_industry_density1920, ihs_fabeofi_dens_1920, ihs_commaquinas_1920,
                  taxa_alfab_15a_1920, ln_popden_1920, ln_ma_real_1950, ln_popden_1950,
                  tx_urb_1950, road70density, road10density, OMA2010),
    by = "code_amc"
  )

b1_med <- b1 |>
  left_join(cw_muni_amc20, by = "code_muni") |>
  mutate(
    lat_z = as.numeric(scale(latitude)),
    lon_z = as.numeric(scale(longitude)),
    lat_z2 = lat_z^2, lon_z2 = lon_z^2, lat_lon_z = lat_z * lon_z,
    ihs_pibi_1970 = asinh(pibi_1970),
    ln_pop_1970   = ifelse(pop_total_1970 > 0, log(pop_total_1970), NA_real_)
  ) |>
  filter(exclude_nodes_and_seats72_1950 == 0L)

ctrl_mun_med <- paste(
  "log_rug_median", "log_elev_median", "log_prec_median", "log_temp_median",
  "log_area", "log_dist_to_river", "log_dist_to_coast",
  "lat_z", "lon_z", "lat_z2", "lon_z2", "lat_lon_z", "semiarido_2022",
  "mu_rail_10km_1950", "centrality", "tritimedensity",
  sep = " + "
)

blocos_mun <- list(
  list(nome = "M1_Tec_e_Ind_1920_AMC20",
       m = c("log_industry_density1920", "ihs_fabeofi_dens_1920", "ihs_commaquinas_1920", "taxa_alfab_15a_1920"),
       zpost = c("ln_popden_1920")),
  list(nome = "M2_Acesso_Mercado_1950_AMC20",
       m = c("ln_ma_real_1950"),
       zpost = c("ln_popden_1920", "log_industry_density1920", "taxa_alfab_15a_1920")),
  list(nome = "M3_Aglomeracao_1950_AMC20",
       m = c("ln_popden_1950", "tx_urb_1950"),
       zpost = c("ln_popden_1920", "log_industry_density1920", "ln_ma_real_1950")),
  list(nome = "M4a_Rodovias_1970_2010_AMC20",
       m = c("road70density", "road10density", "OMA2010"),
       zpost = c("ln_popden_1920", "log_industry_density1920", "ln_ma_real_1950", "ln_popden_1950", "tx_urb_1950")),
  list(nome = "M4b_Estrutura_Municipal_1970",
       m = c("ihs_pibi_1970", "tx_urb_1970", "ln_pop_1970"),
       zpost = c("ln_popden_1920", "log_industry_density1920", "ln_ma_real_1950", "ln_popden_1950")),
  list(nome = "M5_Conjunto_Completo_1920_2010",
       m = c("log_industry_density1920", "ihs_fabeofi_dens_1920", "ihs_commaquinas_1920",
             "taxa_alfab_15a_1920", "ln_ma_real_1950", "ln_popden_1950", "tx_urb_1950",
             "road70density", "road10density"),
       zpost = character(0))
)

outcomes_med_mun <- c("ln_pibi_2010", "ln_pib_2010", "log_lights_median", "ln_pibse_2010")
res_med_mun <- list()

for (outc in outcomes_med_mun) {
  for (bl in blocos_mun) {
    tb <- rodar_mediacao_bloco(b1_med, outc, "dens_real_10km_1950", "dens_sint_10km_1950",
                               ctrl_mun_med, fe_var = "code_state", cl_var = "CODAMC1872_1997",
                               bloco_nome = bl$nome, m_vars = bl$m, zpost_vars = bl$zpost,
                               B_boot = 1000L, seed_val = 20261208L)
    res_med_mun[[length(res_med_mun) + 1L]] <- tb |>
      mutate(ano_corte = 1950L, raio = "10km", spec = "BH2_Mun2010", .before = 1)
  }
}

tab_med_mun <- bind_rows(res_med_mun)
write_csv(tab_med_mun, file.path(out_dir, "06_mediacao_sequential_g_mun2010.csv"))
cat("✓ Tabela 06_mediacao_sequential_g_mun2010.csv salva (", nrow(tab_med_mun), "linhas).\n")

# Validar consistencia dos efeitos totais municipais vs Modulo 3/4 e identidades Seq-G
m4_ref <- read_csv("03-resultados/revisao_pareceres/modulo4/01_comparacao_inferencia_rf_e_2sls.csv", show_col_types = FALSE) |>
  filter(ano_corte == 1950L, raio == "10km", spec == "BH2") |>
  select(outcome, m4_rf = rf_coef, m4_iv = iv_coef)

chk_m5 <- tab_med_mun |>
  filter(bloco == "M1_Tec_e_Ind_1920_AMC20") |>
  inner_join(m4_ref, by = "outcome") |>
  mutate(diff_rf = abs(rf_total - m4_rf), diff_iv = abs(iv_total - m4_iv))

max_id_rf <- max(abs(c(tab_med20$rf_total - (tab_med20$rf_acde + tab_med20$rf_mediado),
                       tab_med_mun$rf_total - (tab_med_mun$rf_acde + tab_med_mun$rf_mediado))))
max_id_iv <- max(abs(c(tab_med20$iv_total - (tab_med20$iv_acde + tab_med20$iv_mediado),
                       tab_med_mun$iv_total - (tab_med_mun$iv_acde + tab_med_mun$iv_mediado))))

cat(sprintf("   Validacao Municipal Totais vs Mod 4 (N=%d): max_diff_RF=%.2e | max_diff_IV=%.2e\n",
            unique(chk_m5$n_obs), max(chk_m5$diff_rf), max(chk_m5$diff_iv)))
cat(sprintf("   Validacao Identidade Total = ACDE + Mediado: RF=%.2e | IV=%.2e\n", max_id_rf, max_id_iv))
stopifnot(max_id_rf < 1e-10, max_id_iv < 1e-10)

# ------------------------------------------------------------------------------
# 8. FIGURAS DE PUBLICACAO DO MODULO 5
# ------------------------------------------------------------------------------
cat("\n7. Gerando figuras do Modulo 5...\n")

# Figura 1: Mecanismos Diretos no Censo de 1920 (coeficientes padronizados em DP do outcome)
vars_fig1 <- c("ihs_commaquinas_1920", "prop_estab_maquinas_1920", "ihs_cominstruagra_1920",
               "ihs_fabeofi_1920", "log_industry_density1920", "ihs_pibi_1920",
               "ihs_casaneg_1920", "log_services_density1920", "taxa_alfab_15a_1920", "ln_ma_real_1920")

df_f1 <- tab_m1920 |>
  filter(raio == "10km", spec == "BH2_AMC20", outcome %in% vars_fig1) |>
  mutate(outcome_label = factor(outcome_label, levels = rev(outcomes_1920$label[match(vars_fig1, outcomes_1920$var)])))

df_f1_long <- bind_rows(
  df_f1 |> transmute(outcome_label, grupo, Est = "Forma Reduzida (ITT)",
                     beta = rf_std_beta, se = rf_std_se, p = rf_p_cl,
                     lbl_raw = sprintf("coef=%.3f (p=%.3f)", rf_coef, rf_p_cl)),
  df_f1 |> transmute(outcome_label, grupo, Est = "2SLS (F_KP ~ 10,6)",
                     beta = iv_std_beta, se = iv_std_se, p = iv_p_cl,
                     lbl_raw = sprintf("coef=%.2f (p=%.3f)", iv_coef, iv_p_cl))
) |>
  mutate(
    lo = beta - 1.96 * se,
    hi = beta + 1.96 * se,
    sig = p < 0.05
  )

p1 <- ggplot(df_f1_long, aes(x = beta, y = outcome_label, color = sig)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.25, linewidth = 0.75, orientation = "y") +
  geom_point(size = 2.2) +
  facet_wrap(~ Est, scales = "free_x") +
  scale_color_manual(values = c("TRUE" = "#1a5276", "FALSE" = "#7f8c8d"),
                     labels = c("TRUE" = "p < 0,05 (Cluster AMC 1872)", "FALSE" = "p >= 0,05"),
                     name = NULL) +
  labs(
    title = "Mecanismos Diretos no Censo de 1920 — Ferrovias ate 1920 (Buffer 10 km, BH2_AMC20)",
    subtitle = "Efeitos padronizados (DP do outcome por +1 DP de densidade ferroviaria), sem nos ferroviarios (N = 327; cond. maq. = 201)",
    x = "Efeito Padronizado (IC 95%, Cluster AMC 1872)", y = NULL
  ) +
  theme_bw(base_size = 10.5) +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(fill = "grey94"),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold", size = 11.5)
  )

ggsave(file.path(out_dir, "fig_mod5_mecanismos_1920.png"), p1, width = 11.5, height = 6.5, dpi = 300)

# Figura 2: Dinamica Censo a Censo (4 paineis)
# Painel A: AMC 1872 Densidade Pop 1872-2010 (1950 10km RF e 2SLS)
pa_df <- tab_din72 |>
  filter(ano_corte == 1950L, raio == "10km", spec == "Incondicional_BH2") |>
  mutate(lo = rf_coef - qt(0.975, n_clusters - 1) * rf_se_cl,
         hi = rf_coef + qt(0.975, n_clusters - 1) * rf_se_cl)

pA <- ggplot(pa_df, aes(x = ano_outcome, y = rf_coef)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_vline(xintercept = 1872, linetype = "dotted", color = "red3") +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#2b6cb0", alpha = 0.18) +
  geom_line(color = "#2b6cb0", linewidth = 0.9) +
  geom_point(color = "#2b6cb0", size = 2.2) +
  annotate("text", x = 1875, y = max(pa_df$hi, na.rm = TRUE) * 0.92,
           label = "Placebo 1872\n(pre-ferrovia)", hjust = 0, size = 3, color = "red3") +
  labs(title = "A. Densidade Populacional (1872–2010, AMCs 1872)",
       subtitle = "Forma Reduzida (ITT) da rede 1950 (10 km, sem ferrovias em 1872)",
       x = "Ano do Censo", y = "Coef. Instrumento (ln hab/km2)") +
  theme_bw(base_size = 9.5) +
  theme(plot.title = element_text(face = "bold", size = 10.5))

# Painel B: PIB Total e VAB Industria 1920-2023 (AMC 1920, 1950 10km RF)
pb_df <- tab_din20 |>
  filter(ano_corte == 1950L, raio == "10km", dimensao %in% c("PIB Total (ln)", "VAB Industria (IHS)")) |>
  mutate(lo = rf_coef - qt(0.975, n_clusters - 1) * rf_se_cl,
         hi = rf_coef + qt(0.975, n_clusters - 1) * rf_se_cl)

pB <- ggplot(pb_df, aes(x = ano_outcome, y = rf_coef, color = dimensao, fill = dimensao)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.14, color = NA) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_color_manual(values = c("PIB Total (ln)" = "#1b4f72", "VAB Industria (IHS)" = "#c0392b"), name = NULL) +
  scale_fill_manual(values = c("PIB Total (ln)" = "#1b4f72", "VAB Industria (IHS)" = "#c0392b"), name = NULL) +
  labs(title = "B. PIB Total e VAB Industrial (1920–2023, AMCs 1920)",
       subtitle = "Forma Reduzida (ITT) da rede 1950 (10 km, BH2_AMC20)",
       x = "Ano", y = "Coeficiente ITT") +
  theme_bw(base_size = 9.5) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 10.5))

# Painel C: VAB Servicos vs VAB Agropecuaria 1920-2021
pc_df <- tab_din20 |>
  filter(ano_corte == 1950L, raio == "10km", dimensao %in% c("VAB Servicos (IHS)", "VAB Agropecuaria (IHS)")) |>
  mutate(lo = rf_coef - qt(0.975, n_clusters - 1) * rf_se_cl,
         hi = rf_coef + qt(0.975, n_clusters - 1) * rf_se_cl)

pC <- ggplot(pc_df, aes(x = ano_outcome, y = rf_coef, color = dimensao, fill = dimensao)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.14, color = NA) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_color_manual(values = c("VAB Servicos (IHS)" = "#7d3c98", "VAB Agropecuaria (IHS)" = "#1e8449"), name = NULL) +
  scale_fill_manual(values = c("VAB Servicos (IHS)" = "#7d3c98", "VAB Agropecuaria (IHS)" = "#1e8449"), name = NULL) +
  labs(title = "C. Transformacao Estrutural: Servicos vs. Agro (1920–2021)",
       subtitle = "Forma Reduzida (ITT) da rede 1950 (10 km, BH2_AMC20)",
       x = "Ano", y = "Coeficiente ITT") +
  theme_bw(base_size = 9.5) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 10.5))

# Painel D: Urbanizacao (1940-2022) e Rodovias Federais (1940-2010) em coeficientes padronizados
pd_df <- bind_rows(
  tab_din20 |> filter(ano_corte == 1950L, raio == "10km", dimensao == "Taxa de Urbanizacao") |>
    transmute(ano_outcome, serie = "Taxa de Urbanizacao (1940–2022)", beta = rf_std_beta, se = rf_std_se),
  tab_infra |> filter(ano_corte == 1950L, raio == "10km", dimensao == "Rodovias Federais (OBG)") |>
    transmute(ano_outcome, serie = "Densidade Rodovias Federais (1940–2010)", beta = rf_std_beta, se = rf_std_se)
) |>
  mutate(lo = beta - 1.96 * se, hi = beta + 1.96 * se)

pD <- ggplot(pd_df, aes(x = ano_outcome, y = beta, color = serie, fill = serie)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.14, color = NA) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_color_manual(values = c("Taxa de Urbanizacao (1940–2022)" = "#d35400",
                                "Densidade Rodovias Federais (1940–2010)" = "#2c3e50"), name = NULL) +
  scale_fill_manual(values = c("Taxa de Urbanizacao (1940–2022)" = "#d35400",
                               "Densidade Rodovias Federais (1940–2010)" = "#2c3e50"), name = NULL) +
  labs(title = "D. Urbanizacao e Sobreposicao Rodoviaria Posterior (1940–2022)",
       subtitle = "Efeito ITT padronizado (em DP) do instrumento ferroviario de 1950",
       x = "Ano", y = "Efeito Padronizado (DP)") +
  theme_bw(base_size = 9.5) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 10.5))

fig2 <- (pA + pB) / (pC + pD) +
  plot_annotation(
    title = "Dinamica Censo a Censo dos Efeitos Ferroviarios no Nordeste (1872–2023)",
    theme = theme(plot.title = element_text(face = "bold", size = 13))
  )
ggsave(file.path(out_dir, "fig_mod5_dinamica_censo_a_censo.png"), fig2, width = 12.5, height = 9, dpi = 300)

# Figura 3: Mediacao Causal Sequential g-estimation (Municipios 2010 + AMCs 1920)
bloco_labels <- c(
  M1_Tec_e_Ind_1920            = "M1: Tec. & Ind. 1920",
  M2_Acesso_Mercado_1950       = "M2: Acesso Mercado 1950",
  M3_Aglomeracao_Ind_1950      = "M3: Urb. & Ind. 1950",
  M4_Rodovias_1970_2010        = "M4: Rodovias 1970–2010",
  M5_Conjunto_Completo         = "M5: Todos os Canais",
  M1_Tec_e_Ind_1920_AMC20      = "M1: Tec. & Ind. 1920",
  M2_Acesso_Mercado_1950_AMC20 = "M2: Acesso Mercado 1950",
  M3_Aglomeracao_1950_AMC20    = "M3: Urb. & Pop. 1950",
  M4a_Rodovias_1970_2010_AMC20 = "M4a: Rodovias 1970–2010",
  M4b_Estrutura_Municipal_1970 = "M4b: Ind./Urb. Mun. 1970",
  M5_Conjunto_Completo_1920_2010 = "M5: Todos os Canais (1920–2010)"
)

out_lbl_med <- c(
  ln_pibi_2010 = "VAB Industria (2010)",
  ln_pib_2010 = "PIB Total (2010)",
  log_lights_median = "Luzes Noturnas (2013)",
  log_lights_median_w = "Luzes Noturnas (2013)"
)

df_f3 <- bind_rows(
  tab_med_mun |> filter(outcome %in% c("ln_pibi_2010", "ln_pib_2010", "log_lights_median")) |>
    mutate(unidade = "Municipios 2010 (N = 1.430, F_KP = 15,39)"),
  tab_med20 |> filter(ano_corte == 1950L, outcome %in% c("ln_pibi_2010", "ln_pib_2010", "log_lights_median_w")) |>
    mutate(unidade = "AMCs de 1920 (N = 313)")
) |>
  mutate(
    bloco_lbl = factor(unname(bloco_labels[bloco]),
                       levels = rev(c("M1: Tec. & Ind. 1920", "M2: Acesso Mercado 1950",
                                      "M3: Urb. & Ind. 1950", "M3: Urb. & Pop. 1950",
                                      "M4: Rodovias 1970–2010", "M4a: Rodovias 1970–2010",
                                      "M4b: Ind./Urb. Mun. 1970", "M5: Todos os Canais",
                                      "M5: Todos os Canais (1920–2010)"))),
    out_lbl = factor(unname(out_lbl_med[outcome]), levels = c("VAB Industria (2010)", "PIB Total (2010)", "Luzes Noturnas (2013)"))
  )

df_f3_plot <- bind_rows(
  df_f3 |> transmute(unidade, out_lbl, bloco_lbl, Componente = "ACDE (Direto sem Canal M)",
                     est = rf_acde, lo = rf_acde_ci_lo, hi = rf_acde_ci_hi, ref_tot = rf_total),
  df_f3 |> transmute(unidade, out_lbl, bloco_lbl, Componente = "Efeito Mediado (via Canal M)",
                     est = rf_mediado, lo = rf_mediado_ci_lo, hi = rf_mediado_ci_hi, ref_tot = rf_total)
)

p3 <- ggplot(df_f3_plot, aes(x = est, y = bloco_lbl, color = Componente)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
  geom_vline(aes(xintercept = ref_tot), linetype = "dotted", color = "black", linewidth = 0.55) +
  geom_errorbar(aes(xmin = lo, xmax = hi), position = position_dodge(width = 0.55),
                width = 0.25, linewidth = 0.65, orientation = "y") +
  geom_point(position = position_dodge(width = 0.55), size = 2) +
  facet_grid(unidade ~ out_lbl, scales = "free") +
  scale_color_manual(values = c("ACDE (Direto sem Canal M)" = "#1f618d",
                                "Efeito Mediado (via Canal M)" = "#d35400"), name = NULL) +
  labs(
    title = "Mediacao Causal Formal: Sequential g-estimation (Forma Reduzida 1950, 10 km)",
    subtitle = "Linha pontilhada preta = Efeito Total (ITT). ICs de 95% via Cluster Bootstrap por AMC 1872 (B = 1.000)",
    x = "Coeficiente ITT (Total = ACDE + Mediado)", y = NULL
  ) +
  theme_bw(base_size = 9.5) +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(fill = "grey94"),
    strip.text = element_text(face = "bold", size = 8.5),
    strip.text.y = element_text(face = "bold", size = 8.5),
    plot.title = element_text(face = "bold", size = 11.5)
  )

ggsave(file.path(out_dir, "fig_mod5_mediacao_sequential_g.png"), p3, width = 12.5, height = 8, dpi = 300)

elapsed <- (proc.time() - t_start)[["elapsed"]]
cat(sprintf("\n✓ MODULO 5 CONCLUIDO EM %.1f SEGUNDOS.\n", elapsed))
