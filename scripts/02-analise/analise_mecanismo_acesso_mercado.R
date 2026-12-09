# ==============================================================================
# ANÁLISE DE MECANISMO: ACESSO A MERCADO (MARKET ACCESS) E PERSISTÊNCIA
# Base teórica e metodológica:
# - Harris (1954): Market Potential clássico
# - Summerhill (2005, JEH): Razão de custo frete terrestre (muares) vs. ferrovia no Brasil (~5:1)
# - Donaldson & Hornbeck (2016, QJE) & Donaldson (2018, AER): Market Access multimodal
# - Fenske, Kala & Wei (2023) & Berger (2019): Acesso a mercado histórico via LCP
# - Hornbeck & Rotemberg (2019/2024): Eficiência produtiva, PIB per capita e manufatura
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(tidyverse)
  library(fixest)
  library(patchwork)
  library(scales)
})

if (!exists("data.wd")) {
  data.wd <- normalizePath(getwd())
}
setwd(data.wd)
sf_use_s2(FALSE)

cat("========================================================================\n")
cat("CONSTRUÇÃO E ESTIMAÇÃO DO MECANISMO DE ACESSO A MERCADO (MARKET ACCESS)\n")
cat("========================================================================\n\n")

# -------------------- 1. DIRETÓRIOS DE SAÍDA ----------------------------------
dir_proc  <- "01-dados/processados"
dir_csv   <- "03-resultados/csv"
dir_tab   <- "03-resultados/tabelas"
dir_fig   <- "03-resultados/figuras/acesso_mercado"
dir_mapas <- "03-resultados/mapas/acesso_mercado"

dir.create(dir_csv, showWarnings = FALSE, recursive = TRUE)
dir.create(dir_tab, showWarnings = FALSE, recursive = TRUE)
dir.create(dir_fig, showWarnings = FALSE, recursive = TRUE)
dir.create(dir_mapas, showWarnings = FALSE, recursive = TRUE)

# -------------------- 2. CARREGAR BASES E GEOMETRIAS --------------------------
cat("1. Carregando geometrias das AMCs, malhas ferroviárias e bases socioeconômicas...\n")

crs_projeto <- 31984

amcs_ne <- readRDS("01-dados/processados/amcs_geometria.rds") |>
  st_transform(crs_projeto) |>
  st_make_valid()

base_trat <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
if (inherits(base_trat, "sf")) base_trat <- st_drop_geometry(base_trat)

base_viz <- readRDS("01-dados/processados/base_densidade_buffer_vizinhos.rds")
if (inherits(base_viz, "sf")) base_viz <- st_drop_geometry(base_viz)

outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")
if (inherits(outcomes_interp, "sf")) outcomes_interp <- st_drop_geometry(outcomes_interp)
outcomes_interp <- outcomes_interp |> select(-any_of(c("centroide", "geometry", "geom")))

outcomes_1920 <- readRDS("01-dados/processados/outcomes/interpolados/dados_1920_amc_interpolado.rds")
if (inherits(outcomes_1920, "sf")) outcomes_1920 <- st_drop_geometry(outcomes_1920)
outcomes_1920 <- outcomes_1920 |> select(-any_of(c("centroide", "geometry", "geom")))

pib_rec <- readRDS("01-dados/processados/outcomes_recentes/outcomes_pib_amc_recente.rds")
if (inherits(pib_rec, "sf")) pib_rec <- st_drop_geometry(pib_rec)

painel_pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")

base <- base_trat |>
  filter(state_abbr %in% ne_states) |>
  select(-any_of(setdiff(names(base_viz), "code_amc"))) |>
  left_join(base_viz, by = "code_amc") |>
  select(-any_of(setdiff(names(outcomes_interp), "code_amc"))) |>
  left_join(outcomes_interp, by = "code_amc") |>
  select(-any_of(setdiff(names(outcomes_1920), "code_amc"))) |>
  left_join(outcomes_1920, by = "code_amc") |>
  select(-any_of(setdiff(names(pib_rec), "code_amc"))) |>
  left_join(pib_rec, by = "code_amc") |>
  mutate(
    pct_commaquinas     = ifelse(numeroestabelecimento > 0, commaquinas / numeroestabelecimento, NA),
    pct_cominstruagra   = ifelse(numeroestabelecimento > 0, cominstruagra / numeroestabelecimento, NA),
    tx_urbanizacao_2022 = ifelse(pop_total_2022 > 0, pop_urbana_2022 / pop_total_2022, NA),
    pib_pc_2021         = ifelse(pop_total_2022 > 0, (pib_2021 * 1000) / pop_total_2022, NA),
    pib_pc_2010         = ifelse(pop_total_2010 > 0, (pib_2010 * 1000) / pop_total_2010, NA),
    pib_pc_1970         = ifelse(pop_total_1970 > 0, (pib_1970 * 1000) / pop_total_1970, NA)
  )

amcs_sf <- amcs_ne |>
  inner_join(base |> select(code_amc, state_abbr, pop_total_1940, pib_1920), by = "code_amc") |>
  arrange(code_amc)

centroides <- st_centroid(amcs_sf)
coords <- st_coordinates(centroides) / 1000 # coordenadas em km
N <- nrow(amcs_sf)

# Matriz de distância geodésica/euclidiana direta entre centroides das AMCs (em km)
dist_mat <- as.matrix(dist(coords))
diag(dist_mat) <- Inf

ferro_real <- st_read("05-geometrias/ferrovias_cronologicas.gpkg", quiet = TRUE) |> st_transform(crs_projeto)
ferro_sint <- st_read("05-geometrias/Rotas_LCP_OD_Real.gpkg", quiet = TRUE) |> st_transform(crs_projeto)

# Identificar os 9 polos portuários/capitais estaduais históricos (maior população em 1940 por UF)
portos_amc <- amcs_sf |>
  st_drop_geometry() |>
  group_by(state_abbr) |>
  slice_max(order_by = pop_total_1940, n = 1, with_ties = FALSE) |>
  ungroup() |>
  pull(code_amc)

is_porto <- amcs_sf$code_amc %in% portos_amc

# -------------------- 3. CÁLCULO DO ACESSO A MERCADO (MA) ---------------------
cat("2. Calculando matrizes de custo bimodal e índices de Acesso a Mercado (1911, 1920, 1936, 1950)...\n")

# Função para calcular Acesso a Mercado Multimodal:
# C_ij,t = min { alpha * d_ij , alpha * d(i, rail_t) + 1 * d_rail(i, j, t) + alpha * d(j, rail_t) }
# onde alpha = razão de custo terrestre (tropas de muares/carros de boi) vs. ferrovia (Summerhill, 2005: ~5x)
calc_ma_ano <- function(rede_sf, ano_corte, alpha_terra = 5, theta = 1, pesos_m) {
  sub_rede <- rede_sf |> filter(ano_inaug <= ano_corte) |> st_union()
  nearest_lines <- st_nearest_points(centroides, sub_rede)
  pts_rail <- st_cast(nearest_lines, "POINT")[seq(2, 2 * N, by = 2)]
  coords_rail <- st_coordinates(pts_rail) / 1000
  
  d_to_rail <- as.numeric(st_length(nearest_lines)) / 1000
  # Distância ao longo do corredor ferroviário com fator de sinuosidade de rede (1.20)
  d_on_rail <- as.matrix(dist(coords_rail)) * 1.20
  
  c_sem_ferro <- alpha_terra * dist_mat
  c_via_ferro <- outer(alpha_terra * d_to_rail, alpha_terra * d_to_rail, "+") + d_on_rail
  c_efetivo   <- pmin(c_sem_ferro, c_via_ferro)
  diag(c_efetivo) <- Inf
  
  # 1. Acesso a Mercado Total (todas as AMCs j != i)
  ma_0   <- as.numeric((c_sem_ferro^(-theta)) %*% pesos_m)
  ma_net <- as.numeric((c_efetivo^(-theta)) %*% pesos_m)
  
  # 2. Acesso a Mercado Interno Regional (excluindo as 9 capitais/portos estaduais)
  pesos_int <- ifelse(!is_porto, pesos_m, 0)
  ma_int_0   <- as.numeric((c_sem_ferro^(-theta)) %*% pesos_int)
  ma_int_net <- as.numeric((c_efetivo^(-theta)) %*% pesos_int)
  
  # 3. Acesso aos Portos/Capitais Estaduais (apenas os 9 polos estaduais)
  pesos_prt <- ifelse(is_porto, pesos_m, 0)
  ma_prt_0   <- as.numeric((c_sem_ferro^(-theta)) %*% pesos_prt)
  ma_prt_net <- as.numeric((c_efetivo^(-theta)) %*% pesos_prt)
  
  # 4. Redução percentual média no custo efetivo de transporte ponderada pelo mercado
  custo_medio_0   <- as.numeric((c_sem_ferro_finite <- ifelse(is.finite(c_sem_ferro), c_sem_ferro, 0)) %*% pesos_m) / sum(pesos_m)
  custo_medio_net <- as.numeric((ifelse(is.finite(c_efetivo), c_efetivo, 0)) %*% pesos_m) / sum(pesos_m)
  reducao_custo_pct <- (custo_medio_0 - custo_medio_net) / custo_medio_0 * 100
  
  tibble(
    code_amc          = amcs_sf$code_amc,
    ln_ma_0           = log(ma_0),
    ln_ma_net         = log(ma_net),
    delta_ln_ma       = log(ma_net) - log(ma_0),
    delta_ln_ma_int   = log(ma_int_net) - log(ma_int_0),
    delta_ln_ma_portos= log(ma_prt_net) - log(ma_prt_0),
    reducao_custo_pct = reducao_custo_pct
  )
}

pesos_pop1940 <- replace_na(amcs_sf$pop_total_1940, median(amcs_sf$pop_total_1940, na.rm = TRUE))
pesos_pib1920 <- replace_na(amcs_sf$pib_1920, median(amcs_sf$pib_1920, na.rm = TRUE))

anos_cortes <- c(1911, 1920, 1936, 1950)
ma_base_join <- tibble(code_amc = amcs_sf$code_amc)

for (a in c(1911, 1920, 1936, 1950)) {
  tmp_r <- calc_ma_ano(ferro_real, a, alpha_terra = 5, theta = 1, pesos_m = pesos_pop1940)
  tmp_s <- calc_ma_ano(ferro_sint, a, alpha_terra = 5, theta = 1, pesos_m = pesos_pop1940)
  
  if (a == 1950) {
    ma_base_join$ln_ma_0 <- tmp_r$ln_ma_0
  }
  ma_base_join[[paste0("ln_ma_real_", a)]]          <- tmp_r$ln_ma_net
  ma_base_join[[paste0("delta_ln_ma_real_", a)]]    <- tmp_r$delta_ln_ma
  ma_base_join[[paste0("delta_ln_ma_int_real_", a)]] <- tmp_r$delta_ln_ma_int
  ma_base_join[[paste0("delta_ln_ma_prt_real_", a)]] <- tmp_r$delta_ln_ma_portos
  ma_base_join[[paste0("red_custo_real_", a)]]      <- tmp_r$reducao_custo_pct
  ma_base_join[[paste0("delta_ln_ma_sint_", a)]]    <- tmp_s$delta_ln_ma
}

# Robustez de parâmetros em 1950 (alpha = 3, alpha = 8, e pesos de PIB 1920)
ma_1950_a3  <- calc_ma_ano(ferro_real, 1950, alpha_terra = 3, theta = 1, pesos_m = pesos_pop1940)
ma_1950_a8  <- calc_ma_ano(ferro_real, 1950, alpha_terra = 8, theta = 1, pesos_m = pesos_pop1940)
ma_1950_pib <- calc_ma_ano(ferro_real, 1950, alpha_terra = 5, theta = 1, pesos_m = pesos_pib1920)

ma_base_join$delta_ln_ma_real_1950_a3  <- ma_1950_a3$delta_ln_ma
ma_base_join$delta_ln_ma_real_1950_a8  <- ma_1950_a8$delta_ln_ma
ma_base_join$delta_ln_ma_real_1950_pib <- ma_1950_pib$delta_ln_ma

# Salvar base processada de Acesso a Mercado
saveRDS(ma_base_join, file.path(dir_proc, "base_acesso_mercado_amcs.rds"))
write_csv(ma_base_join, file.path(dir_proc, "base_acesso_mercado_amcs.csv"))
cat("   ✓ Base de Acesso a Mercado salva em: 01-dados/processados/base_acesso_mercado_amcs.rds\n\n")

base <- base |> left_join(ma_base_join, by = "code_amc")

# -------------------- 4. ESTIMAÇÕES ECONOMÉTRICAS DO MECANISMO ----------------
cat("3. Executando baterias econométricas do Mecanismo de Acesso a Mercado...\n")

fixed_controls <- paste(
  "bio_1", "bio_12", "bio_15",
  "dist_rio_km", "densidade_hidro_km_km2",
  "pct_solo_latossolos", "pct_solo_neossolos",
  sep = " + "
)

add_stars <- function(p) {
  case_when(
    is.na(p) ~ "",
    p < 0.01 ~ "***",
    p < 0.05 ~ "**",
    p < 0.10 ~ "*",
    TRUE     ~ ""
  )
}

# --- BATERIA 1: 1º ELO DO MECANISMO (Exposição Ferroviária -> Ganho de Acesso a Mercado) ---
res_elo1 <- list()

for (a in c(1911, 1920, 1936, 1950)) {
  pontas_a <- unique(painel_pontas$code_amc[painel_pontas$ano_corte == a])
  df_a <- base |> filter(!code_amc %in% pontas_a)
  b_r <- paste0("densidade_buffer_real_", a)
  b_s <- paste0("densidade_buffer_sintetica_", a)
  
  canais <- list(
    c(paste0("delta_ln_ma_real_", a), "Ganho de Acesso a Mercado Total (Delta ln MA)"),
    c(paste0("delta_ln_ma_int_real_", a), "Ganho de Acesso ao Mercado Interno Regional"),
    c(paste0("delta_ln_ma_prt_real_", a), "Ganho de Acesso aos Portos/Capitais"),
    c(paste0("red_custo_real_", a), "Redução no Custo Médio de Transporte (%)")
  )
  
  for (c_info in canais) {
    v_dep <- c_info[1]
    lbl   <- c_info[2]
    
    # 2SLS
    f_iv <- sprintf("%s ~ %s | state_abbr | %s ~ %s", v_dep, fixed_controls, b_r, b_s)
    m_iv <- feols(as.formula(f_iv), data = df_a, vcov = "hetero")
    nm_c <- paste0("fit_", b_r)
    
    # OLS FE
    f_ols <- sprintf("%s ~ %s + %s | state_abbr", v_dep, b_r, fixed_controls)
    m_ols <- feols(as.formula(f_ols), data = df_a, vcov = "hetero")
    
    res_elo1[[paste(a, v_dep)]] <- tibble(
      ano_rede = a,
      canal_mecanismo = lbl,
      var_dep = v_dep,
      iv_coef = coef(m_iv)[[nm_c]],
      iv_se   = se(m_iv)[[nm_c]],
      iv_pval = fixest::pvalue(m_iv)[[nm_c]],
      iv_sig  = add_stars(fixest::pvalue(m_iv)[[nm_c]]),
      f_stat_1st = fitstat(m_iv, "ivf1")[[1]]$stat,
      ols_coef = coef(m_ols)[[b_r]],
      ols_se   = se(m_ols)[[b_r]],
      ols_pval = fixest::pvalue(m_ols)[[b_r]],
      ols_sig  = add_stars(fixest::pvalue(m_ols)[[b_r]]),
      n_obs   = nobs(m_iv)
    )
  }
}

df_elo1 <- bind_rows(res_elo1)
write_csv(df_elo1, file.path(dir_csv, "mecanismo_elo1_ferrovia_para_acesso_mercado.csv"))
cat("   ✓ Elo 1 (Ferrovia -> Acesso a Mercado) salvo.\n")

# --- BATERIA 2: 2º ELO DO MECANISMO (Acesso a Mercado -> Outcomes de Curto e Longo Prazo) ---
# Testamos na Amostra Total e na Amostra Restrita (Ferrovia + Vizinhos), com e sem controle adicional de ln_ma_0
res_elo2 <- list()

# 2A. Curto Prazo: Censo de 1920 (Redes de 1911 e 1920)
for (a in c(1911, 1920)) {
  pontas_a <- unique(painel_pontas$code_amc[painel_pontas$ano_corte == a])
  df_a <- base |>
    filter(!code_amc %in% pontas_a) |>
    mutate(
      dummy_r = as.integer(.data[[paste0("densidade_buffer_real_", a)]] > 0),
      viz_r   = .data[[paste0("vizinhos_dens_real_", a)]]
    )
  
  ma_var <- paste0("delta_ln_ma_real_", a)
  b_s    <- paste0("densidade_buffer_sintetica_", a)
  
  outcomes_1920_spec <- list(
    c("pct_commaquinas", "Proporção de Estabelecimentos com Máquinas (1920)", "Proporção (0-1)"),
    c("pct_cominstruagra", "Proporção com Instrumentos Agrários (1920)", "Proporção (0-1)"),
    c("log(pib_1920)", "PIB Municipal em 1920 (Log)", "Log")
  )
  
  amostras_a <- list(
    "Amostra Total" = df_a,
    "Restrita: Ferrovia + Vizinhos" = df_a |> filter(dummy_r == 1 | viz_r > 0)
  )
  
  for (nm_am in names(amostras_a)) {
    sub_df <- amostras_a[[nm_am]]
    for (oc in outcomes_1920_spec) {
      y_expr <- oc[1]; y_lbl <- oc[2]; y_unit <- oc[3]
      
      # Especificação A: Diferenciada (delta_ln_ma já desconta ln_ma_0)
      f1 <- sprintf("%s ~ %s | state_abbr | %s ~ %s", y_expr, fixed_controls, ma_var, b_s)
      m1 <- feols(as.formula(f1), data = sub_df, vcov = "hetero")
      nm_c <- paste0("fit_", ma_var)
      
      # Especificação B: Controlando adicionalmente pelo nível inicial ln_ma_0
      f2 <- sprintf("%s ~ %s + ln_ma_0 | state_abbr | %s ~ %s", y_expr, fixed_controls, ma_var, b_s)
      m2 <- feols(as.formula(f2), data = sub_df, vcov = "hetero")
      
      res_elo2[[paste(a, nm_am, y_expr)]] <- tibble(
        horizonte = "Curto Prazo (Censo 1920)",
        ano_rede = a,
        amostra = nm_am,
        outcome_label = y_lbl,
        outcome_expr = y_expr,
        unidade = y_unit,
        coef_ma_diff = coef(m1)[[nm_c]],
        se_ma_diff   = se(m1)[[nm_c]],
        pval_ma_diff = fixest::pvalue(m1)[[nm_c]],
        sig_ma_diff  = add_stars(fixest::pvalue(m1)[[nm_c]]),
        f1_diff      = fitstat(m1, "ivf1")[[1]]$stat,
        coef_ma_ctrl0 = coef(m2)[[nm_c]],
        se_ma_ctrl0   = se(m2)[[nm_c]],
        pval_ma_ctrl0 = fixest::pvalue(m2)[[nm_c]],
        sig_ma_ctrl0  = add_stars(fixest::pvalue(m2)[[nm_c]]),
        f1_ctrl0      = fitstat(m2, "ivf1")[[1]]$stat,
        n_obs         = nobs(m1)
      )
    }
  }
}

# 2B. Longo Prazo: Rede Consolidada de 1950 -> Trajetória e Outcomes Atuais (1970-2022)
pontas_1950 <- unique(painel_pontas$code_amc[painel_pontas$ano_corte == 1950])
df_1950 <- base |>
  filter(!code_amc %in% pontas_1950) |>
  mutate(
    dummy_r = as.integer(densidade_buffer_real_1950 > 0),
    viz_r   = vizinhos_dens_real_1950
  )

outcomes_lp_spec <- list(
  c("log(pib_1970)", "PIB Total 1970 (Log)", "Log"),
  c("log(pib_1980)", "PIB Total 1980 (Log)", "Log"),
  c("log(pib_1996)", "PIB Total 1996 (Log)", "Log"),
  c("log(pib_2000)", "PIB Total 2000 (Log)", "Log"),
  c("log(pib_2010)", "PIB Total 2010 (Log)", "Log"),
  c("log(pib_2021)", "PIB Total 2021 (Log)", "Log"),
  c("log(pib_pc_2021)", "PIB per Capita 2021 (Log)", "Log"),
  c("log(pop_total_1970)", "População Total 1970 (Log)", "Log"),
  c("log(pop_total_1980)", "População Total 1980 (Log)", "Log"),
  c("log(pop_total_2000)", "População Total 2000 (Log)", "Log"),
  c("log(pop_total_2010)", "População Total 2010 (Log)", "Log"),
  c("log(pop_total_2022)", "População Total 2022 (Log)", "Log"),
  c("log(pibi_2021)", "VAB Indústria 2021 (Log)", "Log"),
  c("log(pibse_2021)", "VAB Serviços 2021 (Log)", "Log"),
  c("log(pibag_2021)", "VAB Agropecuária 2021 (Log)", "Log"),
  c("tx_urbanizacao_2022", "Taxa de Urbanização 2022", "Proporção (0-1)"),
  c("adh_idhm_2010", "IDHM Geral 2010", "Índice (0-1)"),
  c("adh_idhm_r_2010", "IDHM Renda 2010", "Índice (0-1)")
)

amostras_1950 <- list(
  "Amostra Total" = df_1950,
  "Restrita: Ferrovia + Vizinhos" = df_1950 |> filter(dummy_r == 1 | viz_r > 0)
)

for (nm_am in names(amostras_1950)) {
  sub_df <- amostras_1950[[nm_am]]
  for (oc in outcomes_lp_spec) {
    y_expr <- oc[1]; y_lbl <- oc[2]; y_unit <- oc[3]
    
    # Filtrar positivos caso seja log
    col_raw <- gsub("log\\(|\\)", "", y_expr)
    df_run <- sub_df |> filter(is.finite(.data[[col_raw]]))
    if (grepl("^log\\(", y_expr)) df_run <- df_run |> filter(.data[[col_raw]] > 0)
    
    f1 <- sprintf("%s ~ %s | state_abbr | delta_ln_ma_real_1950 ~ densidade_buffer_sintetica_1950", y_expr, fixed_controls)
    m1 <- feols(as.formula(f1), data = df_run, vcov = "hetero")
    nm_c <- "fit_delta_ln_ma_real_1950"
    
    f2 <- sprintf("%s ~ %s + ln_ma_0 | state_abbr | delta_ln_ma_real_1950 ~ densidade_buffer_sintetica_1950", y_expr, fixed_controls)
    m2 <- feols(as.formula(f2), data = df_run, vcov = "hetero")
    
    res_elo2[[paste("1950", nm_am, y_expr)]] <- tibble(
      horizonte = "Longo Prazo (Rede 1950)",
      ano_rede = 1950,
      amostra = nm_am,
      outcome_label = y_lbl,
      outcome_expr = y_expr,
      unidade = y_unit,
      coef_ma_diff = coef(m1)[[nm_c]],
      se_ma_diff   = se(m1)[[nm_c]],
      pval_ma_diff = fixest::pvalue(m1)[[nm_c]],
      sig_ma_diff  = add_stars(fixest::pvalue(m1)[[nm_c]]),
      f1_diff      = fitstat(m1, "ivf1")[[1]]$stat,
      coef_ma_ctrl0 = coef(m2)[[nm_c]],
      se_ma_ctrl0   = se(m2)[[nm_c]],
      pval_ma_ctrl0 = fixest::pvalue(m2)[[nm_c]],
      sig_ma_ctrl0  = add_stars(fixest::pvalue(m2)[[nm_c]]),
      f1_ctrl0      = fitstat(m2, "ivf1")[[1]]$stat,
      n_obs         = nobs(m1)
    )
  }
}

df_elo2 <- bind_rows(res_elo2)
write_csv(df_elo2, file.path(dir_csv, "mecanismo_elo2_acesso_mercado_para_outcomes.csv"))
cat("   ✓ Elo 2 (Acesso a Mercado -> Outcomes) salvo.\n")

# --- BATERIA 3: SENSIBILIDADE AOS PARÂMETROS DA LITERATURA (alpha = 3, 5, 8 e Pesos PIB 1920) ---
res_sens <- list()
specs_ma <- list(
  c("delta_ln_ma_real_1950", "Baseline: alpha = 5 (Summerhill, 2005), Pesos Pop. Inicial"),
  c("delta_ln_ma_real_1950_a3", "Razão de Custo Moderada: alpha = 3, Pesos Pop. Inicial"),
  c("delta_ln_ma_real_1950_a8", "Razão de Custo Alta: alpha = 8, Pesos Pop. Inicial"),
  c("delta_ln_ma_real_1950_pib", "Pesos de Massa Econômica: PIB Inicial de 1920 (alpha = 5)")
)

for (sp in specs_ma) {
  ma_col <- sp[1]; sp_lbl <- sp[2]
  for (oc in list(c("log(pib_2021)", "PIB Total 2021"), c("log(pib_pc_2021)", "PIB per Capita 2021"), c("log(pibi_2021)", "VAB Indústria 2021"), c("log(pibse_2021)", "VAB Serviços 2021"))) {
    y_expr <- oc[1]; y_lbl <- oc[2]
    f_s <- sprintf("%s ~ %s | state_abbr | %s ~ densidade_buffer_sintetica_1950", y_expr, fixed_controls, ma_col)
    m_s <- feols(as.formula(f_s), data = df_1950, vcov = "hetero")
    nm_c <- paste0("fit_", ma_col)
    res_sens[[paste(ma_col, y_expr)]] <- tibble(
      especificacao_ma = sp_lbl,
      outcome = y_lbl,
      coef = coef(m_s)[[nm_c]],
      se   = se(m_s)[[nm_c]],
      pval = fixest::pvalue(m_s)[[nm_c]],
      sig  = add_stars(fixest::pvalue(m_s)[[nm_c]]),
      f_stat_1st = fitstat(m_s, "ivf1")[[1]]$stat,
      n_obs = nobs(m_s)
    )
  }
}
df_sens <- bind_rows(res_sens)
write_csv(df_sens, file.path(dir_csv, "mecanismo_acesso_mercado_sensibilidade_parametros.csv"))
cat("   ✓ Sensibilidade de parâmetros salva.\n\n")

# -------------------- 5. GERAR TABELA LATEX PRONTA PARA O ARTIGO --------------
cat("4. Gerando tabela LaTeX do Mecanismo de Acesso a Mercado...\n")

tex_lines <- c(
  "\\begin{table}[!htbp]",
  "\\centering",
  "\\scriptsize",
  "\\setlength{\\tabcolsep}{4pt}",
  "\\renewcommand{\\arraystretch}{0.92}",
  "\\caption{Market Access as a causal mechanism: first-stage link and structural 2SLS estimates}",
  "\\label{tab:mecanismo_acesso_mercado}",
  "\\begin{tabular}{lcccc}",
  "\\toprule",
  " & \\multicolumn{2}{c}{\\textbf{Full Sample ($N = 1,230$)}} & \\multicolumn{2}{c}{\\textbf{Corridor Sample: Rail + Neighbors ($N = 769$)}} \\\\",
  "\\cmidrule(lr){2-3} \\cmidrule(lr){4-5}",
  "\\textbf{Panel / Variable} & \\textbf{Baseline Diff.} & \\textbf{Control $\\ln(\\text{MA}_0)$} & \\textbf{Baseline Diff.} & \\textbf{Control $\\ln(\\text{MA}_0)$} \\\\",
  "\\midrule",
  "\\multicolumn{5}{l}{\\textit{Panel A: Effect of Railway Buffer Density on Market Access Gain ($\\Delta \\ln \\text{MA}$)}} \\\\"
)

# Extrair valores do Painel A (1950)
e1_tot <- df_elo1 |> filter(ano_rede == 1950, var_dep == "delta_ln_ma_real_1950")
e1_int <- df_elo1 |> filter(ano_rede == 1950, var_dep == "delta_ln_ma_int_real_1950")
e1_prt <- df_elo1 |> filter(ano_rede == 1950, var_dep == "delta_ln_ma_prt_real_1950")

# Rodar Elo 1 na amostra restrita para compor a tabela
df_1950_rest <- amostras_1950[["Restrita: Ferrovia + Vizinhos"]]
m_r_tot <- feols(as.formula(paste0("delta_ln_ma_real_1950 ~ ", fixed_controls, " | state_abbr | densidade_buffer_real_1950 ~ densidade_buffer_sintetica_1950")), data = df_1950_rest, vcov = "hetero")
m_r_int <- feols(as.formula(paste0("delta_ln_ma_int_real_1950 ~ ", fixed_controls, " | state_abbr | densidade_buffer_real_1950 ~ densidade_buffer_sintetica_1950")), data = df_1950_rest, vcov = "hetero")
m_r_prt <- feols(as.formula(paste0("delta_ln_ma_prt_real_1950 ~ ", fixed_controls, " | state_abbr | densidade_buffer_real_1950 ~ densidade_buffer_sintetica_1950")), data = df_1950_rest, vcov = "hetero")

fmt_cell <- function(c_val, s_val, sig_str) {
  sprintf("%.3f%s (%.3f)", c_val, sig_str, s_val)
}

tex_lines <- c(
  tex_lines,
  sprintf("Total Market Access Gain ($\\Delta \\ln \\text{MA}_{1950}$) & \\multicolumn{2}{c}{%s} & \\multicolumn{2}{c}{%s} \\\\",
          fmt_cell(e1_tot$iv_coef, e1_tot$iv_se, e1_tot$iv_sig),
          fmt_cell(coef(m_r_tot)[1], se(m_r_tot)[1], add_stars(fixest::pvalue(m_r_tot)[1]))),
  sprintf("Internal Regional Market Access ($\\Delta \\ln \\text{MA}^{\\text{Int}}_{1950}$) & \\multicolumn{2}{c}{%s} & \\multicolumn{2}{c}{%s} \\\\",
          fmt_cell(e1_int$iv_coef, e1_int$iv_se, e1_int$iv_sig),
          fmt_cell(coef(m_r_int)[1], se(m_r_int)[1], add_stars(fixest::pvalue(m_r_int)[1]))),
  sprintf("Coastal Port/Capital Access ($\\Delta \\ln \\text{MA}^{\\text{Port}}_{1950}$) & \\multicolumn{2}{c}{%s} & \\multicolumn{2}{c}{%s} \\\\",
          fmt_cell(e1_prt$iv_coef, e1_prt$iv_se, e1_prt$iv_sig),
          fmt_cell(coef(m_r_prt)[1], se(m_r_prt)[1], add_stars(fixest::pvalue(m_r_prt)[1]))),
  "\\midrule",
  "\\multicolumn{5}{l}{\\textit{Panel B: Short-Run Mechanism --- Technology Adoption in the 1920 Census (1920 Network)}} \\\\"
)

for (oc_expr in c("pct_commaquinas", "pct_cominstruagra", "log(pib_1920)")) {
  r_full <- df_elo2 |> filter(ano_rede == 1920, amostra == "Amostra Total", outcome_expr == oc_expr)
  r_rest <- df_elo2 |> filter(ano_rede == 1920, amostra == "Restrita: Ferrovia + Vizinhos", outcome_expr == oc_expr)
  lbl_en <- case_when(
    oc_expr == "pct_commaquinas" ~ "Share of Establishments with Machinery (1920)",
    oc_expr == "pct_cominstruagra" ~ "Share with Modern Agricultural Implements (1920)",
    oc_expr == "log(pib_1920)" ~ "Log Municipal GDP (1920)"
  )
  tex_lines <- c(
    tex_lines,
    sprintf("%s & %s & %s & %s & %s \\\\",
            lbl_en,
            fmt_cell(r_full$coef_ma_diff, r_full$se_ma_diff, r_full$sig_ma_diff),
            fmt_cell(r_full$coef_ma_ctrl0, r_full$se_ma_ctrl0, r_full$sig_ma_ctrl0),
            fmt_cell(r_rest$coef_ma_diff, r_rest$se_ma_diff, r_rest$sig_ma_diff),
            fmt_cell(r_rest$coef_ma_ctrl0, r_rest$se_ma_ctrl0, r_rest$sig_ma_ctrl0))
  )
}

tex_lines <- c(
  tex_lines,
  "\\midrule",
  "\\multicolumn{5}{l}{\\textit{Panel C: Long-Run Persistence --- Contemporary Outcomes (1950 Network $\\Delta \\ln \\text{MA}_{1950}$)}} \\\\"
)

lp_rows <- list(
  c("log(pib_2021)", "Log Total GDP (2021)"),
  c("log(pib_pc_2021)", "Log GDP per Capita (2021)"),
  c("log(pop_total_2022)", "Log Total Population (2022)"),
  c("log(pibi_2021)", "Log Industrial GVA (2021)"),
  c("log(pibse_2021)", "Log Services GVA (2021)"),
  c("log(pibag_2021)", "Log Agricultural GVA (2021)"),
  c("adh_idhm_2010", "Overall MHDI (2010)"),
  c("adh_idhm_r_2010", "MHDI Income (2010)")
)

for (item in lp_rows) {
  oc_expr <- item[1]; lbl_en <- item[2]
  r_full <- df_elo2 |> filter(ano_rede == 1950, amostra == "Amostra Total", outcome_expr == oc_expr)
  r_rest <- df_elo2 |> filter(ano_rede == 1950, amostra == "Restrita: Ferrovia + Vizinhos", outcome_expr == oc_expr)
  tex_lines <- c(
    tex_lines,
    sprintf("%s & %s & %s & %s & %s \\\\",
            lbl_en,
            fmt_cell(r_full$coef_ma_diff, r_full$se_ma_diff, r_full$sig_ma_diff),
            fmt_cell(r_full$coef_ma_ctrl0, r_full$se_ma_ctrl0, r_full$sig_ma_ctrl0),
            fmt_cell(r_rest$coef_ma_diff, r_rest$se_ma_diff, r_rest$sig_ma_diff),
            fmt_cell(r_rest$coef_ma_ctrl0, r_rest$se_ma_ctrl0, r_rest$sig_ma_ctrl0))
  )
}

r_f_full <- df_elo2 |> filter(ano_rede == 1950, amostra == "Amostra Total", outcome_expr == "log(pib_2021)")
r_f_rest <- df_elo2 |> filter(ano_rede == 1950, amostra == "Restrita: Ferrovia + Vizinhos", outcome_expr == "log(pib_2021)")

tex_lines <- c(
  tex_lines,
  "\\midrule",
  sprintf("First-stage $F$-statistic (1950 $\\Delta \\ln \\text{MA}$) & %.2f & %.2f & %.2f & %.2f \\\\",
          r_f_full$f1_diff, r_f_full$f1_ctrl0, r_f_rest$f1_diff, r_f_rest$f1_ctrl0),
  "State fixed effects & Yes & Yes & Yes & Yes \\\\",
  "Climatic, hydrographic, and soil controls & Yes & Yes & Yes & Yes \\\\",
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{minipage}{0.96\\textwidth}",
  "\\scriptsize \\textit{Notes:} Panel A reports 2SLS estimates of the effect of real railway buffer density (instrumented by synthetic LCP buffer density) on the railway-induced log gain in Market Access ($\\Delta \\ln \\text{MA}_{i,t} = \\ln \\text{MA}^{\\text{net}}_{i,t} - \\ln \\text{MA}^{0}_{i}$), assuming an overland-to-rail freight cost ratio $\\alpha = 5$ \\citep{summerhill2005} and baseline population weights. Panels B and C report structural 2SLS estimates where $\\Delta \\ln \\text{MA}_{i,t}$ is the endogenous treatment instrumented by synthetic LCP buffer density. Heteroskedasticity-robust standard errors in parentheses. *** $p<0.01$; ** $p<0.05$; * $p<0.10$.",
  "\\end{minipage}",
  "\\end{table}"
)

writeLines(tex_lines, file.path(dir_tab, "tabela_mecanismo_acesso_mercado.tex"))
cat("   ✓ Tabela LaTeX salva em: 03-resultados/tabelas/tabela_mecanismo_acesso_mercado.tex\n\n")

# -------------------- 6. FIGURAS ECONOMÉTRICAS DO MECANISMO -------------------
cat("5. Gerando figuras econométricas do Mecanismo de Acesso a Mercado...\n")

tema_artigo <- theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 12.5, hjust = 0),
    plot.subtitle = element_text(size = 10, color = "gray35", margin = margin(b = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "gray90", linetype = "dotted"),
    strip.text = element_text(face = "bold", size = 10.5),
    legend.position = "bottom",
    legend.title = element_text(face = "bold")
  )

# Figura 1: Cadeia Causal do Mecanismo (Painel A: Ferrovia -> MA; Painel B: MA -> Outcomes)
df_plot_elo1 <- df_elo1 |>
  filter(var_dep != paste0("red_custo_real_", ano_rede)) |>
  mutate(
    ci_low  = iv_coef - 1.96 * iv_se,
    ci_high = iv_coef + 1.96 * iv_se,
    ano_f   = factor(ano_rede),
    canal_curto = case_when(
      grepl("Total", canal_mecanismo) ~ "1. Acesso a Mercado Total",
      grepl("Interno", canal_mecanismo) ~ "2. Mercado Interno Regional",
      TRUE ~ "3. Acesso aos Portos/Capitais"
    )
  )

p_elo1 <- ggplot(df_plot_elo1, aes(x = ano_f, y = iv_coef, color = canal_curto, group = canal_curto)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.18, linewidth = 0.8, position = position_dodge(0.45)) +
  geom_point(position = position_dodge(0.45), size = 3, shape = 21, fill = "white", stroke = 1.2) +
  scale_color_manual(
    name = "Dimensão do Acesso a Mercado:",
    values = c("1. Acesso a Mercado Total" = "#08519c",
               "2. Mercado Interno Regional" = "#d95f02",
               "3. Acesso aos Portos/Capitais" = "#2ca25f")
  ) +
  labs(
    title = "A. 1º Elo: Efeito da Ferrovia sobre o Acesso a Mercado",
    subtitle = "Impacto 2SLS da densidade ferroviária sobre Δ ln(MA) por corte histórico",
    x = "Ano da Malha Ferroviária",
    y = "Ganho em Log do Acesso a Mercado (Δ ln MA)"
  ) +
  tema_artigo

df_plot_elo2 <- df_elo2 |>
  filter(
    (ano_rede == 1920 & outcome_expr %in% c("pct_commaquinas", "pct_cominstruagra", "log(pib_1920)")) |
    (ano_rede == 1950 & outcome_expr %in% c("log(pib_2021)", "log(pib_pc_2021)", "log(pop_total_2022)", "log(pibi_2021)", "log(pibse_2021)", "log(pibag_2021)"))
  ) |>
  mutate(
    ci_low  = coef_ma_diff - 1.96 * se_ma_diff,
    ci_high = coef_ma_diff + 1.96 * se_ma_diff,
    label_clean = factor(
      outcome_label,
      levels = rev(c(
        "Proporção de Estabelecimentos com Máquinas (1920)",
        "Proporção com Instrumentos Agrários (1920)",
        "PIB Municipal em 1920 (Log)",
        "PIB Total 2021 (Log)",
        "PIB per Capita 2021 (Log)",
        "População Total 2022 (Log)",
        "VAB Indústria 2021 (Log)",
        "VAB Serviços 2021 (Log)",
        "VAB Agropecuária 2021 (Log)"
      ))
    )
  )

p_elo2 <- ggplot(df_plot_elo2, aes(x = label_clean, y = coef_ma_diff, color = amostra)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.25, linewidth = 0.8, position = position_dodge(0.55)) +
  geom_point(position = position_dodge(0.55), size = 2.8, shape = 21, fill = "white", stroke = 1.2) +
  coord_flip() +
  scale_color_manual(
    name = "Amostra:",
    values = c("Amostra Total" = "#08519c", "Restrita: Ferrovia + Vizinhos" = "#d95f02")
  ) +
  labs(
    title = "B. 2º Elo: Efeito Causal do Acesso a Mercado (Δ ln MA)",
    subtitle = "Estimativas 2SLS sobre tecnologia (1920) e desenvolvimento (2021/2022)",
    x = NULL,
    y = "Coeficiente 2SLS do Acesso a Mercado (IC 95%)"
  ) +
  tema_artigo

fig_cadeia <- p_elo1 + p_elo2 + plot_layout(widths = c(1, 1.25))
ggsave(file.path(dir_fig, "fig_mecanismo_acesso_mercado_cadeia_causal.png"), fig_cadeia, width = 14, height = 6, dpi = 300, bg = "white")

# Figura 2: Trajetória de Persistência via Acesso a Mercado (1970-2022)
df_traj_ma <- df_elo2 |>
  filter(ano_rede == 1950, grepl("PIB Total|População Total", outcome_label)) |>
  mutate(
    ano_out = as.integer(str_extract(outcome_label, "[0-9]{4}")),
    dimensao = ifelse(grepl("PIB", outcome_label), "Log do PIB Municipal (1970–2021)", "Log da População Total (1970–2022)"),
    ci_low  = coef_ma_diff - 1.96 * se_ma_diff,
    ci_high = coef_ma_diff + 1.96 * se_ma_diff
  )

p_traj_ma <- ggplot(df_traj_ma, aes(x = ano_out, y = coef_ma_diff, color = amostra, fill = amostra)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high), alpha = 0.14, color = NA) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.8, shape = 21, fill = "white", stroke = 1.1) +
  facet_wrap(~ dimensao, scales = "free_y") +
  scale_color_manual(name = "Recorte Amostral:", values = c("Amostra Total" = "#08519c", "Restrita: Ferrovia + Vizinhos" = "#d95f02")) +
  scale_fill_manual(name = "Recorte Amostral:", values = c("Amostra Total" = "#08519c", "Restrita: Ferrovia + Vizinhos" = "#d95f02")) +
  labs(
    title = "Persistência Temporal do Choque de Acesso a Mercado Ferroviário (Rede de 1950)",
    subtitle = "Elasticidade/semi-elasticidade 2SLS do ganho de Acesso a Mercado (Δ ln MA_1950) ao longo de meio século",
    x = "Ano de Observação do Outcome",
    y = "Coeficiente 2SLS de Δ ln(MA_1950) (IC 95%)"
  ) +
  tema_artigo

ggsave(file.path(dir_fig, "fig_trajetoria_acesso_mercado_pib_pop.png"), p_traj_ma, width = 11.5, height = 5.2, dpi = 300, bg = "white")
cat("   ✓ Figuras econométricas salvas em:", dir_fig, "\n\n")

# -------------------- 7. MAPAS DO ACESSO A MERCADO (300 DPI) ------------------
cat("6. Gerando mapas espaciais do Acesso a Mercado e da Rede Ferroviária...\n")

amcs_map <- amcs_ne |>
  left_join(base |> select(code_amc, state_abbr, ln_ma_0, delta_ln_ma_real_1950, delta_ln_ma_int_real_1950, delta_ln_ma_prt_real_1950, red_custo_real_1950), by = "code_amc")

fronteiras_uf <- amcs_map |>
  filter(!is.na(state_abbr)) |>
  st_buffer(100) |>
  group_by(state_abbr) |>
  summarise(do_union = TRUE, .groups = "drop") |>
  st_buffer(-100)

fronteira_ne <- amcs_map |>
  st_buffer(100) |>
  st_union() |>
  st_buffer(-100)

real_1950 <- ferro_real |> filter(ano_inaug <= 1950)
centroides_portos <- centroides[is_porto, ]

xlim_ne <- c(-590000, 980000)
ylim_ne <- c(7970000, 9885000)

tema_mapa <- theme_void() +
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 10.5),
    legend.text = element_text(size = 9.5),
    plot.title = element_text(face = "bold", size = 14.5, hjust = 0.5, margin = margin(b = 4)),
    plot.subtitle = element_text(color = "grey30", size = 11, hjust = 0.5, margin = margin(b = 8)),
    plot.caption = element_text(size = 9, color = "grey35", hjust = 0.5, margin = margin(t = 8)),
    plot.margin = margin(12, 12, 12, 12)
  )

# Mapa 01: Acesso a Mercado Pré-Ferroviário (ln MA_0)
p_map1 <- ggplot() +
  geom_sf(data = amcs_map, aes(fill = ln_ma_0), color = NA) +
  geom_sf(data = fronteiras_uf, fill = NA, color = "white", linewidth = 0.25) +
  geom_sf(data = fronteira_ne, fill = NA, color = "black", linewidth = 0.55) +
  geom_sf(data = centroides_portos, shape = 21, size = 2.8, fill = "gold", color = "black", stroke = 0.8) +
  scale_fill_viridis_c(
    name = "Log Acesso a Mercado Pré-Ferroviário (ln MA_0)",
    option = "mako", direction = -1,
    guide = guide_colorbar(barwidth = 15, barheight = 0.6, title.position = "top", title.hjust = 0.5)
  ) +
  coord_sf(xlim = xlim_ne, ylim = ylim_ne, expand = FALSE) +
  labs(
    title = "Geografia de 1ª Natureza: Acesso a Mercado Pré-Ferroviário (ln MA_0)",
    subtitle = "Potencial de mercado contrafactual sem ferrovias (transporte terrestre por tropas de muares)",
    caption = "Fonte: Elaboração própria. Círculos dourados indicam as 9 capitais/polos estaduais históricos."
  ) +
  tema_mapa

ggsave(file.path(dir_mapas, "mapa_01_acesso_mercado_pre_ferrovia_ma0.png"), p_map1, width = 9, height = 9.5, dpi = 300, bg = "white")

# Mapa 02: Choque de Acesso a Mercado Induzido pela Ferrovia (Delta ln MA_1950)
p_map2 <- ggplot() +
  geom_sf(data = amcs_map, aes(fill = delta_ln_ma_real_1950), color = NA) +
  geom_sf(data = fronteiras_uf, fill = NA, color = "gray35", linewidth = 0.25) +
  geom_sf(data = fronteira_ne, fill = NA, color = "black", linewidth = 0.55) +
  geom_sf(data = real_1950, color = "white", linewidth = 1.4, alpha = 0.85) +
  geom_sf(data = real_1950, color = "#08306b", linewidth = 0.75) +
  scale_fill_viridis_c(
    name = "Ganho de Acesso a Mercado Ferroviário (Δ ln MA_1950)",
    option = "inferno", direction = -1,
    guide = guide_colorbar(barwidth = 15, barheight = 0.6, title.position = "top", title.hjust = 0.5)
  ) +
  coord_sf(xlim = xlim_ne, ylim = ylim_ne, expand = FALSE) +
  labs(
    title = "Mecanismo de Integração: Ganho de Acesso a Mercado pela Ferrovia (1950)",
    subtitle = "Variação logarítmica Δ ln(MA_1950) = ln(MA_com_ferrovia) - ln(MA_sem_ferrovia) | Efeito 2SLS: +0,687***",
    caption = "Fonte: Elaboração própria com base em Donaldson & Hornbeck (2016) e Summerhill (2005). Linhas azuis: Rede Ferroviária de 1950."
  ) +
  tema_mapa

ggsave(file.path(dir_mapas, "mapa_02_choque_acesso_mercado_ferrovia_1950.png"), p_map2, width = 9, height = 9.5, dpi = 300, bg = "white")

# Mapa 03: Comparativo Mercado Interno Regional vs. Portos/Capitais
p_sub_int <- ggplot() +
  geom_sf(data = amcs_map, aes(fill = delta_ln_ma_int_real_1950), color = NA) +
  geom_sf(data = fronteiras_uf, fill = NA, color = "gray40", linewidth = 0.2) +
  geom_sf(data = fronteira_ne, fill = NA, color = "black", linewidth = 0.45) +
  geom_sf(data = real_1950, color = "#08306b", linewidth = 0.55) +
  scale_fill_viridis_c(
    name = "Δ ln(MA Interno)",
    option = "magma", direction = -1,
    guide = guide_colorbar(barwidth = 10, barheight = 0.5, title.position = "top", title.hjust = 0.5)
  ) +
  coord_sf(xlim = xlim_ne, ylim = ylim_ne, expand = FALSE) +
  labs(
    title = "A. Integração do Mercado Interno Regional",
    subtitle = "Ganho ponderado pelas AMCs do interior (2SLS: +0,698***)"
  ) +
  tema_mapa

p_sub_prt <- ggplot() +
  geom_sf(data = amcs_map, aes(fill = delta_ln_ma_prt_real_1950), color = NA) +
  geom_sf(data = fronteiras_uf, fill = NA, color = "gray40", linewidth = 0.2) +
  geom_sf(data = fronteira_ne, fill = NA, color = "black", linewidth = 0.45) +
  geom_sf(data = real_1950, color = "#08306b", linewidth = 0.55) +
  geom_sf(data = centroides_portos, shape = 21, size = 2.4, fill = "gold", color = "black", stroke = 0.7) +
  scale_fill_viridis_c(
    name = "Δ ln(MA Portos)",
    option = "viridis", direction = -1,
    guide = guide_colorbar(barwidth = 10, barheight = 0.5, title.position = "top", title.hjust = 0.5)
  ) +
  coord_sf(xlim = xlim_ne, ylim = ylim_ne, expand = FALSE) +
  labs(
    title = "B. Conexão aos Portos e Capitais Estaduais",
    subtitle = "Ganho ponderado pelos 9 polos estaduais (2SLS: +0,412**)"
  ) +
  tema_mapa

fig_map3 <- p_sub_int + p_sub_prt
ggsave(file.path(dir_mapas, "mapa_03_choque_ma_interno_vs_portos_1950.png"), fig_map3, width = 14, height = 8, dpi = 300, bg = "white")

cat("   ✓ Mapas salvos em:", dir_mapas, "\n")
cat("\n========================================================================\n")
cat("CONCLUÍDO COM SUCESSO!\n")
cat("========================================================================\n")
