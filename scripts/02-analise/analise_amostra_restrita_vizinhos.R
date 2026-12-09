# ==============================================================================
# ANÁLISE NA AMOSTRA RESTRITA: APENAS AMCs COM FERROVIA E SEUS VIZINHOS
# 1. Estimações Econométricas (1º Estágio, Persistência Fig. 2 e Multidimensional Fig. 3)
#    comparando Amostra Total vs. Amostra Restrita (Tratados + Vizinhos Contíguos
#    e Recortes de Proximidade ≤ 50 km)
# 2. Gráficos das Estimações na Amostra Restrita (estilo do artigo)
# 3. Mapas Individuais dos Outcomes Atuais restritos ao Corredor Ferroviário
#    (apenas AMCs com ferrovia + vizinhos imediatos coloridos; distantes em cinza)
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

cat("========================================================================\n")
cat("ANÁLISE RESTRITA: AMCs COM FERROVIA E SEUS VIZINHOS IMEDIATOS\n")
cat("========================================================================\n\n")

# -------------------- 1. DIRETÓRIOS DE SAÍDA ----------------------------------
dir_csv   <- "03-resultados/csv"
dir_fig   <- "03-resultados/figuras/amostra_restrita"
dir_mapas <- "03-resultados/mapas/outcomes_restritos_vizinhos"

dir.create(dir_csv, showWarnings = FALSE, recursive = TRUE)
dir.create(dir_fig, showWarnings = FALSE, recursive = TRUE)
dir.create(dir_mapas, showWarnings = FALSE, recursive = TRUE)

# -------------------- 2. CARREGAR E UNIFICAR BASES ----------------------------
cat("1. Carregando bases de dados (tratamento, vizinhos, distâncias e outcomes)...\n")

base_trat <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
if (inherits(base_trat, "sf")) base_trat <- st_drop_geometry(base_trat)

base_viz <- readRDS("01-dados/processados/base_densidade_buffer_vizinhos.rds")
if (inherits(base_viz, "sf")) base_viz <- st_drop_geometry(base_viz)

base_dist <- readRDS("01-dados/processados/base_distancia_continua.rds")
if (inherits(base_dist, "sf")) base_dist <- st_drop_geometry(base_dist)

outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")
if (inherits(outcomes_interp, "sf")) outcomes_interp <- st_drop_geometry(outcomes_interp)
outcomes_interp <- outcomes_interp |> select(-any_of(c("centroide", "geometry", "geom")))

pib_rec <- readRDS("01-dados/processados/outcomes_recentes/outcomes_pib_amc_recente.rds")
if (inherits(pib_rec, "sf")) pib_rec <- st_drop_geometry(pib_rec)

painel_pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)
pontas_por_ano <- painel_pontas |> select(code_amc, ano_corte) |> distinct()

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")

base <- base_trat |>
  filter(state_abbr %in% ne_states) |>
  select(-any_of(setdiff(names(base_viz), "code_amc"))) |>
  left_join(base_viz, by = "code_amc") |>
  select(-any_of(setdiff(names(base_dist), "code_amc"))) |>
  left_join(base_dist, by = "code_amc") |>
  select(-any_of(setdiff(names(outcomes_interp), "code_amc"))) |>
  left_join(outcomes_interp, by = "code_amc") |>
  select(-any_of(setdiff(names(pib_rec), "code_amc"))) |>
  left_join(pib_rec, by = "code_amc")

fixed_controls <- paste(
  "bio_1", "bio_12", "bio_15",
  "dist_rio_km", "densidade_hidro_km_km2",
  "pct_solo_latossolos", "pct_solo_neossolos",
  sep = " + "
)

# -------------------- 3. FUNÇÃO DE ESTIMAÇÃO (2SLS E OLS) ---------------------
estimar_modelos_amostra <- function(df_in, b_real, b_sint, nome_amostra, ano_trat, ano_out, nome_outcome, col_y, needs_log) {
  if (!(col_y %in% names(df_in))) return(NULL)
  
  df_w <- df_in |> filter(is.finite(.data[[col_y]]), is.finite(.data[[b_real]]), is.finite(.data[[b_sint]]), !is.na(state_abbr))
  if (needs_log) {
    df_w <- df_w |> filter(.data[[col_y]] > 0)
    df_w$y_var <- log(df_w[[col_y]])
  } else {
    df_w$y_var <- df_w[[col_y]]
  }
  
  if (nrow(df_w) < 20) return(NULL)
  
  res_list <- list()
  
  # 1. 2SLS Buffer IV (FE Estado)
  f_iv <- sprintf("y_var ~ %s | state_abbr | %s ~ %s", fixed_controls, b_real, b_sint)
  m_iv <- tryCatch(feols(as.formula(f_iv), data = df_w, se = "hetero", notes = FALSE), error = function(e) NULL)
  if (!is.null(m_iv)) {
    nm_c <- paste0("fit_", b_real)
    cf <- coef(m_iv)[[nm_c]]
    se_v <- se(m_iv)[[nm_c]]
    pv <- fixest::pvalue(m_iv)[[nm_c]]
    f_st <- tryCatch(fitstat(m_iv, "ivf")[[1]]$stat, error = function(e) NA_real_)
    res_list[[1]] <- tibble(
      amostra = nome_amostra, metodo = "2SLS Buffer IV",
      ano_tratamento = ano_trat, ano_outcome = ano_out, outcome = nome_outcome,
      coeficiente = cf, erro_padrao = se_v,
      ci_lower = cf - 1.96 * se_v, ci_upper = cf + 1.96 * se_v,
      p_valor = pv, f_stat_1estagio = f_st, n_obs = nobs(m_iv)
    )
  }
  
  # 2. OLS (FE Estado)
  f_ols <- sprintf("y_var ~ %s + %s | state_abbr", b_real, fixed_controls)
  m_ols <- tryCatch(feols(as.formula(f_ols), data = df_w, se = "hetero", notes = FALSE), error = function(e) NULL)
  if (!is.null(m_ols)) {
    cf <- coef(m_ols)[[b_real]]
    se_v <- se(m_ols)[[b_real]]
    pv <- fixest::pvalue(m_ols)[[b_real]]
    res_list[[2]] <- tibble(
      amostra = nome_amostra, metodo = "OLS (FE Estado)",
      ano_tratamento = ano_trat, ano_outcome = ano_out, outcome = nome_outcome,
      coeficiente = cf, erro_padrao = se_v,
      ci_lower = cf - 1.96 * se_v, ci_upper = cf + 1.96 * se_v,
      p_valor = pv, f_stat_1estagio = NA_real_, n_obs = nobs(m_ols)
    )
  }
  
  bind_rows(res_list)
}

# -------------------- 4. RODAR PERSISTÊNCIA E MULTIDIMENSIONAL ----------------
cat("2. Estimando modelos 2SLS e OLS nas amostras Total vs. Restritas...\n")

tratamentos_fig2 <- c(1911, 1936, 1950)
outcomes_pers <- list(
  GDP        = list(pref = "pib",       anos = c(1970, 1980, 1996, 2000, 2010, 2021), log = TRUE),
  Population = list(pref = "pop_total", anos = c(1970, 1980, 1991, 1996, 2000, 2010, 2022), log = TRUE)
)

res_persistencia <- list()

for (ano_trat in tratamentos_fig2) {
  b_real <- paste0("dens_real_", ano_trat)
  b_sint <- paste0("dens_sint_", ano_trat)
  d_real <- paste0("dummy_real_", ano_trat)
  v_real <- paste0("vizinhos_dens_real_", ano_trat)
  dist_r <- paste0("distancia_ferrovia_real_", ano_trat)
  
  pts <- pontas_por_ano |> filter(ano_corte == ano_trat) |> pull(code_amc) |> unique()
  df_base_ano <- base |> filter(!(code_amc %in% pts))
  
  amostras_def <- list(
    "Amostra Total"                    = df_base_ano,
    "Restrita: Ferrovia + Vizinhos"    = df_base_ano |> filter(.data[[d_real]] == 1 | .data[[v_real]] > 0),
    "Restrita: Até 50 km da Ferrovia"  = df_base_ano |> filter(.data[[dist_r]] <= 50)
  )
  
  for (nm_am in names(amostras_def)) {
    df_am <- amostras_def[[nm_am]]
    for (nm_out in names(outcomes_pers)) {
      spec <- outcomes_pers[[nm_out]]
      for (ano_out in spec$anos) {
        col_y <- paste0(spec$pref, "_", ano_out)
        res_persistencia[[length(res_persistencia) + 1]] <- estimar_modelos_amostra(
          df_am, b_real, b_sint, nm_am, ano_trat, ano_out, nm_out, col_y, spec$log
        )
      }
    }
  }
}

df_pers_restrita <- bind_rows(res_persistencia)
write_csv(df_pers_restrita, file.path(dir_csv, "estimacoes_persistencia_amostra_restrita_vizinhos.csv"))

# Multidimensional (1950)
b_real_50 <- "dens_real_1950"
b_sint_50 <- "dens_sint_1950"
pts_50 <- pontas_por_ano |> filter(ano_corte == 1950) |> pull(code_amc) |> unique()
df_base_50 <- base |> filter(!(code_amc %in% pts_50))

amostras_50 <- list(
  "Amostra Total"                    = df_base_50,
  "Restrita: Ferrovia + Vizinhos"    = df_base_50 |> filter(dummy_real_1950 == 1 | vizinhos_dens_real_1950 > 0),
  "Restrita: Até 50 km da Ferrovia"  = df_base_50 |> filter(distancia_ferrovia_real_1950 <= 50)
)

multi_specs <- tribble(
  ~painel,   ~categoria,           ~prefixo,          ~anos,                                            ~needs_log,
  "Panel A", "Agriculture",        "pibag",           c(1970, 1980, 1996, 2000, 2010, 2020, 2021),      TRUE,
  "Panel A", "Industry",           "pibi",            c(1970, 1980, 1996, 2000, 2010, 2020, 2021),      TRUE,
  "Panel A", "Services",           "pibse",           c(1970, 1980, 1996, 2000, 2010, 2020, 2021),      TRUE,
  "Panel B", "General HDI",        "adh_idhm",        c(1991, 2000, 2010),                              FALSE,
  "Panel B", "Income HDI",         "adh_idhm_r",      c(1991, 2000, 2010),                              FALSE,
  "Panel B", "Urbanization Rate",  "tx_urbanizacao",  c(1970, 1980, 1991, 2000, 2010, 2022),            FALSE
)

res_multi <- list()

for (nm_am in names(amostras_50)) {
  df_am <- amostras_50[[nm_am]]
  for (i in seq_len(nrow(multi_specs))) {
    sp <- multi_specs[i, ]
    for (ano_out in sp$anos[[1]]) {
      col_y <- paste0(sp$prefixo, "_", ano_out)
      r_tmp <- estimar_modelos_amostra(
        df_am, b_real_50, b_sint_50, nm_am, 1950, ano_out, sp$categoria, col_y, sp$needs_log
      )
      if (!is.null(r_tmp)) {
        r_tmp$painel <- sp$painel
        res_multi[[length(res_multi) + 1]] <- r_tmp
      }
    }
  }
}

df_multi_restrita <- bind_rows(res_multi)
write_csv(df_multi_restrita, file.path(dir_csv, "estimacoes_multidimensionais_amostra_restrita_vizinhos.csv"))

# -------------------- 5. GRÁFICOS DAS ESTIMAÇÕES RESTRITAS --------------------
cat("3. Gerando gráficos econométricos para a Amostra Restrita (Ferrovia + Vizinhos)...\n")

tema_artigo <- theme_minimal() +
  theme(
    panel.grid.major = element_line(linetype = "dashed", color = "gray90"),
    panel.grid.minor = element_line(linetype = "dashed", color = "gray95"),
    axis.line = element_line(color = "black", linewidth = 0.6),
    axis.ticks = element_line(color = "black", linewidth = 0.6),
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(color = "black", size = 11),
    plot.title = element_text(size = 13, face = "bold", hjust = 0),
    plot.subtitle = element_text(size = 10, color = "gray35", hjust = 0),
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 10),
    legend.position = "bottom"
  )

cores_trat <- c("1911" = "#5c4163", "1936" = "#80c47d", "1950" = "#d4a373")
cores_set  <- c("Agriculture" = "#5c4163", "Industry" = "#80c47d", "Services" = "#d4a373")
cores_soc  <- c("General HDI" = "#5c4163", "Income HDI" = "#80c47d", "Urbanization Rate" = "#d4a373")
pd <- position_dodge(width = 0.55)

# A. Figura 2 na Amostra Restrita (Ferrovia + Vizinhos)
df_p_viz <- df_pers_restrita |>
  filter(amostra == "Restrita: Ferrovia + Vizinhos", metodo == "2SLS Buffer IV") |>
  mutate(Treatment = as.factor(ano_tratamento))

p_gdp_viz <- ggplot(df_p_viz |> filter(outcome == "GDP"),
                    aes(x = as.factor(ano_outcome), y = coeficiente, color = Treatment)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.85) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.6, stroke = 1.2) +
  scale_color_manual(values = cores_trat, name = "Rede Histórica:") +
  labs(title = "A. PIB Local (Log) — Amostra Restrita", subtitle = "Apenas AMCs com ferrovia e vizinhos contíguos", x = "Ano do Outcome", y = "Efeito 2SLS (Buffer 5 km)") +
  tema_artigo

p_pop_viz <- ggplot(df_p_viz |> filter(outcome == "Population"),
                    aes(x = as.factor(ano_outcome), y = coeficiente, color = Treatment)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.85) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.6, stroke = 1.2) +
  scale_color_manual(values = cores_trat, name = "Rede Histórica:") +
  labs(title = "B. População Local (Log) — Amostra Restrita", subtitle = "Apenas AMCs com ferrovia e vizinhos contíguos", x = "Ano do Outcome", y = "") +
  tema_artigo

fig2_restrita <- (p_gdp_viz + p_pop_viz) + plot_layout(guides = "collect") & theme(legend.position = "bottom")
ggsave(file.path(dir_fig, "fig_persistencia_restrita_vizinhos.png"), fig2_restrita, width = 12, height = 5.5, dpi = 300, bg = "white")

# B. Figura 3 na Amostra Restrita (Ferrovia + Vizinhos, 1950)
df_m_viz <- df_multi_restrita |>
  filter(amostra == "Restrita: Ferrovia + Vizinhos", metodo == "2SLS Buffer IV")

p_set_viz <- ggplot(df_m_viz |> filter(painel == "Panel A", ano_outcome %in% c(1970, 1980, 1996, 2000, 2010, 2021)),
                    aes(x = as.factor(ano_outcome), y = coeficiente, color = outcome)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.85) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.6, stroke = 1.2) +
  scale_color_manual(values = cores_set, name = "Setor (Log VAB):") +
  labs(title = "A. VAB Setorial (Log) — Amostra Restrita (1950)", subtitle = "Apenas AMCs com ferrovia em 1950 e vizinhos contíguos (N = 769)", x = "Ano do Outcome", y = "Efeito 2SLS (Buffer 5 km)") +
  tema_artigo

p_soc_viz <- ggplot(df_m_viz |> filter(painel == "Panel B", ano_outcome %in% c(1991, 2000, 2010, 2022)),
                    aes(x = as.factor(ano_outcome), y = coeficiente, color = outcome)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.85) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.6, stroke = 1.2) +
  scale_color_manual(values = cores_soc, name = "Indicador Social:") +
  labs(title = "B. Indicadores Sociais e Urbanização — Amostra Restrita (1950)", subtitle = "Apenas AMCs com ferrovia em 1950 e vizinhos contíguos (N = 769)", x = "Ano do Outcome", y = "Efeito 2SLS (Buffer 5 km)") +
  tema_artigo

fig3_restrita <- (p_set_viz + p_soc_viz)
ggsave(file.path(dir_fig, "fig_multidimensional_restrita_vizinhos.png"), fig3_restrita, width = 12.5, height = 5.5, dpi = 300, bg = "white")

# C. Comparação Direta: Amostra Total vs. Restrita (Ferrovia + Vizinhos) vs. Até 50 km
df_comp_rec <- bind_rows(
  df_pers_restrita |> filter(ano_tratamento == 1950, (outcome == "GDP" & ano_outcome == 2021) | (outcome == "Population" & ano_outcome == 2022)),
  df_multi_restrita |> filter(
    (outcome %in% c("Agriculture", "Industry", "Services") & ano_outcome == 2021) |
    (outcome == "Urbanization Rate" & ano_outcome == 2022) |
    (outcome %in% c("General HDI", "Income HDI") & ano_outcome == 2010)
  )
) |>
  filter(metodo == "2SLS Buffer IV") |>
  mutate(
    grupo = ifelse(outcome %in% c("General HDI", "Income HDI", "Urbanization Rate"), "Indicadores Sociais / Urbanização (0–1)", "Agregados Econômicos e População (Log)"),
    outcome_label = recode(
      outcome,
      "GDP" = "PIB Total (2021)",
      "Population" = "População (2022)",
      "Industry" = "VAB Indústria (2021)",
      "Services" = "VAB Serviços (2021)",
      "Agriculture" = "VAB Agropecuária (2021)",
      "Urbanization Rate" = "Taxa de Urbanização (2022)",
      "Income HDI" = "IDHM Renda (2010)",
      "General HDI" = "IDHM Geral (2010)"
    ),
    amostra = factor(amostra, levels = c("Amostra Total", "Restrita: Ferrovia + Vizinhos", "Restrita: Até 50 km da Ferrovia"))
  )

cores_amostras <- c(
  "Amostra Total" = "#5c4163",
  "Restrita: Ferrovia + Vizinhos" = "#2166AC",
  "Restrita: Até 50 km da Ferrovia" = "#1B7837"
)

p_comp_log <- ggplot(df_comp_rec |> filter(grupo == "Agregados Econômicos e População (Log)"),
                     aes(x = reorder(outcome_label, coeficiente), y = coeficiente, color = amostra)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0.2, linewidth = 0.9) +
  geom_point(position = pd, shape = 21, fill = "white", size = 3, stroke = 1.2) +
  coord_flip() +
  scale_color_manual(values = cores_amostras, name = "Recorte Amostral:") +
  labs(title = "A. Outcomes em Log (PIB, População e VAB Setorial)", subtitle = "Tratamento 1950 (2SLS Buffer IV)", x = NULL, y = "Coeficiente 2SLS (IC 95%)") +
  tema_artigo

p_comp_soc <- ggplot(df_comp_rec |> filter(grupo == "Indicadores Sociais / Urbanização (0–1)"),
                     aes(x = reorder(outcome_label, coeficiente), y = coeficiente, color = amostra)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0.2, linewidth = 0.9) +
  geom_point(position = pd, shape = 21, fill = "white", size = 3, stroke = 1.2) +
  coord_flip() +
  scale_color_manual(values = cores_amostras, name = "Recorte Amostral:") +
  labs(title = "B. Urbanização e IDHM (Proporção / Índice 0–1)", subtitle = "Tratamento 1950 (2SLS Buffer IV)", x = NULL, y = "Coeficiente 2SLS (IC 95%)") +
  tema_artigo

fig_comp_amostras <- (p_comp_log + p_comp_soc) + plot_layout(guides = "collect") & theme(legend.position = "bottom")
ggsave(file.path(dir_fig, "fig_comparativo_amostra_total_vs_restrita_1950.png"), fig_comp_amostras, width = 12.5, height = 5.5, dpi = 300, bg = "white")

cat("   ✓ Gráficos econométricos salvos em:", dir_fig, "\n\n")

# -------------------- 6. MAPAS INDIVIDUAIS NA AMOSTRA RESTRITA ----------------
cat("4. Gerando mapas individuais restritos ao corredor (AMCs com Ferrovia + Vizinhos)...\n")

crs_projeto <- 31984
amcs_ne <- readRDS("01-dados/processados/amcs_geometria.rds") |>
  st_transform(crs_projeto) |>
  st_make_valid()

amcs_ne$area_km2 <- as.numeric(st_area(amcs_ne)) / 1e6

amcs_plot <- amcs_ne |>
  left_join(base, by = "code_amc") |>
  mutate(
    # Definir pertencimento à amostra restrita (Ferrovia em 1950 ou Vizinho Contíguo)
    na_amostra_restrita = (dummy_real_1950 == 1 | vizinhos_dens_real_1950 > 0),
    categoria_corredor = case_when(
      dummy_real_1950 == 1 ~ "1. AMC com Ferrovia em 1950 (N = 438)",
      vizinhos_dens_real_1950 > 0 ~ "2. AMC Vizinha Contígua (N = 423)",
      TRUE ~ "3. Fora da Amostra Restrita / Distante (N = 462)"
    ),
    log_pib_2021       = log(pib_2021),
    pib_pc_2021        = (pib_2021 * 1000) / pop_total_2022,
    log_pib_pc_2021    = log(pib_pc_2021),
    log_pop_2022       = log(pop_total_2022),
    dens_pop_2022      = pop_total_2022 / area_km2,
    log_dens_pop_2022  = log(dens_pop_2022),
    log_pibag_2021     = log(pibag_2021),
    log_pibi_2021      = log(pibi_2021),
    log_pibse_2021     = log(pibse_2021),
    tx_urb_pct_2022    = tx_urbanizacao_2022 * 100,
    idhm_2010          = adh_idhm_2010,
    idhm_renda_2010    = adh_idhm_r_2010
  )

fronteiras_uf <- amcs_plot |>
  filter(!is.na(state_abbr)) |>
  st_buffer(100) |>
  group_by(state_abbr) |>
  summarise(do_union = TRUE, .groups = "drop") |>
  st_buffer(-100)

fronteira_ne <- amcs_plot |>
  st_buffer(100) |>
  st_union() |>
  st_buffer(-100)

ferrovias_reais <- st_read("05-geometrias/ferrovias_cronologicas.gpkg", quiet = TRUE) |>
  st_transform(crs_projeto)
real_1950 <- ferrovias_reais |> filter(ano_inaug <= 1950)

xlim_ne <- c(-590000, 980000)
ylim_ne <- c(7970000, 9885000)

# Mapa 00: Visualização da Amostra Restrita (Tratados vs. Vizinhos vs. Excluídos)
p_corredor <- ggplot() +
  geom_sf(data = amcs_plot, aes(fill = categoria_corredor), color = "white", linewidth = 0.07) +
  geom_sf(data = fronteiras_uf, fill = NA, color = "gray35", linewidth = 0.30) +
  geom_sf(data = fronteira_ne, fill = NA, color = "black", linewidth = 0.55) +
  geom_sf(data = real_1950, color = "white", linewidth = 1.6, alpha = 0.85, show.legend = FALSE) +
  geom_sf(data = real_1950, color = "#08306b", linewidth = 0.90, show.legend = FALSE) +
  scale_fill_manual(
    name = "Classificação na Amostra Restrita (1950)",
    values = c(
      "1. AMC com Ferrovia em 1950 (N = 438)" = "#d95f02",
      "2. AMC Vizinha Contígua (N = 423)" = "#fee08b",
      "3. Fora da Amostra Restrita / Distante (N = 462)" = "#eeeeee"
    ),
    guide = guide_legend(title.position = "top", title.hjust = 0.5, nrow = 2)
  ) +
  coord_sf(xlim = xlim_ne, ylim = ylim_ne, expand = FALSE) +
  theme_void() +
  labs(
    title = "Recorte Amostral Local: AMCs com Ferrovia e Vizinhos Contíguos (1950)",
    subtitle = "Amostra restrita ao corredor ferroviário (861 AMCs) vs. interior distante excluído (462 AMCs)",
    caption = "Fonte: Elaboração própria. Traçado azul escuro representa a malha ferroviária acumulada até 1950."
  ) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 11),
    legend.text = element_text(size = 10),
    plot.title = element_text(face = "bold", size = 15.5, hjust = 0.5, margin = margin(b = 4)),
    plot.subtitle = element_text(color = "grey35", size = 11.5, hjust = 0.5, margin = margin(b = 10)),
    plot.caption = element_text(size = 9.5, color = "grey30", hjust = 0.5, margin = margin(t = 8)),
    plot.margin = margin(14, 14, 14, 14)
  )

ggsave(file.path(dir_mapas, "mapa_00_amostra_restrita_corredor_1950.png"), p_corredor, width = 9.5, height = 10, dpi = 300, bg = "white")
cat("   ✅ Salvo: mapa_00_amostra_restrita_corredor_1950.png\n")

# Separar polígonos dentro e fora da amostra restrita
amcs_dentro <- amcs_plot |> filter(na_amostra_restrita)
amcs_fora   <- amcs_plot |> filter(!na_amostra_restrita)

plotar_outcome_restrito <- function(var_col, titulo, subtitulo, nome_legenda_fill,
                                    arquivo_saida, formatador_legenda = number_format(accuracy = 0.1, decimal.mark = ",")) {
  
  vals <- amcs_dentro[[var_col]]
  trat <- amcs_dentro$dens_real_1950
  d_bin <- amcs_dentro$dummy_real_1950
  
  r_corr <- cor(vals, trat, use = "complete.obs")
  media_trat <- mean(vals[d_bin == 1], na.rm = TRUE)
  media_viz  <- mean(vals[d_bin == 0], na.rm = TRUE)
  
  legenda_caption <- sprintf(
    "Amostra Restrita (N = 861 AMCs). Correlação local: r = %s | Média com ferrovia: %s vs. Vizinhos sem ferrovia: %s.",
    format(round(r_corr, 2), decimal.mark = ","),
    format(round(media_trat, 2), big.mark = ".", decimal.mark = ","),
    format(round(media_viz, 2), big.mark = ".", decimal.mark = ",")
  )
  
  p <- ggplot() +
    # 1. AMCs fora da amostra restrita em cinza claro neutro
    geom_sf(
      data = amcs_fora,
      fill = "#f0f0f0",
      color = "white",
      linewidth = 0.05
    ) +
    # 2. AMCs da Amostra Restrita (Ferrovia + Vizinhos) com a escala de calor
    geom_sf(
      data = amcs_dentro,
      aes(fill = .data[[var_col]]),
      color = "white",
      linewidth = 0.07
    ) +
    # 3. Divisas estaduais e contorno do Nordeste
    geom_sf(data = fronteiras_uf, fill = NA, color = "gray35", linewidth = 0.30) +
    geom_sf(data = fronteira_ne, fill = NA, color = "black", linewidth = 0.55) +
    # 4. Halo branco + Rede Ferroviária de 1950
    geom_sf(data = real_1950, color = "white", linewidth = 1.75, alpha = 0.90, show.legend = FALSE) +
    geom_sf(
      data = real_1950,
      aes(color = "Rede Ferroviária (1950)"),
      linewidth = 0.90,
      key_glyph = "path"
    ) +
    scale_fill_viridis_c(
      option = "magma",
      direction = -1,
      name = nome_legenda_fill,
      labels = formatador_legenda,
      guide = guide_colorbar(
        order = 1,
        title.position = "top",
        title.hjust = 0.5,
        barwidth = unit(5.5, "cm"),
        barheight = unit(0.45, "cm")
      )
    ) +
    scale_color_manual(
      name = NULL,
      values = c("Rede Ferroviária (1950)" = "#00509d"),
      guide = guide_legend(order = 2, override.aes = list(linewidth = 1.4))
    ) +
    coord_sf(xlim = xlim_ne, ylim = ylim_ne, expand = FALSE) +
    theme_void() +
    labs(
      title = titulo,
      subtitle = subtitulo,
      caption = legenda_caption
    ) +
    theme(
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.margin = margin(t = 6, b = 4, l = 10, r = 10),
      legend.spacing.x = unit(0.8, "cm"),
      legend.title = element_text(face = "bold", size = 11, color = "black"),
      legend.text = element_text(size = 10, color = "black"),
      plot.title = element_text(face = "bold", size = 15.5, hjust = 0.5, margin = margin(b = 4)),
      plot.subtitle = element_text(color = "grey35", size = 11.5, hjust = 0.5, margin = margin(b = 10)),
      plot.caption = element_text(size = 9.5, color = "grey30", hjust = 0.5, margin = margin(t = 8)),
      plot.margin = margin(14, 14, 14, 14)
    )
  
  caminho <- file.path(dir_mapas, arquivo_saida)
  ggsave(caminho, plot = p, width = 9.5, height = 10, dpi = 300, bg = "white")
  cat(sprintf("   ✅ Salvo: %s (r local = %.3f | Trat = %.2f vs Viz = %.2f)\n", caminho, r_corr, media_trat, media_viz))
}

plotar_outcome_restrito(
  "log_pib_2021",
  "PIB Total (Log) em 2021 — Amostra Restrita (Ferrovia + Vizinhos)",
  "Comparação exclusiva entre AMCs atendidas pela malha de 1950 e seus vizinhos imediatos (cinza = excluídos)",
  "Log PIB (2021)",
  "mapa_01_pib_total_2021_restrito.png"
)

plotar_outcome_restrito(
  "log_pib_pc_2021",
  "PIB per Capita (Log) em 2021 — Amostra Restrita (Ferrovia + Vizinhos)",
  "Comparação exclusiva entre AMCs atendidas pela malha de 1950 e seus vizinhos imediatos (cinza = excluídos)",
  "Log PIB per Capita (2021)",
  "mapa_02_pib_percapita_2021_restrito.png"
)

plotar_outcome_restrito(
  "log_pop_2022",
  "População Total (Log) em 2022 — Amostra Restrita (Ferrovia + Vizinhos)",
  "Comparação exclusiva entre AMCs atendidas pela malha de 1950 e seus vizinhos imediatos (cinza = excluídos)",
  "Log População (2022)",
  "mapa_03_populacao_2022_restrito.png"
)

plotar_outcome_restrito(
  "log_dens_pop_2022",
  "Densidade Demográfica (Log) em 2022 — Amostra Restrita (Ferrovia + Vizinhos)",
  "Habitantes por km² (em log) nas AMCs atendidas pela malha de 1950 e vizinhos imediatos",
  "Log Densidade (hab/km²)",
  "mapa_04_densidade_demografica_2022_restrito.png"
)

plotar_outcome_restrito(
  "log_pibag_2021",
  "VAB Agropecuário (Log) em 2021 — Amostra Restrita (Ferrovia + Vizinhos)",
  "Comparação exclusiva entre AMCs atendidas pela malha de 1950 e seus vizinhos imediatos (cinza = excluídos)",
  "Log VAB Agropecuária (2021)",
  "mapa_05_vab_agropecuaria_2021_restrito.png"
)

plotar_outcome_restrito(
  "log_pibi_2021",
  "VAB Industrial (Log) em 2021 — Amostra Restrita (Ferrovia + Vizinhos)",
  "Comparação exclusiva entre AMCs atendidas pela malha de 1950 e seus vizinhos imediatos (cinza = excluídos)",
  "Log VAB Indústria (2021)",
  "mapa_06_vab_industria_2021_restrito.png"
)

plotar_outcome_restrito(
  "log_pibse_2021",
  "VAB de Serviços (Log) em 2021 — Amostra Restrita (Ferrovia + Vizinhos)",
  "Comparação exclusiva entre AMCs atendidas pela malha de 1950 e seus vizinhos imediatos (cinza = excluídos)",
  "Log VAB Serviços (2021)",
  "mapa_07_vab_servicos_2021_restrito.png"
)

plotar_outcome_restrito(
  "tx_urb_pct_2022",
  "Taxa de Urbanização (%) em 2022 — Amostra Restrita (Ferrovia + Vizinhos)",
  "Percentual urbano nas AMCs atendidas pela malha de 1950 e seus vizinhos imediatos (cinza = excluídos)",
  "Taxa de Urbanização (%)",
  "mapa_08_taxa_urbanizacao_2022_restrito.png",
  formatador_legenda = function(x) paste0(format(round(x, 0), big.mark = "."), "%")
)

plotar_outcome_restrito(
  "idhm_2010",
  "IDHM Geral (2010) — Amostra Restrita (Ferrovia + Vizinhos)",
  "Índice de Desenvolvimento Humano nas AMCs atendidas pela malha de 1950 e vizinhos imediatos",
  "IDHM Geral (2010)",
  "mapa_09_idhm_geral_2010_restrito.png",
  formatador_legenda = number_format(accuracy = 0.01, decimal.mark = ",")
)

plotar_outcome_restrito(
  "idhm_renda_2010",
  "IDHM Renda (2010) — Amostra Restrita (Ferrovia + Vizinhos)",
  "Componente Renda do IDHM nas AMCs atendidas pela malha de 1950 e vizinhos imediatos",
  "IDHM Renda (2010)",
  "mapa_10_idhm_renda_2010_restrito.png",
  formatador_legenda = number_format(accuracy = 0.01, decimal.mark = ",")
)

cat("\n🎉 Análise completa (tabelas CSV, gráficos 2SLS e 11 mapas restritos) concluída com sucesso!\n")
