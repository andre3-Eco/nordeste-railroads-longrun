# ==============================================================================
# MAPAS DE SOBREPOSIÇÃO: REDE FERROVIÁRIA HISTÓRICA (1950) E OUTCOMES ATUAIS
# Correlacionando espacialmente a malha histórica com o desenvolvimento recente
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(ggplot2)
  library(dplyr)
  library(readr)
  library(scales)
})

if (!exists("data.wd")) {
  data.wd <- normalizePath(getwd())
}
setwd(data.wd)

# -------------------- 1. CONFIGURAÇÕES E DIRETÓRIOS ---------------------------
dir_out <- "03-resultados/mapas/outcomes_atuais"
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

crs_projeto <- 31984

cat("========================================================================\n")
cat("GERANDO MAPAS: REDE FERROVIÁRIA ANTIGA (1950) E OUTCOMES ATUAIS\n")
cat("========================================================================\n\n")

# -------------------- 2. CARREGAR E PREPARAR DADOS ESPACIAIS ------------------
cat("1. Carregando geometrias (AMCs e Ferrovias)...\n")

amcs_ne <- readRDS("01-dados/processados/amcs_geometria.rds") |>
  st_transform(crs_projeto) |>
  st_make_valid()

# Calcular área em km² diretamente da geometria oficial em UTM
amcs_ne$area_km2 <- as.numeric(st_area(amcs_ne)) / 1e6

# Carregar base integrada (tratamento e UF)
base_trat <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
if (inherits(base_trat, "sf")) base_trat <- st_drop_geometry(base_trat)

# Carregar outcomes interpolados (séries históricas até 2021/2022)
outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")
if (inherits(outcomes_interp, "sf")) outcomes_interp <- st_drop_geometry(outcomes_interp)
outcomes_interp <- outcomes_interp |> select(-any_of(c("centroide", "geometry", "geom")))

# Carregar PIB recente (2021 e 2023)
pib_rec <- readRDS("01-dados/processados/outcomes_recentes/outcomes_pib_amc_recente.rds")
if (inherits(pib_rec, "sf")) pib_rec <- st_drop_geometry(pib_rec)

# Unificar atributos ao nível de AMC
df_outcomes <- base_trat |>
  select(code_amc, state_abbr, densidade_buffer_real_1950, densidade_buffer_sintetica_1950) |>
  left_join(outcomes_interp, by = "code_amc") |>
  left_join(pib_rec, by = "code_amc")

# Juntar atributos à malha espacial das AMCs
amcs_plot <- amcs_ne |>
  left_join(df_outcomes, by = "code_amc") |>
  mutate(
    # Variáveis transformadas para visualização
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

# Dissolver fronteiras sem artefatos internos (slivers) usando buffer topológico
cat("2. Construindo contornos limpos de UFs e do Nordeste...\n")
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

# Carregar Rede Ferroviária Real acumulada até 1950 (corte principal do artigo)
ferrovias_reais <- st_read("05-geometrias/ferrovias_cronologicas.gpkg", quiet = TRUE) |>
  st_transform(crs_projeto)

real_1950 <- ferrovias_reais |>
  filter(ano_inaug <= 1950)

# Recorte continental (evita o espaço vazio de 270 km a leste até Fernando de Noronha)
xlim_ne <- c(-590000, 980000)
ylim_ne <- c(7970000, 9885000)

# -------------------- 3. FUNÇÃO DE PLOTAGEM PADRONIZADA -----------------------
plotar_outcome_rede <- function(var_col, titulo, subtitulo, nome_legenda_fill,
                                arquivo_saida, opcao_viridis = "magma",
                                direcao_viridis = -1, cor_ferrovia = "#00509d",
                                formatador_legenda = number_format(accuracy = 0.1, decimal.mark = ",")) {
  
  # Calcular correlação simples com a densidade do buffer ferroviário de 1950
  vals <- amcs_plot[[var_col]]
  trat <- amcs_plot$densidade_buffer_real_1950
  r_corr <- cor(vals, trat, use = "complete.obs")
  
  # Médias com vs. sem ferrovia em 1950 para nota de rodapé
  media_com <- mean(vals[trat > 0], na.rm = TRUE)
  media_sem <- mean(vals[trat == 0], na.rm = TRUE)
  
  legenda_caption <- sprintf(
    "Fonte: Elaboração própria. Correlação com densidade ferroviária (1950): r = %s | Média com ferrovia: %s vs. sem ferrovia: %s.",
    format(round(r_corr, 2), decimal.mark = ","),
    format(round(media_com, 2), big.mark = ".", decimal.mark = ","),
    format(round(media_sem, 2), big.mark = ".", decimal.mark = ",")
  )
  
  p <- ggplot() +
    # 1. Choropleth das AMCs
    geom_sf(
      data = amcs_plot,
      aes(fill = .data[[var_col]]),
      color = "white",
      linewidth = 0.06
    ) +
    # 2. Divisas estaduais sutis
    geom_sf(
      data = fronteiras_uf,
      fill = NA,
      color = "gray35",
      linewidth = 0.30
    ) +
    # 3. Contorno externo do Nordeste
    geom_sf(
      data = fronteira_ne,
      fill = NA,
      color = "black",
      linewidth = 0.55
    ) +
    # 4. Halo branco sob a ferrovia para garantir contraste perfeito sobre áreas escuras e claras
    geom_sf(
      data = real_1950,
      color = "white",
      linewidth = 1.75,
      alpha = 0.90,
      show.legend = FALSE
    ) +
    # 5. Rede Ferroviária Histórica (1950)
    geom_sf(
      data = real_1950,
      aes(color = "Rede Ferroviária (1950)"),
      linewidth = 0.90,
      key_glyph = "path"
    ) +
    # Escala de preenchimento (Outcome)
    scale_fill_viridis_c(
      option = opcao_viridis,
      direction = direcao_viridis,
      name = nome_legenda_fill,
      na.value = "gray90",
      labels = formatador_legenda,
      guide = guide_colorbar(
        order = 1,
        title.position = "top",
        title.hjust = 0.5,
        barwidth = unit(5.5, "cm"),
        barheight = unit(0.45, "cm")
      )
    ) +
    # Escala da linha ferroviária
    scale_color_manual(
      name = NULL,
      values = c("Rede Ferroviária (1950)" = cor_ferrovia),
      guide = guide_legend(
        order = 2,
        override.aes = list(linewidth = 1.4)
      )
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
      plot.title = element_text(face = "bold", size = 16, hjust = 0.5, margin = margin(b = 4)),
      plot.subtitle = element_text(color = "grey35", size = 12, hjust = 0.5, margin = margin(b = 10)),
      plot.caption = element_text(size = 9.5, color = "grey30", hjust = 0.5, margin = margin(t = 8)),
      plot.margin = margin(14, 14, 14, 14)
    )
  
  caminho <- file.path(dir_out, arquivo_saida)
  ggsave(caminho, plot = p, width = 9.5, height = 10, dpi = 300, bg = "white")
  cat(sprintf("   ✅ Salvo: %s (r = %.3f)\n", caminho, r_corr))
}

# -------------------- 4. MAPA 00: REDE ANTIGA (1950) E BUFFER -----------------
cat("\n3. Gerando Mapa da Rede Ferroviária Antiga (1950) e Intensidade do Tratamento...\n")

p_rede_1950 <- ggplot() +
  geom_sf(
    data = amcs_plot,
    aes(fill = densidade_buffer_real_1950),
    color = "#eaeaea",
    linewidth = 0.06
  ) +
  geom_sf(data = fronteiras_uf, fill = NA, color = "gray45", linewidth = 0.30) +
  geom_sf(data = fronteira_ne, fill = NA, color = "black", linewidth = 0.55) +
  geom_sf(data = real_1950, color = "white", linewidth = 1.6, alpha = 0.85, show.legend = FALSE) +
  geom_sf(
    data = real_1950,
    aes(color = "Malha Ferroviária Real (1950)"),
    linewidth = 0.90,
    key_glyph = "path"
  ) +
  scale_fill_distiller(
    palette = "YlOrRd",
    direction = 1,
    name = "Densidade do Buffer (5 km)",
    labels = number_format(accuracy = 0.1, decimal.mark = ","),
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
    values = c("Malha Ferroviária Real (1950)" = "#08519c"),
    guide = guide_legend(order = 2, override.aes = list(linewidth = 1.4))
  ) +
  coord_sf(xlim = xlim_ne, ylim = ylim_ne, expand = FALSE) +
  theme_void() +
  labs(
    title = "Rede Ferroviária Histórica e Exposição Local (1950)",
    subtitle = "Fração da área da AMC coberta pelo buffer de 5 km e traçado ferroviário acumulado até 1950",
    caption = sprintf(
      "Fonte: Elaboração própria. Total de %d AMCs (%d AMCs com exposição positiva ao buffer de 5 km em 1950).",
      nrow(amcs_plot), sum(amcs_plot$densidade_buffer_real_1950 > 0, na.rm = TRUE)
    )
  ) +
  theme(
    legend.position = "bottom",
    legend.box = "horizontal",
    legend.margin = margin(t = 6, b = 4, l = 10, r = 10),
    legend.spacing.x = unit(0.8, "cm"),
    legend.title = element_text(face = "bold", size = 11, color = "black"),
    legend.text = element_text(size = 10, color = "black"),
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5, margin = margin(b = 4)),
    plot.subtitle = element_text(color = "grey35", size = 12, hjust = 0.5, margin = margin(b = 10)),
    plot.caption = element_text(size = 9.5, color = "grey30", hjust = 0.5, margin = margin(t = 8)),
    plot.margin = margin(14, 14, 14, 14)
  )

caminho_00 <- file.path(dir_out, "mapa_00_rede_antiga_1950_tratamento.png")
ggsave(caminho_00, plot = p_rede_1950, width = 9.5, height = 10, dpi = 300, bg = "white")
cat(sprintf("   ✅ Salvo: %s\n", caminho_00))

# -------------------- 5. GERAR MAPAS INDIVIDUAIS POR OUTCOME ------------------
cat("\n4. Gerando mapas individuais de cada outcome principal sobreposto pela rede de 1950...\n")

# 1. PIB Total (Log, 2021)
plotar_outcome_rede(
  var_col = "log_pib_2021",
  titulo = "PIB Total (Log) em 2021 e Rede Ferroviária (1950)",
  subtitulo = "Agregado por AMC (R$ mil de 2010, em log) sobreposto pela malha ferroviária histórica",
  nome_legenda_fill = "Log PIB (2021)",
  arquivo_saida = "mapa_01_pib_total_2021.png"
)

# 2. PIB per Capita (Log, 2021)
plotar_outcome_rede(
  var_col = "log_pib_pc_2021",
  titulo = "PIB per Capita (Log) em 2021 e Rede Ferroviária (1950)",
  subtitulo = "Agregado por AMC (R$ de 2010 por habitante, em log) sobreposto pela malha ferroviária histórica",
  nome_legenda_fill = "Log PIB per Capita (2021)",
  arquivo_saida = "mapa_02_pib_percapita_2021.png"
)

# 3. População Total (Log, 2022)
plotar_outcome_rede(
  var_col = "log_pop_2022",
  titulo = "População Total (Log) em 2022 e Rede Ferroviária (1950)",
  subtitulo = "Agregado por AMC (habitantes no Censo 2022, em log) sobreposto pela malha ferroviária histórica",
  nome_legenda_fill = "Log População (2022)",
  arquivo_saida = "mapa_03_populacao_2022.png"
)

# 4. Densidade Demográfica (Log hab/km², 2022)
plotar_outcome_rede(
  var_col = "log_dens_pop_2022",
  titulo = "Densidade Demográfica (Log) em 2022 e Rede Ferroviária (1950)",
  subtitulo = "Habitantes por km² (em log) por AMC sobreposto pela malha ferroviária histórica",
  nome_legenda_fill = "Log Densidade (hab/km²)",
  arquivo_saida = "mapa_04_densidade_demografica_2022.png"
)

# 5. VAB Agropecuária (Log, 2021)
plotar_outcome_rede(
  var_col = "log_pibag_2021",
  titulo = "VAB Agropecuário (Log) em 2021 e Rede Ferroviária (1950)",
  subtitulo = "Valor Adicionado Bruto da Agropecuária por AMC (em log) e malha ferroviária histórica",
  nome_legenda_fill = "Log VAB Agropecuária (2021)",
  arquivo_saida = "mapa_05_vab_agropecuaria_2021.png"
)

# 6. VAB Indústria (Log, 2021)
plotar_outcome_rede(
  var_col = "log_pibi_2021",
  titulo = "VAB Industrial (Log) em 2021 e Rede Ferroviária (1950)",
  subtitulo = "Valor Adicionado Bruto da Indústria por AMC (em log) e malha ferroviária histórica",
  nome_legenda_fill = "Log VAB Indústria (2021)",
  arquivo_saida = "mapa_06_vab_industria_2021.png"
)

# 7. VAB Serviços (Log, 2021)
plotar_outcome_rede(
  var_col = "log_pibse_2021",
  titulo = "VAB de Serviços (Log) em 2021 e Rede Ferroviária (1950)",
  subtitulo = "Valor Adicionado Bruto de Serviços por AMC (em log) e malha ferroviária histórica",
  nome_legenda_fill = "Log VAB Serviços (2021)",
  arquivo_saida = "mapa_07_vab_servicos_2021.png"
)

# 8. Taxa de Urbanização (%, 2022)
plotar_outcome_rede(
  var_col = "tx_urb_pct_2022",
  titulo = "Taxa de Urbanização (%) em 2022 e Rede Ferroviária (1950)",
  subtitulo = "Percentual da população residente em área urbana por AMC e malha ferroviária histórica",
  nome_legenda_fill = "Taxa de Urbanização (%)",
  arquivo_saida = "mapa_08_taxa_urbanizacao_2022.png",
  formatador_legenda = function(x) paste0(format(round(x, 0), big.mark = "."), "%")
)

# 9. IDHM Geral (2010)
plotar_outcome_rede(
  var_col = "idhm_2010",
  titulo = "IDHM Geral (2010) e Rede Ferroviária (1950)",
  subtitulo = "Índice de Desenvolvimento Humano Municipal (média ponderada por AMC) e malha histórica",
  nome_legenda_fill = "IDHM Geral (2010)",
  arquivo_saida = "mapa_09_idhm_geral_2010.png",
  formatador_legenda = number_format(accuracy = 0.01, decimal.mark = ",")
)

# 10. IDHM Renda (2010)
plotar_outcome_rede(
  var_col = "idhm_renda_2010",
  titulo = "IDHM Renda (2010) e Rede Ferroviária (1950)",
  subtitulo = "Componente Renda do IDHM (média ponderada por AMC) e malha ferroviária histórica",
  nome_legenda_fill = "IDHM Renda (2010)",
  arquivo_saida = "mapa_10_idhm_renda_2010.png",
  formatador_legenda = number_format(accuracy = 0.01, decimal.mark = ",")
)

cat("\n🎉 Todos os 11 mapas foram gerados com sucesso em:", dir_out, "\n")
