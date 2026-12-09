# ==============================================================================
# SCRIPT: gerar_graficos_comparativos.R
# Objetivo: Gerar os 4 gráficos econométricos comparativos da pesquisa
#           (PNG 300 dpi e PDF vetorial para cada um)
#
# Gráficos:
#   A. grafico_ols_vs_2sls_temporal (PIB e População 1970-2022)
#   B. grafico_buffer_vs_distancia_multidimensional (Setorial e Social)
#   C. grafico_first_stage_f_tempo (Estatística F 1858-2003)
#   D. grafico_selecao_scatter_1920 (Scatter 1950 densidade vs 1920 PIB)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(patchwork)
  library(scales)
  library(fixest)
})

# ------------------------------------------------------------------------------
# 0. Diretórios de Saída e Paleta de Cores
# ------------------------------------------------------------------------------
dir_figuras <- "03-resultados/figuras"
if (!dir.exists(dir_figuras)) {
  dir.create(dir_figuras, recursive = TRUE, showWarnings = FALSE)
}

# Paleta padrão do projeto
cor_2sls   <- "#2166AC"  # Azul escuro (Buffer Density IV - Principal)
cor_ols    <- "#D6604D"  # Vermelho/Terracota (OLS)
cor_distiv <- "#E66101"  # Laranja escuro / Âmbar (Continuous Distance IV)
cor_weak   <- "#B2182B"  # Vermelho para weak instrument threshold

tema_paper <- function() {
  theme_bw(base_size = 11, base_family = "sans") +
    theme(
      plot.title = element_text(face = "bold", size = 12, hjust = 0, margin = margin(b = 4)),
      plot.subtitle = element_text(size = 9.5, color = "grey30", hjust = 0, margin = margin(b = 8)),
      plot.caption = element_text(size = 8, color = "grey40", hjust = 0, margin = margin(t = 8)),
      axis.title = element_text(face = "bold", size = 10),
      axis.text = element_text(size = 9, color = "black"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey92", linewidth = 0.4),
      legend.position = "bottom",
      legend.title = element_text(face = "bold", size = 9),
      legend.text = element_text(size = 8.5),
      legend.background = element_rect(fill = "white", color = "grey80", linewidth = 0.3),
      legend.margin = margin(t = 2, b = 2, l = 6, r = 6),
      strip.background = element_rect(fill = "grey95", color = "grey70", linewidth = 0.5),
      strip.text = element_text(face = "bold", size = 9.5)
    )
}

# ==============================================================================
# 1. GRÁFICO A: OLS vs. 2SLS Temporal Dynamics (Rede de 1950)
# ==============================================================================
cat("\n>>> Gerando Gráfico A: OLS vs. 2SLS Temporal Dynamics...\n")

# Painel PIB: 1970, 1980, 1996, 2000, 2010, 2021
df_gdp <- tribble(
  ~ano, ~metodo, ~coef, ~se, ~ci_lower, ~ci_upper,
  1970, "2SLS Buffer Density (5 km)", 3.1292, 1.0990, 0.9751, 5.2834,
  1980, "2SLS Buffer Density (5 km)", 2.8778, 1.1354, 0.6525, 5.1032,
  1996, "2SLS Buffer Density (5 km)", 3.8548, 1.2844, 1.3374, 6.3722,
  2000, "2SLS Buffer Density (5 km)", 3.3842, 1.2093, 1.0140, 5.7545,
  2010, "2SLS Buffer Density (5 km)", 4.2014, 1.3737, 1.5090, 6.8938,
  2021, "2SLS Buffer Density (5 km)", 4.3645, 1.4243, 1.5728, 7.1562,
  1970, "OLS (State FE & Controls)",  0.5157, 0.1626, 0.1971, 0.8344,
  1980, "OLS (State FE & Controls)",  0.3795, 0.1739, 0.0387, 0.7203,
  1996, "OLS (State FE & Controls)",  0.4279, 0.1762, 0.0824, 0.7733,
  2000, "OLS (State FE & Controls)",  0.3211, 0.1631, 0.0014, 0.6407,
  2010, "OLS (State FE & Controls)",  0.3189, 0.1711, -0.0164, 0.6542,
  2021, "OLS (State FE & Controls)",  0.2737, 0.1780, -0.0753, 0.6226
)

# Painel População: 1970, 1980, 1991, 2000, 2010, 2022
df_pop <- tribble(
  ~ano, ~metodo, ~coef, ~se, ~ci_lower, ~ci_upper,
  1970, "2SLS Buffer Density (5 km)", 1.6232, 0.7746, 0.1050, 3.1413,
  1980, "2SLS Buffer Density (5 km)", 1.5445, 0.7884, -0.0008, 3.0898,
  1991, "2SLS Buffer Density (5 km)", 2.4234, 0.8934, 0.6723, 4.1745,
  2000, "2SLS Buffer Density (5 km)", 2.5993, 0.9258, 0.7848, 4.4138,
  2010, "2SLS Buffer Density (5 km)", 2.7701, 0.9914, 0.8270, 4.7132,
  2022, "2SLS Buffer Density (5 km)", 3.0918, 1.0532, 1.0275, 5.1561,
  1970, "OLS (State FE & Controls)",  0.3077, 0.1213, 0.0700, 0.5454,
  1980, "OLS (State FE & Controls)",  0.2525, 0.1283, 0.0010, 0.5040,
  1991, "OLS (State FE & Controls)",  0.2439, 0.1329, -0.0166, 0.5044,
  2000, "OLS (State FE & Controls)",  0.2543, 0.1363, -0.0129, 0.5214,
  2010, "OLS (State FE & Controls)",  0.3050, 0.1445, 0.0218, 0.5882,
  2022, "OLS (State FE & Controls)",  0.2723, 0.1448, -0.0116, 0.5562
)

# Cores e linhas
metodo_cores  <- c("2SLS Buffer Density (5 km)" = cor_2sls, "OLS (State FE & Controls)" = cor_ols)
metodo_linhas <- c("2SLS Buffer Density (5 km)" = "solid",  "OLS (State FE & Controls)" = "dashed")
metodo_formas <- c("2SLS Buffer Density (5 km)" = 16,       "OLS (State FE & Controls)" = 17)

# Gráfico A1: PIB
p_gdp <- ggplot(df_gdp, aes(x = ano, y = coef, color = metodo, linetype = metodo, shape = metodo)) +
  geom_hline(yintercept = 0, color = "grey50", linetype = "dotted", linewidth = 0.5) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper, fill = metodo), alpha = 0.12, color = NA, show.legend = FALSE) +
  geom_line(linewidth = 0.95) +
  geom_point(size = 3) +
  annotate("segment", x = 1996, xend = 1996, y = 0.8, yend = 3.4,
           arrow = arrow(length = unit(0.22, "cm"), ends = "both"),
           color = "grey25", linewidth = 0.7) +
  annotate("text", x = 1998, y = 2.1, label = "Gap = Attenuation Bias\n(or Localized IV Intensity)",
           size = 3.1, fontface = "bold.italic", color = "grey15", hjust = 0) +
  scale_color_manual(values = metodo_cores) +
  scale_fill_manual(values = metodo_cores) +
  scale_linetype_manual(values = metodo_linhas) +
  scale_shape_manual(values = metodo_formas) +
  scale_x_continuous(breaks = c(1970, 1980, 1996, 2000, 2010, 2021)) +
  scale_y_continuous(breaks = seq(-1, 8, by = 1), limits = c(-0.8, 7.5)) +
  labs(
    title = "Panel A: Total Municipal GDP (log)",
    subtitle = "Outcome years: 1970 to 2021 | Treatment: 1950 Railway Network",
    x = "Census / Measurement Year",
    y = "Point Estimate (β) ± 95% CI",
    color = "Estimation Method",
    linetype = "Estimation Method",
    shape = "Estimation Method"
  ) +
  tema_paper()

# Gráfico A2: População
p_pop <- ggplot(df_pop, aes(x = ano, y = coef, color = metodo, linetype = metodo, shape = metodo)) +
  geom_hline(yintercept = 0, color = "grey50", linetype = "dotted", linewidth = 0.5) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper, fill = metodo), alpha = 0.12, color = NA, show.legend = FALSE) +
  geom_line(linewidth = 0.95) +
  geom_point(size = 3) +
  annotate("segment", x = 2000, xend = 2000, y = 0.6, yend = 2.3,
           arrow = arrow(length = unit(0.22, "cm"), ends = "both"),
           color = "grey25", linewidth = 0.7) +
  annotate("text", x = 2002, y = 1.45, label = "Persistent\nAgglomeration\nGap",
           size = 3.1, fontface = "bold.italic", color = "grey15", hjust = 0) +
  scale_color_manual(values = metodo_cores) +
  scale_fill_manual(values = metodo_cores) +
  scale_linetype_manual(values = metodo_linhas) +
  scale_shape_manual(values = metodo_formas) +
  scale_x_continuous(breaks = c(1970, 1980, 1991, 2000, 2010, 2022)) +
  scale_y_continuous(breaks = seq(-1, 6, by = 1), limits = c(-0.5, 5.5)) +
  labs(
    title = "Panel B: Total Municipal Population (log)",
    subtitle = "Outcome years: 1970 to 2022 | Treatment: 1950 Railway Network",
    x = "Census Year",
    y = "Point Estimate (β) ± 95% CI",
    color = "Estimation Method",
    linetype = "Estimation Method",
    shape = "Estimation Method"
  ) +
  tema_paper()

grafico_a <- (p_gdp + p_pop) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "Figure A: Long-Run Economic Impact — 2SLS Buffer Density vs. Naive OLS (1950 Network)",
    subtitle = "Excludes 1950 railway endpoints (N = 1,232 AMCs). Controls: geographic/climatic baselines and state fixed effects.",
    caption = "Notes: Shaded bands represent 95% confidence intervals. OLS estimates exhibit severe attenuation bias towards zero relative to 2SLS.\nData source: second_stage_persistencia_longo_prazo.csv and ols_baseline_results.csv.",
    theme = theme(
      plot.title = element_text(face = "bold", size = 13, hjust = 0),
      plot.subtitle = element_text(size = 10, color = "grey30", hjust = 0),
      plot.caption = element_text(size = 8.5, color = "grey40", hjust = 0)
    )
  ) &
  theme(legend.position = "bottom")

ggsave(file.path(dir_figuras, "grafico_ols_vs_2sls_temporal.png"),
       plot = grafico_a, width = 12, height = 6.2, dpi = 300, bg = "white")
ggsave(file.path(dir_figuras, "grafico_ols_vs_2sls_temporal.pdf"),
       plot = grafico_a, width = 12, height = 6.2, device = cairo_pdf, bg = "white")
cat("  [OK] Salvo grafico_ols_vs_2sls_temporal (.png e .pdf)\n")


# ==============================================================================
# 2. GRÁFICO B: Buffer Density IV vs. Continuous Distance IV (Multidimensional)
# ==============================================================================
cat("\n>>> Gerando Gráfico B: Buffer Density vs. Continuous Distance IV...\n")

# Painel 1: Setores do PIB 2010 (Agro, Indústria, Serviços)
df_b_setorial <- tribble(
  ~outcome, ~setor, ~metodo, ~coef, ~se, ~ci_lower, ~ci_upper,
  "Agro GDP (2010)", "Agriculture", "2SLS Buffer Density (5 km)",  2.0628, 1.0934, -0.0803, 4.2059,
  "Ind GDP (2010)",  "Industry",    "2SLS Buffer Density (5 km)",  7.8574, 2.3463,  3.2587, 12.4561,
  "Serv GDP (2010)", "Services",    "2SLS Buffer Density (5 km)",  4.3959, 1.5116,  1.4333, 7.3586,
  "Agro GDP (2010)", "Agriculture", "2SLS Continuous Distance",    0.1361, 0.0719, -0.0048, 0.2770,
  "Ind GDP (2010)",  "Industry",    "2SLS Continuous Distance",   -0.3536, 0.1222, -0.5931, -0.1140,
  "Serv GDP (2010)", "Services",    "2SLS Continuous Distance",   -0.1970, 0.0944, -0.3821, -0.0119
)

# Painel 2: Indicadores Sociais e Urbanos (IDHM Geral, IDHM Renda, Urbanização 2022)
df_b_social <- tribble(
  ~outcome, ~indicador, ~metodo, ~coef, ~se, ~ci_lower, ~ci_upper,
  "MHDI (2010)",        "MHDI Overall",     "2SLS Buffer Density (5 km)",  0.0500, 0.0322, -0.0130, 0.1130,
  "MHDI Income (2010)", "MHDI Income",      "2SLS Buffer Density (5 km)",  0.0650, 0.0360, -0.0055, 0.1355,
  "Urbanization (2022)","Urbanization Rate","2SLS Buffer Density (5 km)",  0.3264, 0.1614,  0.0101, 0.6428,
  "MHDI (2010)",        "MHDI Overall",     "2SLS Continuous Distance",   -0.0018, 0.0027, -0.0072, 0.0035,
  "MHDI Income (2010)", "MHDI Income",      "2SLS Continuous Distance",    0.0002, 0.0030, -0.0056, 0.0060,
  "Urbanization (2022)","Urbanization Rate","2SLS Continuous Distance",   -0.0032, 0.0113, -0.0253, 0.0189
)

# Subplots Setoriais:
p_b1_buffer <- df_b_setorial |>
  filter(metodo == "2SLS Buffer Density (5 km)") |>
  mutate(setor = factor(setor, levels = c("Services", "Industry", "Agriculture"))) |>
  ggplot(aes(x = coef, y = setor)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), orientation = "y", width = 0.25, color = cor_2sls, linewidth = 0.8) +
  geom_point(size = 3.5, color = cor_2sls) +
  scale_x_continuous(breaks = seq(-2, 14, by = 2), limits = c(-1.5, 13.5)) +
  labs(
    title = "Buffer Density IV (Main Strategy)",
    subtitle = "Positive elasticities across all sectors (Local exposure)",
    x = "Elasticity (β) ± 95% CI",
    y = ""
  ) +
  tema_paper()

p_b1_dist <- df_b_setorial |>
  filter(metodo == "2SLS Continuous Distance") |>
  mutate(setor = factor(setor, levels = c("Services", "Industry", "Agriculture"))) |>
  ggplot(aes(x = coef, y = setor)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), orientation = "y", width = 0.25, color = cor_distiv, linewidth = 0.8) +
  geom_point(size = 3.5, color = cor_distiv) +
  # Destaque para o Sign Reversal com caixa de rótulo sem corte
  annotate("rect", xmin = 0, xmax = 0.44, ymin = 2.65, ymax = 3.42, fill = "#FEE08B", alpha = 0.35, color = "#FDAE61") +
  annotate("text", x = 0.02, y = 3.30, label = "Sign reversal — Mechanical Bias!\n(β = +0.136*, SE = 0.072)",
           size = 2.8, fontface = "bold", color = "#B2182B", hjust = 0) +
  scale_x_continuous(breaks = seq(-0.8, 0.4, by = 0.2), limits = c(-0.7, 0.48)) +
  labs(
    title = "Continuous Distance IV (Alternative)",
    subtitle = "Distance elasticities (Closer = negative expected)",
    x = "Distance Elasticity (β) ± 95% CI",
    y = ""
  ) +
  tema_paper()

# Subplots Sociais / Urbanos:
p_b2_buffer <- df_b_social |>
  filter(metodo == "2SLS Buffer Density (5 km)") |>
  mutate(indicador = factor(indicador, levels = c("Urbanization Rate", "MHDI Income", "MHDI Overall"))) |>
  ggplot(aes(x = coef, y = indicador)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), orientation = "y", width = 0.25, color = cor_2sls, linewidth = 0.8) +
  geom_point(size = 3.5, color = cor_2sls) +
  scale_x_continuous(breaks = seq(-0.2, 0.8, by = 0.2), limits = c(-0.15, 0.75)) +
  labs(
    title = "Buffer Density IV (Social / Urban)",
    subtitle = "Statistically significant long-run urbanization gains",
    x = "Point Estimate (β) ± 95% CI",
    y = ""
  ) +
  tema_paper()

p_b2_dist <- df_b_social |>
  filter(metodo == "2SLS Continuous Distance") |>
  mutate(indicador = factor(indicador, levels = c("Urbanization Rate", "MHDI Income", "MHDI Overall"))) |>
  ggplot(aes(x = coef, y = indicador)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), orientation = "y", width = 0.25, color = cor_distiv, linewidth = 0.8) +
  geom_point(size = 3.5, color = cor_distiv) +
  scale_x_continuous(breaks = seq(-0.04, 0.04, by = 0.02), limits = c(-0.035, 0.025)) +
  labs(
    title = "Continuous Distance IV (Social / Urban)",
    subtitle = "Near-zero and statistically insignificant coefficients",
    x = "Distance Estimate (β) ± 95% CI",
    y = ""
  ) +
  tema_paper()

grafico_b <- ((p_b1_buffer | p_b1_dist) / (p_b2_buffer | p_b2_dist)) +
  plot_annotation(
    title = "Figure B: Multidimensional Impacts — 2SLS Buffer Density vs. Continuous Distance IV",
    subtitle = "Demonstration of mechanical bias in continuous distance IV due to shared coastal endpoint gradients (1950 Network, N = 1,232)",
    caption = "Notes: For Buffer Density IV (blue), positive coefficients indicate that railway density enhances outcomes.\nFor Continuous Distance IV (orange), negative coefficients are expected (closer distance = higher economic development).\nIn Panel A, Agricultural GDP flips sign to +0.1361 (p = 0.0586) under distance IV, reflecting coastal-inland geography rather than railway productivity.",
    theme = theme(
      plot.title = element_text(face = "bold", size = 13, hjust = 0),
      plot.subtitle = element_text(size = 10, color = "grey30", hjust = 0),
      plot.caption = element_text(size = 8.5, color = "grey40", hjust = 0)
    )
  )

ggsave(file.path(dir_figuras, "grafico_buffer_vs_distancia_multidimensional.png"),
       plot = grafico_b, width = 12.5, height = 7.5, dpi = 300, bg = "white")
ggsave(file.path(dir_figuras, "grafico_buffer_vs_distancia_multidimensional.pdf"),
       plot = grafico_b, width = 12.5, height = 7.5, device = cairo_pdf, bg = "white")
cat("  [OK] Salvo grafico_buffer_vs_distancia_multidimensional (.png e .pdf)\n")


# ==============================================================================
# 3. GRÁFICO C: First-Stage F-Statistic Over Time (1858-2003)
# ==============================================================================
cat("\n>>> Gerando Gráfico C: First-Stage F-Statistic Over Time...\n")

df_fs <- tribble(
  ~ano, ~f_buffer, ~f_distancia,
  1858, 18538.99,  315983.81,
  1884,    14.55,    1405.55,
  1900,    22.49,     936.23,
  1911,    26.02,     766.46,
  1922,    32.39,     531.53,
  1936,    25.75,     301.58,
  1950,    19.27,     196.93,
  1969,    19.32,     173.83,
  1985,    19.37,     171.61,
  2003,    19.44,     165.63
)

df_fs_long <- df_fs |>
  pivot_longer(cols = c(f_buffer, f_distancia), names_to = "instrumento", values_to = "f_stat") |>
  mutate(
    instrumento_label = if_else(instrumento == "f_buffer",
                                "Buffer Density IV (Synthetic LCP Density)",
                                "Continuous Distance IV (log Distance to LCP)")
  )

p_c <- ggplot() +
  annotate("rect", xmin = 1855, xmax = 2006, ymin = 1, ymax = 10,
           fill = "grey85", alpha = 0.55) +
  geom_hline(yintercept = 10, linetype = "dashed", color = cor_weak, linewidth = 0.9) +
  annotate("text", x = 1860, y = 7.5,
           label = "Weak Instrument Threshold (F = 10; Staiger & Stock, 1997)",
           color = cor_weak, fontface = "bold", size = 3.3, hjust = 0) +
  geom_line(data = df_fs_long, aes(x = ano, y = f_stat, color = instrumento_label, linetype = instrumento_label), linewidth = 0.95) +
  geom_point(data = df_fs_long, aes(x = ano, y = f_stat, color = instrumento_label, shape = instrumento_label), size = 3.2) +
  # Anotações descritivas reposicionadas sem sobreposição
  annotate("text", x = 1970, y = 42,
           label = "Buffer Density IV (Main):\nAll historical cuts have F > 14 (Consolidated F ≈ 19.3)",
           color = cor_2sls, fontface = "bold", size = 3.0, hjust = 0.5) +
  annotate("text", x = 1968, y = 800,
           label = "Continuous Distance IV:\nHigh F driven by macro coastal gradient",
           color = cor_distiv, fontface = "bold.italic", size = 3.0, hjust = 0.5) +
  scale_y_log10(
    breaks = c(1, 5, 10, 20, 50, 100, 500, 1000, 10000, 100000, 500000),
    labels = c("1", "5", "10", "20", "50", "100", "500", "1,000", "10,000", "100,000", "500,000"),
    limits = c(1, 600000)
  ) +
  scale_x_continuous(breaks = df_fs$ano) +
  scale_color_manual(values = c("Buffer Density IV (Synthetic LCP Density)" = cor_2sls,
                                "Continuous Distance IV (log Distance to LCP)" = cor_distiv)) +
  scale_linetype_manual(values = c("Buffer Density IV (Synthetic LCP Density)" = "solid",
                                  "Continuous Distance IV (log Distance to LCP)" = "dashed")) +
  scale_shape_manual(values = c("Buffer Density IV (Synthetic LCP Density)" = 16,
                                "Continuous Distance IV (log Distance to LCP)" = 15)) +
  labs(
    title = "Figure C: First-Stage Instrument Strength Across Historical Networks (1858–2003)",
    subtitle = "Effective Kleibergen-Paap / Montiel-Pflueger First-Stage F-Statistic vs. Weak Instrument Benchmark (F = 10)",
    x = "Historical Railway Network Cutoff Year",
    y = "First-Stage F-Statistic (Logarithmic Scale)",
    color = "Instrument Formulation",
    linetype = "Instrument Formulation",
    shape = "Instrument Formulation",
    caption = "Notes: Log10 vertical scale. All specifications exclude network endpoints and include state fixed effects and baseline geographic controls.\nBuffer Density IV comfortably surpasses the Staiger-Stock F > 10 benchmark across every historical network (min F = 14.55 in 1884).\nData source: first_stage_buffer_density_sem_pontas_baseline.csv and second_stage_distancia_continua.csv."
  ) +
  tema_paper() +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 35, hjust = 1, vjust = 1)
  )

ggsave(file.path(dir_figuras, "grafico_first_stage_f_tempo.png"),
       plot = p_c, width = 10.5, height = 6.0, dpi = 300, bg = "white")
ggsave(file.path(dir_figuras, "grafico_first_stage_f_tempo.pdf"),
       plot = p_c, width = 10.5, height = 6.0, device = cairo_pdf, bg = "white")
cat("  [OK] Salvo grafico_first_stage_f_tempo (.png e .pdf)\n")


# ==============================================================================
# 4. GRÁFICO D: Selection Bias Scatter (1920 GDP vs. 1950 Railway Density)
# ==============================================================================
cat("\n>>> Gerando Gráfico D: Selection Bias Scatter Plot...\n")

base_rds <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")

df_d <- base_rds |>
  filter(state_abbr %in% ne_states) |>
  filter(!is.na(pib_1920) & pib_1920 > 0, !is.na(densidade_buffer_real_1950)) |>
  mutate(
    log_pib_1920 = log(pib_1920),
    state_abbr = factor(state_abbr, levels = c("AL", "BA", "CE", "MA", "PB", "PE", "PI", "RN", "SE"))
  )

n_d <- nrow(df_d)
cor_d <- cor(df_d$densidade_buffer_real_1950, df_d$log_pib_1920)
fit_d <- lm(log_pib_1920 ~ densidade_buffer_real_1950, data = df_d)
coef_d <- coef(fit_d)[2]
se_d <- summary(fit_d)$coefficients[2, 2]
p_val_d <- summary(fit_d)$coefficients[2, 4]

paleta_estados <- c(
  "AL" = "#E41A1C", "BA" = "#377EB8", "CE" = "#4DAF4A",
  "MA" = "#984EA3", "PB" = "#FF7F00", "PE" = "#A65628",
  "PI" = "#F781BF", "RN" = "#17BECF", "SE" = "#BCBD22"
)

p_d <- ggplot(df_d, aes(x = densidade_buffer_real_1950, y = log_pib_1920)) +
  geom_point(aes(color = state_abbr), alpha = 0.72, size = 2.4) +
  geom_smooth(method = "lm", color = "black", fill = "grey65", alpha = 0.35, linewidth = 1.05) +
  annotate(
    "label",
    x = 0.02, y = 12.3,
    label = sprintf("Pre-Existing Selection Evidence:\nPearson r = +%.2f (p = 5.05 × 10⁻¹⁴)\nOLS Slope = +%.2f (SE = %.2f, t = 7.75)\nWith State FE: Slope = +1.27 (p < 0.001)\nSample: N = %d AMCs",
                    cor_d, coef_d, se_d, n_d),
    hjust = 0, vjust = 1, size = 3.2, fontface = "italic",
    fill = "white", color = "grey15"
  ) +
  scale_color_manual(values = paleta_estados) +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    breaks = seq(0, 1, by = 0.2),
    limits = c(0, 1.02)
  ) +
  scale_y_continuous(breaks = seq(6, 13, by = 1), limits = c(5.8, 13.0)) +
  labs(
    title = "Figure D: Selection Bias — 1950 Railway Buffer Density vs. Pre-Existing 1920 Municipal GDP",
    subtitle = "Municipalities with higher future railway exposure were systematically richer prior to network consolidation",
    caption = "Notes: Each point represents an Area Mínima Comparável (AMC) in Northeast Brazil. Linear fit line with 95% confidence interval.\nThe positive slope reveals that railway routes targeted historically productive, dynamic export centers.\nNaive OLS regressions without instrumental variables conflate this pre-existing selection with true causal infrastructure returns.",
    x = "1950 Real Railway Buffer Density (5 km Buffer Area / Total AMC Area)",
    y = "Historical Municipal GDP in 1920 (log)",
    color = "State (UF)"
  ) +
  tema_paper() +
  guides(color = guide_legend(nrow = 1, override.aes = list(alpha = 1, size = 3.2)))

ggsave(file.path(dir_figuras, "grafico_selecao_scatter_1920.png"),
       plot = p_d, width = 10.0, height = 6.2, dpi = 300, bg = "white")
ggsave(file.path(dir_figuras, "grafico_selecao_scatter_1920.pdf"),
       plot = p_d, width = 10.0, height = 6.2, device = cairo_pdf, bg = "white")
cat("  [OK] Salvo grafico_selecao_scatter_1920 (.png e .pdf)\n")

cat("\n==============================================================================\n")
cat(">>> Todos os 4 gráficos (8 arquivos: 4 PNG + 4 PDF) foram gerados com sucesso!\n")
cat("==============================================================================\n")
