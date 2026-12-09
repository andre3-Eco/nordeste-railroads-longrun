# ==============================================================================
# SCRIPT COMPLETO: GRÁFICOS E TABELAS COMPARATIVOS ENTRE MÉTODOS DE ESTIMAÇÃO
# Para o relatório: "Steam Engines in the Backlands — Métodos Alternativos"
# 
# Gera TODOS os gráficos análogos ao artigo, mas para cada método:
# - Figura 2 (persistência temporal): 4 métodos individuais + painel comparativo
# - Figura 3 (efeitos multidimensionais): 4 métodos individuais + painel comparativo
# - Gráficos de primeiro estágio (coeficientes e F-stats)
# - Tabelas comparativas em Markdown e LaTeX
# - Gráficos de síntese: viés de seleção, inversão de sinal, hierarquia setorial
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(patchwork)
  library(scales)
})

if (!exists("data.wd")) {
  data.wd <- getwd()
}
setwd(data.wd)

cat("========================================================================\n")
cat("GERANDO TODOS OS GRÁFICOS E TABELAS COMPARATIVOS COMPLETOS\n")
cat("========================================================================\n\n")

# ------------------------------------------------------------------------------
# CONFIGURAÇÕES VISUAIS (PADRÃO DO ARTIGO)
# ------------------------------------------------------------------------------
tema_artigo <- theme_minimal() +
  theme(
    panel.grid.major = element_line(linetype = "dashed", color = "gray90"),
    panel.grid.minor = element_line(linetype = "dashed", color = "gray95"),
    axis.line = element_line(color = "black", linewidth = 0.6),
    axis.ticks = element_line(color = "black", linewidth = 0.6),
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(color = "black", size = 11),
    plot.title = element_text(size = 12, face = "bold", hjust = 0),
    plot.subtitle = element_text(size = 9.5, color = "gray30", hjust = 0),
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 9.5),
    legend.background = element_blank(),
    legend.key = element_blank(),
    legend.position = "bottom"
  )

cores_tratamentos <- c(
  "1911" = "#5c4163",
  "1936" = "#80c47d",
  "1950" = "#d4a373"
)

cores_metodos <- c(
  "2SLS Buffer IV"    = "#2166AC",
  "OLS (FE Estado)"   = "#5c4163",
  "OLS (Sem FE)"      = "#D6604D",
  "2SLS Distância IV" = "#1B7837"
)

cores_setores <- c(
  "Agriculture" = "#5c4163",
  "Industry"    = "#80c47d",
  "Services"    = "#d4a373"
)

cores_sociais <- c(
  "General HDI"       = "#5c4163",
  "Income HDI"        = "#80c47d",
  "Urbanization Rate" = "#d4a373"
)

pd <- position_dodge(width = 0.55)

dir.create("03-resultados/figuras", showWarnings = FALSE, recursive = TRUE)
dir.create("03-resultados/tabelas", showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------------------------
# CARREGAR DADOS
# ------------------------------------------------------------------------------
cat("Carregando dados...\n")
df_fs   <- read_csv("03-resultados/csv/exercicio_primeiro_estagio_comparativo.csv", show_col_types = FALSE)
df_pers <- read_csv("03-resultados/csv/exercicio_persistencia_comparativo.csv", show_col_types = FALSE)
df_multi <- read_csv("03-resultados/csv/exercicio_multidimensional_comparativo.csv", show_col_types = FALSE)

cat(sprintf("  FS: %d rows | Persistência: %d rows | Multi: %d rows\n",
            nrow(df_fs), nrow(df_pers), nrow(df_multi)))

# ==============================================================================
# PARTE 1: PRIMEIRO ESTÁGIO COMPARATIVO
# ==============================================================================
cat("\n1. Gráficos de Primeiro Estágio...\n")

# 1A. Coeficientes do Primeiro Estágio
p_fs_buf <- ggplot(df_fs |> filter(tipo_instrumento == "Buffer Density"),
                   aes(x = ano, y = coeficiente, color = metodo, linetype = metodo)) +
  geom_hline(yintercept = 0, color = "gray40", linewidth = 0.7) +
  geom_ribbon(aes(ymin = coeficiente - 1.96*erro_padrao,
                  ymax = coeficiente + 1.96*erro_padrao,
                  fill = metodo), alpha = 0.15, color = NA) +
  geom_line(linewidth = 1.1) +
  geom_point(shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = c("2SLS Buffer (FE Estado)" = "#2166AC",
                                 "Buffer (Sem FE)" = "#D6604D")) +
  scale_fill_manual(values = c("2SLS Buffer (FE Estado)" = "#2166AC",
                                "Buffer (Sem FE)" = "#D6604D"), guide = "none") +
  scale_x_continuous(breaks = c(1858, 1884, 1900, 1911, 1922, 1936, 1950, 1969)) +
  labs(
    title = "A. Buffer Density — Primeiro Estágio",
    subtitle = "Coeficiente do instrumento sintético (LCP buffer) sobre o tratamento real (buffer density)",
    x = "Ano da Rede Histórica", y = "Coeficiente (1º Estágio)",
    color = "Especificação:", linetype = "Especificação:"
  ) +
  tema_artigo +
  theme(axis.text.x = element_text(angle = 35, hjust = 1))

p_fs_dist <- ggplot(df_fs |> filter(tipo_instrumento == "Continuous Distance"),
                    aes(x = ano, y = coeficiente, color = metodo, linetype = metodo)) +
  geom_hline(yintercept = 0, color = "gray40", linewidth = 0.7) +
  geom_ribbon(aes(ymin = coeficiente - 1.96*erro_padrao,
                  ymax = coeficiente + 1.96*erro_padrao,
                  fill = metodo), alpha = 0.15, color = NA) +
  geom_line(linewidth = 1.1) +
  geom_point(shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = c("2SLS Distância (FE Estado)" = "#1B7837",
                                 "Distância (Sem FE)" = "#762a83")) +
  scale_fill_manual(values = c("2SLS Distância (FE Estado)" = "#1B7837",
                                "Distância (Sem FE)" = "#762a83"), guide = "none") +
  scale_x_continuous(breaks = c(1858, 1884, 1900, 1911, 1922, 1936, 1950, 1969)) +
  labs(
    title = "B. Distância Contínua — Primeiro Estágio",
    subtitle = "Coeficiente do log(Dist. LCP sintética) sobre log(Dist. ferrovia real)",
    x = "Ano da Rede Histórica", y = "",
    color = "Especificação:", linetype = "Especificação:"
  ) +
  tema_artigo +
  theme(axis.text.x = element_text(angle = 35, hjust = 1))

fig_fs_coef <- (p_fs_buf + p_fs_dist) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom")
ggsave("03-resultados/figuras/fig_metodos_primeiro_estagio_coeficientes.png",
       fig_fs_coef, width = 13, height = 5.5, dpi = 300, bg = "white")
cat("  ✓ Primeiro estágio — coeficientes\n")

# 1B. F-Statistic do Primeiro Estágio
p_fstat_buf <- ggplot(df_fs |> filter(tipo_instrumento == "Buffer Density"),
                      aes(x = ano, y = f_stat, color = metodo)) +
  geom_hline(yintercept = 10, linetype = "dashed", color = "#D6604D", linewidth = 0.9) +
  annotate("text", x = 1875, y = 16, label = "Staiger-Stock (F=10)",
           color = "#D6604D", size = 3, fontface = "italic") +
  geom_line(linewidth = 1.1) +
  geom_point(shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = c("2SLS Buffer (FE Estado)" = "#2166AC",
                                 "Buffer (Sem FE)" = "#D6604D")) +
  scale_x_continuous(breaks = c(1858, 1884, 1900, 1911, 1922, 1936, 1950, 1969)) +
  scale_y_log10(labels = number_format(accuracy = 1)) +
  labs(title = "C. Buffer Density — Kleibergen-Paap F-Statistic",
       subtitle = "Força do instrumento ao longo da expansão ferroviária (escala log)",
       x = "Ano da Rede", y = "F-Stat (log scale)", color = "Modelo:") +
  tema_artigo + theme(axis.text.x = element_text(angle = 35, hjust = 1))

p_fstat_dist <- ggplot(df_fs |> filter(tipo_instrumento == "Continuous Distance"),
                       aes(x = ano, y = f_stat, color = metodo)) +
  geom_hline(yintercept = 10, linetype = "dashed", color = "#D6604D", linewidth = 0.9) +
  geom_hline(yintercept = 104.7, linetype = "dotted", color = "gray40", linewidth = 0.8) +
  annotate("text", x = 1875, y = 135, label = "Lee et al. (F=104.7)",
           color = "gray30", size = 3, fontface = "italic") +
  geom_line(linewidth = 1.1) +
  geom_point(shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = c("2SLS Distância (FE Estado)" = "#1B7837",
                                 "Distância (Sem FE)" = "#762a83")) +
  scale_x_continuous(breaks = c(1858, 1884, 1900, 1911, 1922, 1936, 1950, 1969)) +
  scale_y_log10(labels = number_format(accuracy = 1)) +
  labs(title = "D. Distância Contínua — Kleibergen-Paap F-Statistic",
       subtitle = "F-stat é muito alto por correlação mecânica entre distâncias geográficas",
       x = "Ano da Rede", y = "", color = "Modelo:") +
  tema_artigo + theme(axis.text.x = element_text(angle = 35, hjust = 1))

fig_fstat <- (p_fstat_buf + p_fstat_dist) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom")
ggsave("03-resultados/figuras/fig_metodos_primeiro_estagio_fstat.png",
       fig_fstat, width = 13, height = 5.5, dpi = 300, bg = "white")
cat("  ✓ Primeiro estágio — F-statistics\n")

# ==============================================================================
# PARTE 2: FIGURA 2 ANÁLOGA — PERSISTÊNCIA TEMPORAL POR MÉTODO
# ==============================================================================
cat("\n2. Gráficos de Persistência Temporal (análogo Figura 2)...\n")

gerar_fig2 <- function(dados, metodo_nome, titulo_sub, cores = cores_tratamentos) {
  df_sub <- dados |>
    filter(metodo == metodo_nome) |>
    mutate(Treatment = factor(ano_tratamento, labels = paste0("Network ", sort(unique(ano_tratamento)))))

  df_gdp <- df_sub |> filter(tipo_outcome == "GDP")
  df_pop <- df_sub |> filter(tipo_outcome == "Population")

  p_gdp <- ggplot(df_gdp, aes(x = as.factor(ano_outcome), y = coeficiente,
                               color = as.factor(ano_tratamento),
                               group = as.factor(ano_tratamento))) +
    geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd,
                  width = 0, linewidth = 0.9) +
    geom_point(position = pd, shape = 21, fill = "white", size = 2.7, stroke = 1.3) +
    scale_color_manual(values = cores_tratamentos, name = "Historical\nNetwork:") +
    scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
    labs(title = paste0("A. Local GDP (log) — ", titulo_sub),
         x = "Outcome Year", y = "Marginal Effect") +
    tema_artigo

  p_pop <- ggplot(df_pop, aes(x = as.factor(ano_outcome), y = coeficiente,
                               color = as.factor(ano_tratamento),
                               group = as.factor(ano_tratamento))) +
    geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd,
                  width = 0, linewidth = 0.9) +
    geom_point(position = pd, shape = 21, fill = "white", size = 2.7, stroke = 1.3) +
    scale_color_manual(values = cores_tratamentos, name = "Historical\nNetwork:") +
    scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
    labs(title = paste0("B. Population (log) — ", titulo_sub),
         x = "Outcome Year", y = "") +
    tema_artigo

  (p_gdp + p_pop) + plot_layout(guides = "collect") &
    theme(legend.position = "bottom", legend.direction = "horizontal",
          legend.box.margin = margin(t = 8))
}

# Individual por método
metodos_lista <- list(
  list(nome = "2SLS Buffer IV",    arq = "fig2_metodo_buffer_iv",    titulo = "2SLS Buffer Density (Article Method)"),
  list(nome = "OLS (FE Estado)",   arq = "fig2_metodo_ols_fe",       titulo = "OLS with State Fixed Effects"),
  list(nome = "OLS (Sem FE)",      arq = "fig2_metodo_ols_nofe",     titulo = "Simple OLS (No Fixed Effects)"),
  list(nome = "2SLS Distância IV", arq = "fig2_metodo_distancia_iv", titulo = "2SLS Continuous Distance (Literature Method)")
)

for (m in metodos_lista) {
  fig <- gerar_fig2(df_pers, m$nome, m$titulo)
  ggsave(paste0("03-resultados/figuras/", m$arq, ".png"),
         fig, width = 12, height = 5.5, dpi = 300, bg = "white")
}
cat("  ✓ Figura 2 por método (4 gráficos)\n")

# Painel Comparativo — Todos os Métodos para Rede de 1950
df_pers_50 <- df_pers |> filter(ano_tratamento == 1950)

p_comp_gdp <- ggplot(df_pers_50 |> filter(tipo_outcome == "GDP"),
                     aes(x = as.factor(ano_outcome), y = coeficiente,
                         color = metodo, group = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.9) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd,
                width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.8, stroke = 1.3) +
  scale_color_manual(values = cores_metodos) +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.15))) +
  labs(title = "A. Local GDP (log) — All Methods Compared",
       subtitle = "Treatment: 1950 railway network. Points are coefficients with 95% CI.",
       x = "Outcome Year", y = "Marginal Effect", color = "Estimation Method:") +
  tema_artigo

p_comp_pop <- ggplot(df_pers_50 |> filter(tipo_outcome == "Population"),
                     aes(x = as.factor(ano_outcome), y = coeficiente,
                         color = metodo, group = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.9) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd,
                width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.8, stroke = 1.3) +
  scale_color_manual(values = cores_metodos) +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.15))) +
  labs(title = "B. Population (log) — All Methods Compared",
       subtitle = "Treatment: 1950 railway network.",
       x = "Outcome Year", y = "", color = "Estimation Method:") +
  tema_artigo

fig_comp_pers <- (p_comp_gdp + p_comp_pop) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom")
ggsave("03-resultados/figuras/fig_comparativo_persistencia_4metodos.png",
       fig_comp_pers, width = 13, height = 5.8, dpi = 300, bg = "white")
cat("  ✓ Comparativo de persistência — 4 métodos em 1 gráfico\n")

# Grade 2x2: PIB — todos os métodos com painéis separados
p_grade_gdp <- ggplot(df_pers |> filter(tipo_outcome == "GDP"),
                      aes(x = as.factor(ano_outcome), y = coeficiente,
                          color = as.factor(ano_tratamento),
                          group = as.factor(ano_tratamento))) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.7) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd,
                width = 0, linewidth = 0.7) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.2, stroke = 1.1) +
  facet_wrap(~metodo, scales = "free_y", ncol = 2) +
  scale_color_manual(values = cores_tratamentos, name = "Historical Network:") +
  labs(
    title = "Long-Run Effects on Local GDP — Structural Comparison of 4 Estimation Methods",
    subtitle = "Each panel uses its own y-axis scale, revealing the massive difference in estimated magnitudes between methods",
    x = "Outcome Year (GDP)", y = "Marginal Effect"
  ) +
  tema_artigo +
  theme(strip.text = element_text(face = "bold", size = 10.5),
        strip.background = element_rect(fill = "gray95", color = "gray80"))

ggsave("03-resultados/figuras/fig_grade_2x2_gdp_4metodos.png",
       p_grade_gdp, width = 13, height = 9, dpi = 300, bg = "white")
cat("  ✓ Grade 2x2 de PIB — 4 métodos\n")

# ==============================================================================
# PARTE 3: FIGURA 3 ANÁLOGA — EFEITOS MULTIDIMENSIONAIS
# ==============================================================================
cat("\n3. Gráficos Multidimensionais (análogo Figura 3)...\n")

gerar_fig3 <- function(dados, metodo_nome, titulo_sub) {
  df_sub <- dados |> filter(metodo == metodo_nome)
  df_a <- df_sub |> filter(painel == "Panel A") |>
    mutate(categoria = factor(categoria, levels = c("Agriculture", "Industry", "Services")))
  df_b <- df_sub |> filter(painel == "Panel B") |>
    mutate(categoria = factor(categoria, levels = c("General HDI", "Income HDI", "Urbanization Rate")))

  p_a <- ggplot(df_a, aes(x = as.factor(ano_outcome), y = coeficiente, color = categoria)) +
    geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd,
                  width = 0, linewidth = 0.9) +
    geom_point(position = pd, shape = 21, fill = "white", size = 2.7, stroke = 1.3) +
    scale_color_manual(values = cores_setores) +
    scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
    labs(title = paste0("A. Sectoral GDP — ", titulo_sub),
         x = "Year", y = "Marginal Effect", color = "Sector:") +
    tema_artigo

  p_b <- ggplot(df_b, aes(x = as.factor(ano_outcome), y = coeficiente, color = categoria)) +
    geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd,
                  width = 0, linewidth = 0.9) +
    geom_point(position = pd, shape = 21, fill = "white", size = 2.7, stroke = 1.3) +
    scale_color_manual(values = cores_sociais) +
    scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
    labs(title = paste0("B. HDI & Urbanization — ", titulo_sub),
         x = "Year", y = "", color = "Indicator:") +
    tema_artigo

  (p_a + p_b) + plot_layout(guides = "collect") &
    theme(legend.position = "bottom", legend.direction = "horizontal",
          legend.box.margin = margin(t = 8))
}

for (m in metodos_lista) {
  fig <- gerar_fig3(df_multi, m$nome, m$titulo)
  arq <- gsub("fig2", "fig3", m$arq)
  ggsave(paste0("03-resultados/figuras/", arq, ".png"),
         fig, width = 12, height = 5.8, dpi = 300, bg = "white")
}
cat("  ✓ Figura 3 por método (4 gráficos)\n")

# Comparativo setorial — todos os métodos, um painel por setor
p_setorial_comp <- ggplot(df_multi |> filter(painel == "Panel A"),
                           aes(x = as.factor(ano_outcome), y = coeficiente, color = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.7) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd,
                width = 0, linewidth = 0.7) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.2, stroke = 1.1) +
  facet_wrap(~categoria, scales = "free_y", ncol = 3) +
  scale_color_manual(values = cores_metodos) +
  labs(
    title = "Sectoral GDP Effects (1970–2020) — Comparison Across 4 Estimation Methods",
    subtitle = "1950 treatment. Note sign reversal in Agriculture (OLS) and sign reversal across all sectors (Distance IV).",
    x = "Outcome Year", y = "Marginal Effect", color = "Estimation Method:"
  ) +
  tema_artigo +
  theme(strip.text = element_text(face = "bold", size = 11),
        strip.background = element_rect(fill = "gray95", color = "gray80"))

ggsave("03-resultados/figuras/fig_comparativo_setorial_4metodos.png",
       p_setorial_comp, width = 14, height = 5.5, dpi = 300, bg = "white")
cat("  ✓ Comparativo setorial — 4 métodos\n")

# Comparativo social — todos os métodos, um painel por indicador
p_social_comp <- ggplot(df_multi |> filter(painel == "Panel B"),
                         aes(x = as.factor(ano_outcome), y = coeficiente, color = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.7) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd,
                width = 0, linewidth = 0.7) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.4, stroke = 1.2) +
  facet_wrap(~categoria, scales = "free_y", ncol = 3) +
  scale_color_manual(values = cores_metodos) +
  labs(
    title = "Social and Urban Indicators (1991–2010) — Comparison Across 4 Estimation Methods",
    subtitle = "1950 treatment. OLS finds significance for MHDI; Buffer IV has larger but less precise estimates.",
    x = "Census Year", y = "Marginal Effect", color = "Estimation Method:"
  ) +
  tema_artigo +
  theme(strip.text = element_text(face = "bold", size = 11),
        strip.background = element_rect(fill = "gray95", color = "gray80"))

ggsave("03-resultados/figuras/fig_comparativo_social_4metodos.png",
       p_social_comp, width = 14, height = 5.5, dpi = 300, bg = "white")
cat("  ✓ Comparativo social — 4 métodos\n")

# ==============================================================================
# PARTE 4: GRÁFICOS DE SÍNTESE — VIÉS E HIERARQUIA
# ==============================================================================
cat("\n4. Gráficos de Síntese...\n")

# 4A. Gráfico de Resumo: coeficientes de PIB 2021 por método (rede de 1950)
df_resumo_pib <- df_pers |>
  filter(tipo_outcome == "GDP", ano_tratamento == 1950, ano_outcome == 2021) |>
  mutate(
    metodo = factor(metodo, levels = names(cores_metodos)),
    sinal = ifelse(coeficiente > 0, "Positive", "Negative"),
    sig_label = case_when(
      p_valor < 0.01 ~ "***",
      p_valor < 0.05 ~ "**",
      p_valor < 0.10 ~ "*",
      TRUE ~ ""
    )
  )

p_resumo_pib <- ggplot(df_resumo_pib, aes(x = metodo, y = coeficiente, fill = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.9) +
  geom_col(width = 0.55, alpha = 0.85) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, linewidth = 0.9) +
  geom_text(aes(label = sig_label,
                y = ifelse(coeficiente > 0, ci_upper + 0.15, ci_lower - 0.15)),
            size = 4.5, fontface = "bold") +
  scale_fill_manual(values = cores_metodos, guide = "none") +
  labs(
    title = "Log Local GDP (2021) — Summary by Estimation Method",
    subtitle = "Treatment: 1950 railway buffer density. Error bars: 95% CI. *p<0.10, **p<0.05, ***p<0.01",
    x = "Estimation Method", y = "Marginal Effect on Log GDP 2021"
  ) +
  tema_artigo +
  theme(axis.text.x = element_text(angle = 15, hjust = 1, size = 10))

ggsave("03-resultados/figuras/fig_sintese_coeficientes_pib2021.png",
       p_resumo_pib, width = 9, height = 6, dpi = 300, bg = "white")
cat("  ✓ Síntese — coeficientes PIB 2021\n")

# 4B. Gráfico Setorial Resumido (2010 e 2020 por método, barra agrupada)
df_resumo_setorial <- df_multi |>
  filter(painel == "Panel A", ano_outcome %in% c(2010, 2020)) |>
  mutate(
    metodo = factor(metodo, levels = names(cores_metodos)),
    categoria = factor(categoria, levels = c("Agriculture", "Industry", "Services")),
    sig = case_when(
      p_valor < 0.01 ~ "***", p_valor < 0.05 ~ "**",
      p_valor < 0.10 ~ "*", TRUE ~ ""
    ),
    label = paste0(round(coeficiente, 2), sig)
  )

p_setorial_resumo <- ggplot(df_resumo_setorial |> filter(ano_outcome == 2020),
                             aes(x = categoria, y = coeficiente, fill = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65, alpha = 0.85) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = position_dodge(width = 0.72), width = 0.22, linewidth = 0.8) +
  scale_fill_manual(values = cores_metodos) +
  labs(
    title = "Sectoral GDP (2020) by Estimation Method — Sign Conflicts Revealed",
    subtitle = "Note: OLS estimates negative agriculture effect; Distance IV reverses sign for Industry and Services.",
    x = "Sector", y = "Marginal Effect on Log Sectoral GDP (2020)", fill = "Method:"
  ) +
  tema_artigo +
  theme(legend.position = "bottom")

ggsave("03-resultados/figuras/fig_sintese_setorial_2020_metodos.png",
       p_setorial_resumo, width = 11, height = 6, dpi = 300, bg = "white")
cat("  ✓ Síntese setorial 2020\n")

# 4C. Trajetória comparativa de magnitudes: viés de seleção ao longo do tempo
df_traj_vies <- df_pers |>
  filter(tipo_outcome == "GDP", ano_tratamento == 1950,
         metodo %in% c("2SLS Buffer IV", "OLS (FE Estado)")) |>
  mutate(metodo = factor(metodo, levels = c("2SLS Buffer IV", "OLS (FE Estado)")))

p_vies <- ggplot(df_traj_vies, aes(x = ano_outcome, y = coeficiente,
                                    color = metodo, linetype = metodo)) +
  geom_hline(yintercept = 0, color = "gray40", linewidth = 0.7) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper, fill = metodo), alpha = 0.15, color = NA) +
  geom_line(linewidth = 1.3) +
  geom_point(shape = 21, fill = "white", size = 3, stroke = 1.3) +
  scale_color_manual(values = c("2SLS Buffer IV" = "#2166AC", "OLS (FE Estado)" = "#5c4163")) +
  scale_fill_manual(values = c("2SLS Buffer IV" = "#2166AC", "OLS (FE Estado)" = "#5c4163"), guide = "none") +
  scale_x_continuous(breaks = c(1970, 1980, 1996, 2000, 2010, 2021)) +
  annotate("segment", x = 2010, xend = 2021,
           y = 4.201, yend = 4.365, color = "#2166AC", arrow = NULL) +
  labs(
    title = "Selection Bias in Railway Effects: IV vs. OLS Over Time",
    subtitle = "The gap between IV (Buffer) and OLS (State FE) reveals the downward attenuation bias from endogenous placement.\n1950 railway network → Local GDP (1970–2021). Shaded areas: 95% CI.",
    x = "Outcome Year", y = "Marginal Effect on Log GDP",
    color = "Estimation Method:", linetype = "Estimation Method:"
  ) +
  tema_artigo +
  theme(legend.position = "bottom")

ggsave("03-resultados/figuras/fig_vies_selecao_iv_vs_ols.png",
       p_vies, width = 10, height = 6, dpi = 300, bg = "white")
cat("  ✓ Viés de seleção IV vs. OLS\n")

# ==============================================================================
# PARTE 5: TABELAS FINAIS
# ==============================================================================
cat("\n5. Compilando tabelas finais...\n")

# Tabela-síntese: PIB e Pop. em anos selecionados (1970, 2000, 2010, 2021)
anos_sel <- c(1970, 2000, 2010, 2021)
df_tab_pib <- df_pers |>
  filter(tipo_outcome == "GDP", ano_tratamento == 1950, ano_outcome %in% anos_sel) |>
  mutate(
    sig = case_when(p_valor < 0.01 ~ "***", p_valor < 0.05 ~ "**",
                    p_valor < 0.10 ~ "*", TRUE ~ ""),
    cel = sprintf("%.3f%s (%.3f)", coeficiente, sig, erro_padrao)
  ) |>
  select(ano_outcome, metodo, cel) |>
  pivot_wider(names_from = metodo, values_from = cel)

anos_pop_sel <- c(1970, 2000, 2010, 2022)
df_tab_pop <- df_pers |>
  filter(tipo_outcome == "Population", ano_tratamento == 1950, ano_outcome %in% anos_pop_sel) |>
  mutate(
    sig = case_when(p_valor < 0.01 ~ "***", p_valor < 0.05 ~ "**",
                    p_valor < 0.10 ~ "*", TRUE ~ ""),
    cel = sprintf("%.3f%s (%.3f)", coeficiente, sig, erro_padrao)
  ) |>
  select(ano_outcome, metodo, cel) |>
  pivot_wider(names_from = metodo, values_from = cel)

# Exportar CSV das tabelas síntese
write_csv(df_tab_pib, "03-resultados/tabelas/tabela_sintese_pib_4metodos.csv")
write_csv(df_tab_pop, "03-resultados/tabelas/tabela_sintese_pop_4metodos.csv")

# Tabela multidimensional final (2020 e 2010)
df_tab_multi <- df_multi |>
  filter(ano_outcome %in% c(2010, 2020)) |>
  mutate(
    sig = case_when(p_valor < 0.01 ~ "***", p_valor < 0.05 ~ "**",
                    p_valor < 0.10 ~ "*", TRUE ~ ""),
    cel = sprintf("%.3f%s (%.3f)", coeficiente, sig, erro_padrao)
  ) |>
  select(painel, categoria, ano_outcome, metodo, cel) |>
  pivot_wider(names_from = metodo, values_from = cel)

write_csv(df_tab_multi, "03-resultados/tabelas/tabela_sintese_multidimensional_4metodos.csv")

cat("  ✓ Tabelas CSV exportadas\n")

cat("\n========================================================================\n")
cat("✅ TODOS OS GRÁFICOS E TABELAS GERADOS COM SUCESSO!\n")
cat("========================================================================\n")
cat("\nArquivos salvos em:\n")
cat("  Gráficos: 03-resultados/figuras/fig_*.png\n")
cat("  Tabelas:  03-resultados/tabelas/tabela_*.csv\n")
