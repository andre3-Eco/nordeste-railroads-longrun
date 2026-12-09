# ==============================================================================
# GERAÇÃO DE GRÁFICOS E TABELAS DO EXERCÍCIO COMPLETO DO ARTIGO
# Reprodução exata dos gráficos do artigo (Figuras 2 e 3) e Primeiro Estágio
# sob 4 formas de estimação:
# 1. 2SLS Buffer IV (Artigo)
# 2. OLS com Efeitos Fixos de Estado
# 3. OLS sem Efeitos Fixos (Simples)
# 4. 2SLS Distância Contínua (Literatura)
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
cat("INICIANDO RENDERIZAÇÃO DOS GRÁFICOS E TABELAS DO ARTIGO POR MÉTODO\n")
cat("========================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. TEMA E CORES PADRONIZADAS DO ARTIGO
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
  "1911" = "#5c4163", # Plum profundo
  "1936" = "#80c47d", # Verde suave
  "1950" = "#d4a373"  # Ouro terracota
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

cores_metodos <- c(
  "2SLS Buffer IV"     = "#2166AC", # Azul nobre
  "OLS (FE Estado)"    = "#5c4163", # Plum do artigo
  "OLS (Sem FE)"       = "#D6604D", # Terracota avermelhado
  "2SLS Distância IV"  = "#1B7837"  # Verde floresta
)

pd <- position_dodge(width = 0.55)

# ==============================================================================
# 2. CARREGAR BASES DO EXERCÍCIO
# ==============================================================================
df_fs <- read_csv("03-resultados/csv/exercicio_primeiro_estagio_comparativo.csv", show_col_types = FALSE)
df_pers <- read_csv("03-resultados/csv/exercicio_persistencia_comparativo.csv", show_col_types = FALSE)
df_multi <- read_csv("03-resultados/csv/exercicio_multidimensional_comparativo.csv", show_col_types = FALSE)

# ==============================================================================
# PARTE 1: GRÁFICOS DO PRIMEIRO ESTÁGIO (EXPANSÃO HISTÓRICA DA REDE)
# ==============================================================================
cat("1. Construindo gráficos de Primeiro Estágio...\n")

# A. Coeficientes do Primeiro Estágio ao Longo dos Anos
plot_fs_coef_buf <- ggplot(df_fs |> filter(tipo_instrumento == "Buffer Density"),
                           aes(x = ano, y = coeficiente, color = metodo, linetype = metodo)) +
  geom_hline(yintercept = 0, color = "gray40", linewidth = 0.7) +
  geom_line(linewidth = 1) +
  geom_point(shape = 21, fill = "white", size = 2.2, stroke = 1.1) +
  scale_color_manual(values = c("2SLS Buffer (FE Estado)" = "#5c4163", "Buffer (Sem FE)" = "#d4a373")) +
  scale_y_continuous(labels = number_format(accuracy = 0.05)) +
  labs(
    title = "A. Buffer Density: Primeiro Estágio",
    subtitle = "Coeficiente da Densidade Sintética sobre a Densidade Real",
    x = "Ano Histórico da Rede", y = "Coeficiente do 1º Estágio", color = "Especificação:", linetype = "Especificação:"
  ) +
  tema_artigo

plot_fs_coef_dist <- ggplot(df_fs |> filter(tipo_instrumento == "Continuous Distance"),
                            aes(x = ano, y = coeficiente, color = metodo, linetype = metodo)) +
  geom_hline(yintercept = 0, color = "gray40", linewidth = 0.7) +
  geom_line(linewidth = 1) +
  geom_point(shape = 21, fill = "white", size = 2.2, stroke = 1.1) +
  scale_color_manual(values = c("2SLS Distância (FE Estado)" = "#80c47d", "Distância (Sem FE)" = "#762a83")) +
  scale_y_continuous(labels = number_format(accuracy = 0.05)) +
  labs(
    title = "B. Distância Contínua: Primeiro Estágio",
    subtitle = "Coeficiente do log(Dist Sintética) sobre log(Dist Real)",
    x = "Ano Histórico da Rede", y = "", color = "Especificação:", linetype = "Especificação:"
  ) +
  tema_artigo

grafico_fs_coef <- (plot_fs_coef_buf + plot_fs_coef_dist) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")

ggsave("03-resultados/figuras/grafico_artigo_primeiro_estagio_coeficientes.png", grafico_fs_coef, width = 12, height = 5.5, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_primeiro_estagio_coeficientes.pdf", grafico_fs_coef, width = 12, height = 5.5)

# B. Estatísticas F do Primeiro Estágio (vs Staiger-Stock F=10 e Lee et al. F=104.7)
plot_fs_f_buf <- ggplot(df_fs |> filter(tipo_instrumento == "Buffer Density"),
                        aes(x = ano, y = f_stat, color = metodo)) +
  geom_rect(aes(xmin = -Inf, xmax = Inf, ymin = 0, ymax = 10), fill = "gray92", alpha = 0.05, color = NA) +
  geom_hline(yintercept = 10, linetype = "dashed", color = "#D6604D", linewidth = 0.8) +
  geom_line(linewidth = 1) +
  geom_point(shape = 21, fill = "white", size = 2.2, stroke = 1.1) +
  annotate("text", x = 1870, y = 14, label = "Limiar Staiger-Stock (F = 10)", color = "#D6604D", size = 3.2, fontface = "italic") +
  scale_color_manual(values = c("2SLS Buffer (FE Estado)" = "#5c4163", "Buffer (Sem FE)" = "#d4a373")) +
  labs(
    title = "A. Buffer Density: F-Statistic",
    subtitle = "Força do instrumento LCP ao longo da expansão ferroviária",
    x = "Ano da Rede", y = "Kleibergen-Paap F-Statistic", color = "Modelo:"
  ) +
  tema_artigo

plot_fs_f_dist <- ggplot(df_fs |> filter(tipo_instrumento == "Continuous Distance"),
                         aes(x = ano, y = f_stat, color = metodo)) +
  geom_rect(aes(xmin = -Inf, xmax = Inf, ymin = 0, ymax = 10), fill = "gray92", alpha = 0.05, color = NA) +
  geom_hline(yintercept = 10, linetype = "dashed", color = "#D6604D", linewidth = 0.8) +
  geom_hline(yintercept = 104.7, linetype = "dotted", color = "gray40", linewidth = 0.8) +
  geom_line(linewidth = 1) +
  geom_point(shape = 21, fill = "white", size = 2.2, stroke = 1.1) +
  annotate("text", x = 1870, y = 115, label = "Limiar Lee et al. (F = 104.7)", color = "gray30", size = 3, fontface = "italic") +
  scale_color_manual(values = c("2SLS Distância (FE Estado)" = "#80c47d", "Distância (Sem FE)" = "#762a83")) +
  labs(
    title = "B. Distância Contínua: F-Statistic",
    subtitle = "Força do instrumento de distância euclidiana ao longo da rede",
    x = "Ano da Rede", y = "", color = "Modelo:"
  ) +
  tema_artigo

grafico_fs_f <- (plot_fs_f_buf + plot_fs_f_dist) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")

ggsave("03-resultados/figuras/grafico_artigo_primeiro_estagio_f_stat.png", grafico_fs_f, width = 12, height = 5.5, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_primeiro_estagio_f_stat.pdf", grafico_fs_f, width = 12, height = 5.5)

# ==============================================================================
# PARTE 2: FIGURA 2 DO ARTIGO — PERSISTÊNCIA TEMPORAL POR MÉTODO
# ==============================================================================
cat("2. Construindo réplicas da Figura 2 por método...\n")

# Função para gerar o gráfico idêntico à Figura 2 para qualquer método específico
gerar_figura2_metodo <- function(dados, metodo_nome, titulo_sub) {
  df_sub <- dados |> 
    filter(metodo == metodo_nome) |>
    mutate(Treatment = as.factor(ano_tratamento))
  
  df_gdp <- df_sub |> filter(tipo_outcome == "GDP")
  df_pop <- df_sub |> filter(tipo_outcome == "Population")
  
  p_gdp <- ggplot(df_gdp, aes(x = as.factor(ano_outcome), y = coeficiente, color = Treatment)) +
    geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.8) +
    geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
    scale_color_manual(values = cores_tratamentos) +
    scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
    labs(title = paste0("A. Local GDP (log) — ", titulo_sub), x = "Year", y = "Marginal Effect") +
    tema_artigo
  
  p_pop <- ggplot(df_pop, aes(x = as.factor(ano_outcome), y = coeficiente, color = Treatment)) +
    geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.8) +
    geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
    scale_color_manual(values = cores_tratamentos) +
    scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
    labs(title = paste0("B. Population (log) — ", titulo_sub), x = "Year", y = "") +
    tema_artigo
  
  (p_gdp + p_pop) + plot_layout(guides = "collect") & 
    theme(legend.position = "bottom", legend.direction = "horizontal", legend.box.margin = margin(t = 8))
}

# 1. Réplica Exata do Artigo: 2SLS Buffer IV
fig2_buffer <- gerar_figura2_metodo(df_pers, "2SLS Buffer IV", "2SLS Buffer Density (Artigo)")
ggsave("03-resultados/figuras/grafico_artigo_fig2_buffer_iv.png", fig2_buffer, width = 12, height = 5.5, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_fig2_buffer_iv.pdf", fig2_buffer, width = 12, height = 5.5)

# 2. Mesma Figura sob OLS com FE de Estado
fig2_ols_fe <- gerar_figura2_metodo(df_pers, "OLS (FE Estado)", "OLS com Efeitos Fixos de Estado")
ggsave("03-resultados/figuras/grafico_artigo_fig2_ols_fe.png", fig2_ols_fe, width = 12, height = 5.5, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_fig2_ols_fe.pdf", fig2_ols_fe, width = 12, height = 5.5)

# 3. Mesma Figura sob OLS sem FE
fig2_ols_nofe <- gerar_figura2_metodo(df_pers, "OLS (Sem FE)", "OLS Simples (Sem Efeitos Fixos)")
ggsave("03-resultados/figuras/grafico_artigo_fig2_ols_nofe.png", fig2_ols_nofe, width = 12, height = 5.5, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_fig2_ols_nofe.pdf", fig2_ols_nofe, width = 12, height = 5.5)

# 4. Mesma Figura sob 2SLS Distância Contínua
fig2_dist <- gerar_figura2_metodo(df_pers, "2SLS Distância IV", "2SLS Distância Contínua (Literatura)")
ggsave("03-resultados/figuras/grafico_artigo_fig2_distancia_iv.png", fig2_dist, width = 12, height = 5.5, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_fig2_distancia_iv.pdf", fig2_dist, width = 12, height = 5.5)

# 5. Comparação Direta de Métodos para a Rede de 1950 (Evolução Temporal 1970–2022)
df_pers_50 <- df_pers |> filter(ano_tratamento == 1950)

p_comp_gdp <- ggplot(df_pers_50 |> filter(tipo_outcome == "GDP"),
                     aes(x = as.factor(ano_outcome), y = coeficiente, color = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.7, stroke = 1.2) +
  scale_color_manual(values = cores_metodos) +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.15))) +
  labs(title = "A. Local GDP (log) — Tratamento 1950", subtitle = "Comparação dos 4 Métodos de Estimação", x = "Year", y = "Marginal Effect", color = "Método:") +
  tema_artigo

p_comp_pop <- ggplot(df_pers_50 |> filter(tipo_outcome == "Population"),
                     aes(x = as.factor(ano_outcome), y = coeficiente, color = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.7, stroke = 1.2) +
  scale_color_manual(values = cores_metodos) +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.15))) +
  labs(title = "B. Population (log) — Tratamento 1950", subtitle = "Comparação dos 4 Métodos de Estimação", x = "Year", y = "", color = "Método:") +
  tema_artigo

grafico_comp_pers_50 <- (p_comp_gdp + p_comp_pop) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")

ggsave("03-resultados/figuras/grafico_artigo_fig2_comparacao_metodos.png", grafico_comp_pers_50, width = 12, height = 5.8, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_fig2_comparacao_metodos.pdf", grafico_comp_pers_50, width = 12, height = 5.8)

# 6. Painel Integrado em Grade 2x2: Os 4 Métodos da Persistência Temporal do PIB
p_grid_gdp <- ggplot(df_pers |> filter(tipo_outcome == "GDP"),
                     aes(x = as.factor(ano_outcome), y = coeficiente, color = as.factor(ano_tratamento))) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.7) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.7) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.2, stroke = 1.1) +
  facet_wrap(~metodo, scales = "free_y", ncol = 2) +
  scale_color_manual(values = cores_tratamentos) +
  labs(
    title = "Persistência do PIB Local (1970–2021): Comparação Estrutural dos 4 Métodos",
    subtitle = "Painéis com escalas próprias evidenciam a diferença abissal de magnitude e comportamento entre 2SLS e OLS",
    x = "Ano do PIB", y = "Efeito Marginal", color = "Tratamento Histórico:"
  ) +
  tema_artigo +
  theme(strip.text = element_text(face = "bold", size = 10.5))

ggsave("03-resultados/figuras/grafico_artigo_fig2_grid_4metodos.png", p_grid_gdp, width = 12, height = 8.5, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_fig2_grid_4metodos.pdf", p_grid_gdp, width = 12, height = 8.5)

# ==============================================================================
# PARTE 3: FIGURA 3 DO ARTIGO — EFEITOS MULTIDIMENSIONAIS (1950) POR MÉTODO
# ==============================================================================
cat("3. Construindo réplicas da Figura 3 por método...\n")

gerar_figura3_metodo <- function(dados, metodo_nome, titulo_sub) {
  df_sub <- dados |> filter(metodo == metodo_nome)
  
  df_pnl_a <- df_sub |> 
    filter(painel == "Panel A") |>
    mutate(categoria = factor(categoria, levels = c("Agriculture", "Industry", "Services")))
  
  df_pnl_b <- df_sub |> 
    filter(painel == "Panel B") |>
    mutate(categoria = factor(categoria, levels = c("General HDI", "Income HDI", "Urbanization Rate")))
  
  p_a <- ggplot(df_pnl_a, aes(x = as.factor(ano_outcome), y = coeficiente, color = categoria)) +
    geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.8) +
    geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
    scale_color_manual(values = cores_setores) +
    scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
    labs(title = paste0("A. Sectoral GDP — ", titulo_sub), x = "Year", y = "Marginal Effect", color = "Sector:") +
    tema_artigo
  
  p_b <- ggplot(df_pnl_b, aes(x = as.factor(ano_outcome), y = coeficiente, color = categoria)) +
    geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.8) +
    geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
    scale_color_manual(values = cores_sociais) +
    scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
    labs(title = paste0("B. HDI and Urbanization — ", titulo_sub), x = "Year", y = "", color = "Indicator:") +
    tema_artigo
  
  (p_a + p_b) + plot_layout(guides = "collect") & 
    theme(legend.position = "bottom", legend.direction = "horizontal", legend.box.margin = margin(t = 8))
}

# 1. Réplica Exata do Artigo: 2SLS Buffer IV
fig3_buffer <- gerar_figura3_metodo(df_multi, "2SLS Buffer IV", "2SLS Buffer Density (Artigo)")
ggsave("03-resultados/figuras/grafico_artigo_fig3_buffer_iv.png", fig3_buffer, width = 12, height = 5.8, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_fig3_buffer_iv.pdf", fig3_buffer, width = 12, height = 5.8)

# 2. Mesma Figura sob OLS com FE de Estado
fig3_ols_fe <- gerar_figura3_metodo(df_multi, "OLS (FE Estado)", "OLS com Efeitos Fixos de Estado")
ggsave("03-resultados/figuras/grafico_artigo_fig3_ols_fe.png", fig3_ols_fe, width = 12, height = 5.8, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_fig3_ols_fe.pdf", fig3_ols_fe, width = 12, height = 5.8)

# 3. Mesma Figura sob OLS sem FE
fig3_ols_nofe <- gerar_figura3_metodo(df_multi, "OLS (Sem FE)", "OLS Simples (Sem Efeitos Fixos)")
ggsave("03-resultados/figuras/grafico_artigo_fig3_ols_nofe.png", fig3_ols_nofe, width = 12, height = 5.8, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_fig3_ols_nofe.pdf", fig3_ols_nofe, width = 12, height = 5.8)

# 4. Mesma Figura sob 2SLS Distância Contínua (mostra inversão no Agro)
fig3_dist <- gerar_figura3_metodo(df_multi, "2SLS Distância IV", "2SLS Distância Contínua (Viés Mecânico)")
ggsave("03-resultados/figuras/grafico_artigo_fig3_distancia_iv.png", fig3_dist, width = 12, height = 5.8, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_fig3_distancia_iv.pdf", fig3_dist, width = 12, height = 5.8)

# 5. Comparativo Setorial Direto (Agro, Indústria, Serviços ao longo do tempo por método)
p_comp_setorial <- ggplot(df_multi |> filter(painel == "Panel A"),
                          aes(x = as.factor(ano_outcome), y = coeficiente, color = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.7) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.7) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.2, stroke = 1.1) +
  facet_wrap(~categoria, scales = "free_y", ncol = 3) +
  scale_color_manual(values = cores_metodos) +
  labs(
    title = "Decomposição Setorial do PIB (1970–2020) por Método de Estimação",
    subtitle = "Tratamento acumulado até 1950 (excluindo pontas). OLS subestima indústria e serviços; Distância IV inverte sinal no Agro.",
    x = "Ano do Outcome", y = "Efeito Marginal Estimado", color = "Método de Estimação:"
  ) +
  tema_artigo +
  theme(strip.text = element_text(face = "bold", size = 11))

ggsave("03-resultados/figuras/grafico_artigo_fig3_comparativo_setorial.png", p_comp_setorial, width = 13, height = 5.8, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_fig3_comparativo_setorial.pdf", p_comp_setorial, width = 13, height = 5.8)

# 6. Comparativo Social e Urbano Direto (IDHM e Urbanização ao longo do tempo por método)
p_comp_social <- ggplot(df_multi |> filter(painel == "Panel B"),
                        aes(x = as.factor(ano_outcome), y = coeficiente, color = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.7) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.7) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.4, stroke = 1.2) +
  facet_wrap(~categoria, scales = "free_y", ncol = 3) +
  scale_color_manual(values = cores_metodos) +
  labs(
    title = "Evolução do IDHM e Urbanização (1991–2010) por Método de Estimação",
    subtitle = "Tratamento acumulado até 1950. Buffer IV captura ganhos estruturais de longo prazo que o OLS dilui.",
    x = "Ano Censitário", y = "Efeito Marginal Estimado", color = "Método de Estimação:"
  ) +
  tema_artigo +
  theme(strip.text = element_text(face = "bold", size = 11))

ggsave("03-resultados/figuras/grafico_artigo_fig3_comparativo_social.png", p_comp_social, width = 13, height = 5.8, dpi = 300, bg = "white")
ggsave("03-resultados/figuras/grafico_artigo_fig3_comparativo_social.pdf", p_comp_social, width = 13, height = 5.8)

# ==============================================================================
# PARTE 4: TABELAS COMPARATIVAS (LATEX E MARKDOWN)
# ==============================================================================
cat("4. Compilando tabelas comparativas...\n")

# Tabela 1: Primeiro Estágio para os Anos Históricos Chave do Artigo
anos_chave_artigo <- c(1858, 1884, 1900, 1911, 1922, 1936, 1950, 1969)
df_fs_tabela <- df_fs |>
  filter(ano %in% anos_chave_artigo) |>
  mutate(
    sig = case_when(p_valor < 0.01 ~ "***", p_valor < 0.05 ~ "**", p_valor < 0.1 ~ "*", TRUE ~ ""),
    coef_str = sprintf("%.4f%s (%.4f)", coeficiente, sig, erro_padrao),
    f_str = sprintf("%.1f", f_stat)
  )

# Montar Markdown do Primeiro Estágio
md_fs <- c(
  "# Tabela: Primeiro Estágio Comparativo ao Longo dos Cortes da Rede Ferroviária",
  "",
  "Comparação entre o instrumento de Densidade de Buffer (LCP) e o instrumento de Distância Contínua (com e sem Efeitos Fixos de Estado).",
  "",
  "| Ano da Rede | 2SLS Buffer (FE Estado) | F-Stat Buffer | Buffer (Sem FE) | 2SLS Distância (FE Estado) | F-Stat Distância | Distância (Sem FE) |",
  "| :---: | :---: | :---: | :---: | :---: | :---: | :---: |"
)

for (a in anos_chave_artigo) {
  row_b_fe <- df_fs_tabela |> filter(ano == a, metodo == "2SLS Buffer (FE Estado)")
  row_b_nofe <- df_fs_tabela |> filter(ano == a, metodo == "Buffer (Sem FE)")
  row_d_fe <- df_fs_tabela |> filter(ano == a, metodo == "2SLS Distância (FE Estado)")
  row_d_nofe <- df_fs_tabela |> filter(ano == a, metodo == "Distância (Sem FE)")
  
  c_b_fe <- if(nrow(row_b_fe)>0) row_b_fe$coef_str[1] else "-"
  f_b_fe <- if(nrow(row_b_fe)>0) row_b_fe$f_str[1] else "-"
  c_b_nofe <- if(nrow(row_b_nofe)>0) row_b_nofe$coef_str[1] else "-"
  c_d_fe <- if(nrow(row_d_fe)>0) row_d_fe$coef_str[1] else "-"
  f_d_fe <- if(nrow(row_d_fe)>0) row_d_fe$f_str[1] else "-"
  c_d_nofe <- if(nrow(row_d_nofe)>0) row_d_nofe$coef_str[1] else "-"
  
  md_fs <- c(md_fs, sprintf("| **%d** | %s | %s | %s | %s | %s | %s |", a, c_b_fe, f_b_fe, c_b_nofe, c_d_fe, f_d_fe, c_d_nofe))
}

md_fs <- c(md_fs, "", "*Notas: Erros-padrão robustos entre parênteses. * p<0.10, ** p<0.05, *** p<0.01. Todos os modelos incluem controles geográficos e climáticos exógenos.*")
write_lines(md_fs, "03-resultados/tabelas/tabela_exercicio_primeiro_estagio.md")

# LaTeX do Primeiro Estágio
tex_fs <- c(
  "\\begin{table}[!htbp]",
  "\\centering",
  "\\small",
  "\\caption{Primeiro Estágio Comparativo ao Longo dos Cortes Históricos da Rede}",
  "\\label{tab:exercicio_primeiro_estagio}",
  "\\begin{tabular}{lcccccc}",
  "\\toprule",
  "\\textbf{Ano da Rede} & \\textbf{Buffer (FE)} & \\textbf{F-Stat} & \\textbf{Buffer (Sem FE)} & \\textbf{Distância (FE)} & \\textbf{F-Stat} & \\textbf{Distância (Sem FE)} \\\\",
  "\\midrule"
)
for (a in anos_chave_artigo) {
  row_b_fe <- df_fs_tabela |> filter(ano == a, metodo == "2SLS Buffer (FE Estado)")
  row_b_nofe <- df_fs_tabela |> filter(ano == a, metodo == "Buffer (Sem FE)")
  row_d_fe <- df_fs_tabela |> filter(ano == a, metodo == "2SLS Distância (FE Estado)")
  row_d_nofe <- df_fs_tabela |> filter(ano == a, metodo == "Distância (Sem FE)")
  
  c_b_fe <- if(nrow(row_b_fe)>0) row_b_fe$coef_str[1] else "-"
  f_b_fe <- if(nrow(row_b_fe)>0) row_b_fe$f_str[1] else "-"
  c_b_nofe <- if(nrow(row_b_nofe)>0) row_b_nofe$coef_str[1] else "-"
  c_d_fe <- if(nrow(row_d_fe)>0) row_d_fe$coef_str[1] else "-"
  f_d_fe <- if(nrow(row_d_fe)>0) row_d_fe$f_str[1] else "-"
  c_d_nofe <- if(nrow(row_d_nofe)>0) row_d_nofe$coef_str[1] else "-"
  
  tex_fs <- c(tex_fs, sprintf("%d & %s & %s & %s & %s & %s & %s \\\\", a, c_b_fe, f_b_fe, c_b_nofe, c_d_fe, f_d_fe, c_d_nofe))
}
tex_fs <- c(
  tex_fs,
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{minipage}{\\textwidth}",
  "\\vspace{1ex}",
  "\\footnotesize \\textit{Notas:} Erros-padrão robustos entre parênteses. $^{*}p<0.10$, $^{**}p<0.05$, $^{***}p<0.01$. Controles exógenos completos incluídos.",
  "\\end{minipage}",
  "\\end{table}"
)
write_lines(tex_fs, "03-resultados/tabelas/tabela_exercicio_primeiro_estagio.tex")

# Tabela 2: Persistência Temporal do PIB e População (Tratamento 1950)
df_pers_tabela <- df_pers |>
  filter(ano_tratamento == 1950) |>
  mutate(
    sig = case_when(p_valor < 0.01 ~ "***", p_valor < 0.05 ~ "**", p_valor < 0.1 ~ "*", TRUE ~ ""),
    coef_str = sprintf("%.4f%s (%.4f)", coeficiente, sig, erro_padrao)
  )

anos_pib <- c(1970, 1980, 1996, 2000, 2010, 2021)
anos_pop <- c(1970, 1980, 2000, 2010, 2022)

md_pers <- c(
  "# Tabela: Persistência Temporal por Método de Estimação (Tratamento 1950)",
  "",
  "Comparação direta de 1970 até 2021/2022 entre os 4 métodos para Log PIB e Log População.",
  "",
  "| Variável | Ano | 2SLS Buffer IV | OLS (FE Estado) | OLS (Sem FE) | 2SLS Distância IV |",
  "| :--- | :---: | :---: | :---: | :---: | :---: |"
)

for (a in anos_pib) {
  r_buf <- df_pers_tabela |> filter(tipo_outcome == "GDP", ano_outcome == a, metodo == "2SLS Buffer IV")
  r_fe <- df_pers_tabela |> filter(tipo_outcome == "GDP", ano_outcome == a, metodo == "OLS (FE Estado)")
  r_nofe <- df_pers_tabela |> filter(tipo_outcome == "GDP", ano_outcome == a, metodo == "OLS (Sem FE)")
  r_dist <- df_pers_tabela |> filter(tipo_outcome == "GDP", ano_outcome == a, metodo == "2SLS Distância IV")
  
  md_pers <- c(md_pers, sprintf("| **Log PIB** | %d | %s | %s | %s | %s |",
                                a,
                                if(nrow(r_buf)>0) r_buf$coef_str[1] else "-",
                                if(nrow(r_fe)>0) r_fe$coef_str[1] else "-",
                                if(nrow(r_nofe)>0) r_nofe$coef_str[1] else "-",
                                if(nrow(r_dist)>0) r_dist$coef_str[1] else "-"))
}

for (a in anos_pop) {
  r_buf <- df_pers_tabela |> filter(tipo_outcome == "Population", ano_outcome == a, metodo == "2SLS Buffer IV")
  r_fe <- df_pers_tabela |> filter(tipo_outcome == "Population", ano_outcome == a, metodo == "OLS (FE Estado)")
  r_nofe <- df_pers_tabela |> filter(tipo_outcome == "Population", ano_outcome == a, metodo == "OLS (Sem FE)")
  r_dist <- df_pers_tabela |> filter(tipo_outcome == "Population", ano_outcome == a, metodo == "2SLS Distância IV")
  
  md_pers <- c(md_pers, sprintf("| **Log População** | %d | %s | %s | %s | %s |",
                                a,
                                if(nrow(r_buf)>0) r_buf$coef_str[1] else "-",
                                if(nrow(r_fe)>0) r_fe$coef_str[1] else "-",
                                if(nrow(r_nofe)>0) r_nofe$coef_str[1] else "-",
                                if(nrow(r_dist)>0) r_dist$coef_str[1] else "-"))
}

md_pers <- c(md_pers, "", "*Notas: Erros-padrão robustos entre parênteses. * p<0.10, ** p<0.05, *** p<0.01.*")
write_lines(md_pers, "03-resultados/tabelas/tabela_exercicio_persistencia_comparativo.md")

# LaTeX de Persistência
tex_pers <- c(
  "\\begin{table}[!htbp]",
  "\\centering",
  "\\small",
  "\\caption{Persistência Temporal de Longo Prazo por Método de Estimação (Rede de 1950)}",
  "\\label{tab:exercicio_persistencia}",
  "\\begin{tabular}{lccccc}",
  "\\toprule",
  "\\textbf{Variável} & \\textbf{Ano} & \\textbf{2SLS Buffer IV} & \\textbf{OLS (FE Estado)} & \\textbf{OLS (Sem FE)} & \\textbf{2SLS Distância IV} \\\\",
  "\\midrule",
  "\\multicolumn{6}{l}{\\textit{Painel A: Produto Interno Bruto Municipal (log)}} \\\\"
)
for (a in anos_pib) {
  r_buf <- df_pers_tabela |> filter(tipo_outcome == "GDP", ano_outcome == a, metodo == "2SLS Buffer IV")
  r_fe <- df_pers_tabela |> filter(tipo_outcome == "GDP", ano_outcome == a, metodo == "OLS (FE Estado)")
  r_nofe <- df_pers_tabela |> filter(tipo_outcome == "GDP", ano_outcome == a, metodo == "OLS (Sem FE)")
  r_dist <- df_pers_tabela |> filter(tipo_outcome == "GDP", ano_outcome == a, metodo == "2SLS Distância IV")
  tex_pers <- c(tex_pers, sprintf("Log PIB & %d & %s & %s & %s & %s \\\\", a,
                                  if(nrow(r_buf)>0) r_buf$coef_str[1] else "-",
                                  if(nrow(r_fe)>0) r_fe$coef_str[1] else "-",
                                  if(nrow(r_nofe)>0) r_nofe$coef_str[1] else "-",
                                  if(nrow(r_dist)>0) r_dist$coef_str[1] else "-"))
}
tex_pers <- c(
  tex_pers,
  "\\midrule",
  "\\multicolumn{6}{l}{\\textit{Painel B: População Total (log)}} \\\\"
)
for (a in anos_pop) {
  r_buf <- df_pers_tabela |> filter(tipo_outcome == "Population", ano_outcome == a, metodo == "2SLS Buffer IV")
  r_fe <- df_pers_tabela |> filter(tipo_outcome == "Population", ano_outcome == a, metodo == "OLS (FE Estado)")
  r_nofe <- df_pers_tabela |> filter(tipo_outcome == "Population", ano_outcome == a, metodo == "OLS (Sem FE)")
  r_dist <- df_pers_tabela |> filter(tipo_outcome == "Population", ano_outcome == a, metodo == "2SLS Distância IV")
  tex_pers <- c(tex_pers, sprintf("Log População & %d & %s & %s & %s & %s \\\\", a,
                                  if(nrow(r_buf)>0) r_buf$coef_str[1] else "-",
                                  if(nrow(r_fe)>0) r_fe$coef_str[1] else "-",
                                  if(nrow(r_nofe)>0) r_nofe$coef_str[1] else "-",
                                  if(nrow(r_dist)>0) r_dist$coef_str[1] else "-"))
}
tex_pers <- c(
  tex_pers,
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{minipage}{\\textwidth}",
  "\\vspace{1ex}",
  "\\footnotesize \\textit{Notas:} Erros-padrão robustos à heterocedasticidade entre parênteses. $^{*}p<0.10$, $^{**}p<0.05$, $^{***}p<0.01$. Controles pré-determinados e amostra sem pontas em 1950 ($N \\approx 1.232$).",
  "\\end{minipage}",
  "\\end{table}"
)
write_lines(tex_pers, "03-resultados/tabelas/tabela_exercicio_persistencia_comparativo.tex")

# Tabela 3: Efeitos Multidimensionais (PIBs Setoriais 2010, IDHM 2010, Urbanização 2022)
df_multi_tabela <- df_multi |>
  mutate(
    sig = case_when(p_valor < 0.01 ~ "***", p_valor < 0.05 ~ "**", p_valor < 0.1 ~ "*", TRUE ~ ""),
    coef_str = sprintf("%.4f%s (%.4f)", coeficiente, sig, erro_padrao)
  )

md_multi <- c(
  "# Tabela: Efeitos Multidimensionais por Método de Estimação (Tratamento 1950)",
  "",
  "Comparação entre os 4 métodos nos anos recentes (2010/2020/2022) para a estrutura produtiva e desenvolvimento social.",
  "",
  "| Indicador Multidimensional | Ano | 2SLS Buffer IV | OLS (FE Estado) | OLS (Sem FE) | 2SLS Distância IV |",
  "| :--- | :---: | :---: | :---: | :---: | :---: |"
)

indicadores_multi <- list(
  list(cat = "Agriculture", ano = 2010, nome = "Log PIB Agropecuário"),
  list(cat = "Industry", ano = 2010, nome = "Log PIB Industrial"),
  list(cat = "Services", ano = 2010, nome = "Log PIB Serviços"),
  list(cat = "Agriculture", ano = 2020, nome = "Log PIB Agropecuário"),
  list(cat = "Industry", ano = 2020, nome = "Log PIB Industrial"),
  list(cat = "Services", ano = 2020, nome = "Log PIB Serviços"),
  list(cat = "General HDI", ano = 2010, nome = "IDHM Geral"),
  list(cat = "Income HDI", ano = 2010, nome = "IDHM Renda"),
  list(cat = "Urbanization Rate", ano = 2010, nome = "Taxa de Urbanização")
)

for (ind in indicadores_multi) {
  r_buf <- df_multi_tabela |> filter(categoria == ind$cat, ano_outcome == ind$ano, metodo == "2SLS Buffer IV")
  r_fe <- df_multi_tabela |> filter(categoria == ind$cat, ano_outcome == ind$ano, metodo == "OLS (FE Estado)")
  r_nofe <- df_multi_tabela |> filter(categoria == ind$cat, ano_outcome == ind$ano, metodo == "OLS (Sem FE)")
  r_dist <- df_multi_tabela |> filter(categoria == ind$cat, ano_outcome == ind$ano, metodo == "2SLS Distância IV")
  
  md_multi <- c(md_multi, sprintf("| **%s** | %d | %s | %s | %s | %s |",
                                  ind$nome, ind$ano,
                                  if(nrow(r_buf)>0) r_buf$coef_str[1] else "-",
                                  if(nrow(r_fe)>0) r_fe$coef_str[1] else "-",
                                  if(nrow(r_nofe)>0) r_nofe$coef_str[1] else "-",
                                  if(nrow(r_dist)>0) r_dist$coef_str[1] else "-"))
}

md_multi <- c(md_multi, "", "*Notas: Erros-padrão robustos entre parênteses. * p<0.10, ** p<0.05, *** p<0.01.*")
write_lines(md_multi, "03-resultados/tabelas/tabela_exercicio_multidimensional_comparativo.md")

cat("✅ PROCESSAMENTO VISUAL E TABELAS FINALIZADOS COM SUCESSO!\n")
