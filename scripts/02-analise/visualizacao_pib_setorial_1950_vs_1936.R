# ==============================================================================
# VISUALIZAÇÃO: EFEITOS NO PIB SETORIAL — Tratamentos 1950 e 1936
# Gera 3 gráficos separados: Agropecuária, Indústria e Serviços
# Cada gráfico mostra o efeito ao longo do tempo para os dois tratamentos
# ==============================================================================

library(tidyverse)
library(patchwork)

# -------------------------------------------------
# 0. Diretório de Trabalho
# -------------------------------------------------
if (!exists("data.wd")) {
  data.wd <- if (dir.exists("01-dados")) getwd() else normalizePath(file.path(getwd(), "..", ".."))
}
setwd(data.wd)

dir.create("03-resultados/plots", showWarnings = FALSE, recursive = TRUE)

# -------------------------------------------------
# 1. Carregar Dados
# -------------------------------------------------

# Tratamento 1950 (CSV dedicado)
df_1950_raw <- read_csv(
  "03-resultados/csv/second_stage_multidimensional_results_1950.csv",
  show_col_types = FALSE
) |>
  mutate(tratamento = "Network 1950")

# Tratamento 1936 (do CSV geral com múltiplos tratamentos)
df_1936_raw <- read_csv(
  "03-resultados/csv/second_stage_multidimensional_results.csv",
  show_col_types = FALSE
) |>
  filter(ano_tratamento == 1936) |>
  mutate(tratamento = "Network 1936")

# Empilhar os dois datasets
df_all <- bind_rows(df_1950_raw, df_1936_raw)

# -------------------------------------------------
# 2. Filtrar apenas PIB Setorial e calcular ICs
# -------------------------------------------------
df_pib <- df_all |>
  mutate(
    ano_outcome = as.numeric(str_extract(outcome_var, "\\d{4}")),
    setor = case_when(
      str_detect(outcome_var, "^pibag") ~ "Agropecuária",
      str_detect(outcome_var, "^pibi")  ~ "Indústria",
      str_detect(outcome_var, "^pibse") ~ "Serviços",
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(setor)) |>
  mutate(
    coeficiente  = as.numeric(coeficiente),
    erro_padrao  = as.numeric(erro_padrao),
    ci_lower     = coeficiente - 1.96 * erro_padrao,
    ci_upper     = coeficiente + 1.96 * erro_padrao,
    tratamento   = factor(tratamento, levels = c("Network 1950", "Network 1936"))
  ) |>
  filter(!is.na(coeficiente), !is.na(erro_padrao))

# Anos a exibir (a partir de 1959)
anos_exibir <- c(1959, 1970, 1980, 1996, 2000, 2010, 2020)

df_pib_filtrado <- df_pib |>
  filter(ano_outcome %in% anos_exibir)

# -------------------------------------------------
# 3. Cores e Tema
# -------------------------------------------------
cores_tratamento <- c(
  "Network 1950" = "#5c4163",   # purple
  "Network 1936" = "#d4a373"    # gold/orange
)

tema_customizado <- theme_minimal() +
  theme(
    panel.grid.major   = element_line(linetype = "dashed", color = "gray90"),
    panel.grid.minor   = element_line(linetype = "dashed", color = "gray95"),
    axis.line          = element_line(color = "black", linewidth = 0.6),
    axis.ticks         = element_line(color = "black", linewidth = 0.6),
    axis.text.y        = element_text(color = "black", size = 10),
    axis.text.x        = element_text(color = "black", size = 10, angle = 0, hjust = 0.5),
    axis.title         = element_text(color = "black", size = 11),
    plot.title         = element_text(size = 13, hjust = 0, face = "bold"),
    legend.title       = element_text(face = "bold"),
    legend.background  = element_blank(),
    legend.key         = element_blank(),
    legend.position    = "bottom"
  )

pd <- position_dodge(width = 0.6)

# -------------------------------------------------
# 4. Função para gerar cada gráfico
# -------------------------------------------------
gerar_grafico_setor <- function(df_setor, titulo, label_y = "Marginal Effect") {
  ggplot(df_setor, aes(x = as.factor(ano_outcome), y = coeficiente, color = tratamento)) +
    geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                  position = pd, width = 0, linewidth = 0.8) +
    geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
    scale_color_manual(values = cores_tratamento, name = "Network:") +
    scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
    labs(
      title = titulo,
      x     = "Year",
      y     = label_y
    ) +
    tema_customizado
}

# -------------------------------------------------
# 5. Construir os 3 Gráficos
# -------------------------------------------------
df_agro <- df_pib_filtrado |> filter(setor == "Agropecuária")
df_ind  <- df_pib_filtrado |> filter(setor == "Indústria")
df_serv <- df_pib_filtrado |> filter(setor == "Serviços")

plot_agro <- gerar_grafico_setor(df_agro, "A. Agricultural GDP",  "Marginal Effect")
plot_ind  <- gerar_grafico_setor(df_ind,  "B. Industrial GDP",    "Marginal Effect")
plot_serv <- gerar_grafico_setor(df_serv, "C. Services GDP",      "Marginal Effect")

# -------------------------------------------------
# 6. Exportar individualmente
# -------------------------------------------------
ggsave(
  filename = "03-resultados/plots/pib_setorial_agro_1950_vs_1936.png",
  plot     = plot_agro,
  width    = 10, height = 6, dpi = 300, bg = "white"
)
cat("Salvo: pib_setorial_agro_1950_vs_1936.png\n")

ggsave(
  filename = "03-resultados/plots/pib_setorial_industria_1950_vs_1936.png",
  plot     = plot_ind,
  width    = 10, height = 6, dpi = 300, bg = "white"
)
cat("Salvo: pib_setorial_industria_1950_vs_1936.png\n")

ggsave(
  filename = "03-resultados/plots/pib_setorial_servicos_1950_vs_1936.png",
  plot     = plot_serv,
  width    = 10, height = 6, dpi = 300, bg = "white"
)
cat("Salvo: pib_setorial_servicos_1950_vs_1936.png\n")

# -------------------------------------------------
# 7. Combinar em painel 3x1 (opcional)
# -------------------------------------------------
painel_combinado <- plot_agro / plot_ind / plot_serv +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

ggsave(
  filename = "03-resultados/plots/pib_setorial_painel_1950_vs_1936.png",
  plot     = painel_combinado,
  width    = 10, height = 16, dpi = 300, bg = "white"
)
cat("Salvo: pib_setorial_painel_1950_vs_1936.png\n")

cat("\nConcluído!\n")
