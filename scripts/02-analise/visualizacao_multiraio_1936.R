# ==============================================================================
# VISUALIZAÇÃO: Efeitos por Diferentes Raios de Buffer (Tratamento 1936)
# ==============================================================================

library(tidyverse)
library(patchwork)

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

dir.create("03-resultados/plots", showWarnings = FALSE, recursive = TRUE)

# 1. Carregar Dados de Múltiplos Raios
df_multiraio <- read_csv("03-resultados/csv/second_stage_multiraio.csv", show_col_types = FALSE)

# 2. Filtrar para 1936 e outcomes de interesse (PIB e População no longo prazo)
df_1936 <- df_multiraio %>%
  filter(ano_tratamento == 1936) %>%
  mutate(
    # Extrair o raio da variável endógena (ex: densidade_buffer_real_15km_1936)
    raio_km = as.numeric(str_extract(variavel_endogena, "\\d+(?=km)")),
    ci_lower = coeficiente - 1.96 * erro_padrao,
    ci_upper = coeficiente + 1.96 * erro_padrao
  ) %>%
  filter(
    outcome_coluna %in% c("pib_1970", "pib_2010", "pop_total_1970", "pop_total_2010")
  ) %>%
  mutate(
    outcome_label = case_when(
      outcome_coluna == "pib_1970" ~ "Local GDP (1970)",
      outcome_coluna == "pib_2010" ~ "Local GDP (2010)",
      outcome_coluna == "pop_total_1970" ~ "Population (1970)",
      outcome_coluna == "pop_total_2010" ~ "Population (2010)"
    ),
    outcome_label = factor(outcome_label, levels = c("Local GDP (1970)", "Local GDP (2010)", "Population (1970)", "Population (2010)"))
  )

# 3. Gerar o Gráfico
p <- ggplot(df_1936, aes(x = raio_km, y = coeficiente)) +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.8, color = "#d4a373", linewidth = 0.8) +
  geom_point(shape = 21, fill = "white", size = 2.5, stroke = 1.2, color = "#d4a373") +
  facet_wrap(~ outcome_label, scales = "free_y") +
  scale_x_continuous(breaks = seq(5, 50, by = 5)) +
  labs(
    title = "Robustness to Different Buffer Radii (1936 Network)",
    x = "Buffer Radius (km)",
    y = "Marginal Effect"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major = element_line(linetype = "dashed", color = "gray90"),
    panel.grid.minor = element_blank(),
    axis.line = element_line(color = "black"),
    strip.text = element_text(face = "bold", size = 11)
  )

# 4. Salvar
ggsave("03-resultados/plots/robustez_multiraio_1936.png", p, width = 10, height = 7, dpi = 300, bg = "white")
cat("Gráfico salvo em 03-resultados/plots/robustez_multiraio_1936.png\n")
