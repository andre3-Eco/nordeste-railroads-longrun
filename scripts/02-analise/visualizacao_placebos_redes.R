# ==============================================================================
# VISUALIZAÇÃO DE RESULTADOS: REDE REAL VS REDES PLACEBO (LCP & DESLOCADA)
# ==============================================================================

library(tidyverse)
library(patchwork)

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

dir.create("03-resultados/plots", showWarnings = FALSE, recursive = TRUE)

# 1. Carregar Rede Real
real_raw <- read_csv("03-resultados/csv/second_stage_industria_vs_agro.csv", show_col_types = FALSE)
real <- real_raw %>%
  filter(ano == 2003) %>%
  distinct(outcome_var, .keep_all = TRUE) %>%
  mutate(
    Rede = "Real Railway",
    Sector = ifelse(str_detect(outcome_var, "transf"), "Industrial Employment", "Agricultural Employment"),
    ci_lower = coeficiente - 1.96 * erro_padrao,
    ci_upper = coeficiente + 1.96 * erro_padrao
  ) %>%
  select(Rede, Sector, coeficiente, ci_lower, ci_upper)

# 2. Carregar Placebo Rígido (Deslocada)
deslocada_raw <- read_csv("03-resultados/csv/second_stage_fake_industria_vs_agro.csv", show_col_types = FALSE)
deslocada <- deslocada_raw %>%
  filter(ano_tratamento == 2003, str_detect(variavel_endogena, "real_5km")) %>%
  mutate(
    Rede = "Rigid Displaced",
    Sector = ifelse(str_detect(outcome_coluna, "transf"), "Industrial Employment", "Agricultural Employment"),
    ci_lower = coeficiente - 1.96 * erro_padrao,
    ci_upper = coeficiente + 1.96 * erro_padrao
  ) %>%
  select(Rede, Sector, coeficiente, ci_lower, ci_upper)

# 3. Carregar Placebo LCP
lcp_raw <- read_csv("03-resultados/csv/second_stage_fake_lcp_industria_vs_agro.csv", show_col_types = FALSE)
lcp <- lcp_raw %>%
  filter(ano_tratamento == 2003, str_detect(variavel_endogena, "real_5km")) %>%
  mutate(
    Rede = "LCP Random",
    Sector = ifelse(str_detect(outcome_coluna, "transf"), "Industrial Employment", "Agricultural Employment"),
    ci_lower = coeficiente - 1.96 * erro_padrao,
    ci_upper = coeficiente + 1.96 * erro_padrao
  ) %>%
  select(Rede, Sector, coeficiente, ci_lower, ci_upper)

# Combinar todos
df_plot <- bind_rows(real, deslocada, lcp) %>%
  mutate(Rede = factor(Rede, levels = c("Real Railway", "LCP Random", "Rigid Displaced")))

# 4. Configurar Tema (Copiando o estilo do usuário)
tema_customizado <- theme_minimal(base_family = "sans") +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, color = "gray40", hjust = 0.5, margin = margin(b = 15)),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size = 11, margin = margin(r = 10)),
    axis.text.x = element_text(size = 11, face = "bold", color = "black"),
    axis.text.y = element_text(size = 10, color = "black"),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "#fcfcfc", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    strip.text = element_text(size = 13, face = "bold")
  )

cores_redes <- c("Real Railway" = "#d95f02", "LCP Random" = "#7570b3", "Rigid Displaced" = "#1b9e77")

# Separar por setor
df_ind <- df_plot %>% filter(Sector == "Industrial Employment")
df_agr <- df_plot %>% filter(Sector == "Agricultural Employment")

# Gráfico Industria
plot_ind <- ggplot(df_ind, aes(x = Rede, y = coeficiente, color = Rede)) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.15, linewidth = 1.2) +
  geom_point(shape = 21, fill = "white", size = 4, stroke = 1.5) +
  scale_color_manual(values = cores_redes) +
  labs(
    title = "Impact on Industrial Employment",
    subtitle = "Real vs. Placebo Networks (2010)",
    y = "2SLS Estimate (Percentage Points)"
  ) +
  coord_flip() + # Barras horizontais para facilitar a leitura dos nomes
  tema_customizado

# Gráfico Agricultura
plot_agr <- ggplot(df_agr, aes(x = Rede, y = coeficiente, color = Rede)) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.15, linewidth = 1.2) +
  geom_point(shape = 21, fill = "white", size = 4, stroke = 1.5) +
  scale_color_manual(values = cores_redes) +
  labs(
    title = "Impact on Agricultural Employment",
    subtitle = "Real vs. Placebo Networks (2010)",
    y = "2SLS Estimate (Percentage Points)"
  ) +
  coord_flip() +
  tema_customizado

# Combinar e Salvar
grafico_final <- plot_ind + plot_agr

ggsave(
  filename = "03-resultados/plots/placebo_networks_comparison.png",
  plot = grafico_final,
  width = 11,
  height = 5,
  dpi = 300,
  bg = "white"
)

cat("Gráfico salvo em 03-resultados/plots/placebo_networks_comparison.png\n")
