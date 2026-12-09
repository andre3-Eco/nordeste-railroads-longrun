# ==============================================================================
# VISUALIZAÇÃO: EVOLUÇÃO TEMPORAL - REDE REAL VS PLACEBOS (PIB SETORIAL)
# ==============================================================================
library(tidyverse)
library(patchwork)

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

# 1. Carregar Rede Real (PIB)
real <- read_csv("03-resultados/csv/second_stage_multidimensional_results_1950.csv", show_col_types = FALSE) %>%
  mutate(Rede = "Real Railway")

# 2. Carregar LCP Placebo (PIB) - filtrando para Tratamento = 1950 e raio 5km
lcp <- read_csv("03-resultados/csv/second_stage_fake_lcp_multiraio.csv", show_col_types = FALSE) %>%
  filter(ano_tratamento == 1950, str_detect(variavel_endogena, "real_5km")) %>%
  mutate(Rede = "LCP Random")

# 3. Carregar Deslocada Placebo (PIB) - filtrando para Tratamento = 1950 e raio 5km
deslocada <- read_csv("03-resultados/csv/second_stage_fake_multiraio.csv", show_col_types = FALSE) %>%
  filter(ano_tratamento == 1950, str_detect(variavel_endogena, "real_5km")) %>%
  mutate(Rede = "Rigid Displaced")

# Combinar e Filtrar apenas PIB Indústria e Agro
df_plot <- bind_rows(real, lcp, deslocada) %>%
  mutate(
    ano_outcome = as.numeric(str_extract(outcome_coluna, "\\d{4}")),
    Sector = case_when(
      str_detect(outcome_coluna, "^pibag") ~ "Agriculture GDP",
      str_detect(outcome_coluna, "^pibi") ~ "Industry GDP",
      TRUE ~ "Drop"
    ),
    ci_lower = coeficiente - 1.96 * erro_padrao,
    ci_upper = coeficiente + 1.96 * erro_padrao
  ) %>%
  filter(Sector != "Drop", !is.na(ano_outcome)) %>%
  filter(ano_outcome %in% c(1970, 1980, 1990, 1996, 2000, 2010, 2020)) %>%
  mutate(Rede = factor(Rede, levels = c("Real Railway", "LCP Random", "Rigid Displaced")))

# Tema
tema_customizado <- theme_minimal(base_family = "sans") +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, color = "gray40", hjust = 0.5, margin = margin(b = 15)),
    axis.title = element_text(size = 11),
    axis.text.x = element_text(size = 10, face = "bold", color = "black"),
    axis.text.y = element_text(size = 10, color = "black"),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 11, face = "bold"),
    panel.grid.major = element_line(linetype = "dashed", color = "gray90"),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "#fcfcfc", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

cores_redes <- c("Real Railway" = "#d95f02", "LCP Random" = "#7570b3", "Rigid Displaced" = "#1b9e77")
pd <- position_dodge(width = 2.5)

# Gráfico Indústria
plot_ind <- ggplot(df_plot %>% filter(Sector == "Industry GDP"), aes(x = ano_outcome, y = coeficiente, color = Rede)) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 1) +
  geom_point(position = pd, shape = 21, fill = "white", size = 3, stroke = 1.2) +
  geom_line(position = pd, linewidth = 0.8, alpha = 0.5) +
  scale_color_manual(values = cores_redes) +
  scale_x_continuous(breaks = c(1970, 1980, 1990, 1996, 2000, 2010, 2020)) +
  labs(title = "Industrial GDP Impact Over Time", subtitle = "Treatment in 1950 (5km radius)", x = "Year (Outcome)", y = "2SLS Estimate") +
  tema_customizado

# Gráfico Agricultura
plot_agr <- ggplot(df_plot %>% filter(Sector == "Agriculture GDP"), aes(x = ano_outcome, y = coeficiente, color = Rede)) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 1) +
  geom_point(position = pd, shape = 21, fill = "white", size = 3, stroke = 1.2) +
  geom_line(position = pd, linewidth = 0.8, alpha = 0.5) +
  scale_color_manual(values = cores_redes) +
  scale_x_continuous(breaks = c(1970, 1980, 1990, 1996, 2000, 2010, 2020)) +
  labs(title = "Agricultural GDP Impact Over Time", subtitle = "Treatment in 1950 (5km radius)", x = "Year (Outcome)", y = "") +
  tema_customizado

grafico_final <- plot_ind + plot_agr + plot_layout(guides = "collect") & theme(legend.position = "bottom")

ggsave(
  filename = "03-resultados/plots/placebo_networks_temporal_gdp.png",
  plot = grafico_final,
  width = 12, height = 5.5, dpi = 300, bg = "white"
)

cat("Gráfico temporal salvo em 03-resultados/plots/placebo_networks_temporal_gdp.png\n")
