# ==============================================================================
# VISUALIZAÇÃO: EVOLUÇÃO TEMPORAL - REDE REAL 1936 VS PLACEBOS 1937
# ==============================================================================

library(tidyverse)
library(patchwork)

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

dir.create("03-resultados/plots", showWarnings = FALSE, recursive = TRUE)

# 1. Carregar Rede Real (1936)
real <- read_csv("03-resultados/csv/second_stage_multiraio.csv", show_col_types = FALSE) %>%
  filter(ano_tratamento == 1936, str_detect(variavel_endogena, "real_5km")) %>%
  mutate(Rede = "Real Railway (1936)")

# 2. Carregar LCP Placebo (1937)
lcp <- read_csv("03-resultados/csv/second_stage_fake_lcp_multiraio.csv", show_col_types = FALSE) %>%
  filter(ano_tratamento == 1937, str_detect(variavel_endogena, "real_5km")) %>%
  mutate(Rede = "LCP Random (1937)")

# 3. Carregar Deslocada Placebo (1937)
deslocada <- read_csv("03-resultados/csv/second_stage_fake_multiraio.csv", show_col_types = FALSE) %>%
  filter(ano_tratamento == 1937, str_detect(variavel_endogena, "real_5km")) %>%
  mutate(Rede = "Rigid Displaced (1937)")

# 4. Combinar e Filtrar apenas PIB e População Total
df_plot <- bind_rows(real, lcp, deslocada) %>%
  mutate(
    ano_outcome = as.numeric(str_extract(outcome_coluna, "\\d{4}")),
    tipo_outcome = case_when(
      str_detect(outcome_coluna, "^pib_") ~ "Local GDP",
      str_detect(outcome_coluna, "^pop_total_") ~ "Population",
      TRUE ~ "Drop"
    ),
    ci_lower = coeficiente - 1.96 * erro_padrao,
    ci_upper = coeficiente + 1.96 * erro_padrao
  ) %>%
  filter(tipo_outcome != "Drop", !is.na(ano_outcome)) %>%
  filter(ano_outcome >= 1970) %>%  # Exibir resultados de longo prazo apenas (>= 1970)
  filter(ano_outcome %in% c(1970, 1980, 1991, 1996, 2000, 2010, 2021, 2022)) %>%
  mutate(
    Rede = factor(Rede, levels = c("Real Railway (1936)", "LCP Random (1937)", "Rigid Displaced (1937)")),
    tipo_outcome = factor(tipo_outcome, levels = c("Local GDP", "Population"))
  )

# Cores
cores <- c(
  "Real Railway (1936)" = "#457b9d",      # Azul
  "LCP Random (1937)" = "#e63946",        # Vermelho
  "Rigid Displaced (1937)" = "#fca311"    # Laranja
)

# Tema
tema_customizado <- theme_minimal(base_family = "sans") +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10, color = "black"),
    legend.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.major = element_line(color = "gray90", linetype = "dashed"),
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold", size = 12)
  )

pd <- position_dodge(width = 0.6)

# 5. Criar Painéis Separados
df_gdp <- df_plot %>% filter(tipo_outcome == "Local GDP")
df_pop <- df_plot %>% filter(tipo_outcome == "Population")

cat(sprintf("Rows in df_plot: %d\n", nrow(df_plot)))
cat(sprintf("Rows in df_gdp: %d\n", nrow(df_gdp)))
cat(sprintf("Rows in df_pop: %d\n", nrow(df_pop)))

if(nrow(df_gdp) > 0) {
  plot_gdp <- ggplot(df_gdp, aes(x = as.factor(ano_outcome), y = coeficiente, color = Rede, group = Rede)) +
  geom_hline(yintercept = 0, color = "gray40", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.9) +
  geom_point(position = pd, size = 2.5, shape = 21, fill = "white", stroke = 1.2) +
  scale_color_manual(values = cores) +
  labs(title = "A. Local GDP (log)", x = "Year", y = "Marginal Effect") +
  tema_customizado + guides(color = "none")
} else {
  plot_gdp <- ggplot() + theme_void() + labs(title="A. Local GDP (No Data)")
}

if(nrow(df_pop) > 0) {
  plot_pop <- ggplot(df_pop, aes(x = as.factor(ano_outcome), y = coeficiente, color = Rede, group = Rede)) +
    geom_hline(yintercept = 0, color = "gray40", linewidth = 0.8) +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.9) +
    geom_point(position = pd, size = 2.5, shape = 21, fill = "white", stroke = 1.2) +
    scale_color_manual(values = cores) +
    labs(title = "B. Population (log)", x = "Year", y = "") +
    tema_customizado
} else {
  plot_pop <- ggplot() + theme_void() + labs(title="B. Population (No Data)")
}

# 6. Combinar e Salvar
grafico_final <- plot_gdp + plot_pop + plot_layout(guides = "collect") & theme(legend.position = "bottom")

ggsave(
  filename = "03-resultados/plots/placebo_espacial_1936.png",
  plot = grafico_final,
  width = 12, height = 6, dpi = 300, bg = "white"
)

cat("Gráfico salvo em 03-resultados/plots/placebo_espacial_1936.png\n")
