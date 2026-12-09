# ==============================================================================
# VISUALIZAÇÃO DE RESULTADOS 
# ==============================================================================

library(tidyverse)
library(patchwork)

# 1. Configuração de Diretório e Carregamento
if (!exists("data.wd")) {
  data.wd <- if (dir.exists("01-dados")) getwd() else normalizePath(file.path(getwd(), "..", ".."))
}
setwd(data.wd)

dir.create("03-resultados/plots", showWarnings = FALSE, recursive = TRUE)

df_resultados <- read_csv("03-resultados/csv/second_stage_persistencia_longo_prazo.csv", show_col_types = FALSE)

# 2. Manipulação de Dados 
df_plot <- df_resultados |>
  filter(ano_tratamento != 1880) |> 
  mutate(
    ano_outcome = as.numeric(str_extract(outcome_var, "\\d{4}")),
    tipo_outcome = case_when(
      str_detect(outcome_var, "pib") ~ "GDP",
      str_detect(outcome_var, "pop") ~ "Population",
      TRUE ~ "Others"
    ),
    ci_lower = coeficiente - (1.96 * erro_padrao),
    ci_upper = coeficiente + (1.96 * erro_padrao),
    Treatment = as.factor(ano_tratamento) 
  ) |>
  filter(!ano_outcome %in% c(1990, 1991, 2023)) |>
  filter(!(str_detect(outcome_var, "pib") & ano_outcome == 2022)) |>
  filter(!(str_detect(outcome_var, "pop") & ano_outcome == 2021)) |>
  filter(!is.na(ano_outcome))

# Separar os dados
df_gdp <- df_plot |> filter(tipo_outcome == "GDP")
df_pop <- df_plot |> filter(tipo_outcome == "Population")

# 3. Definição de Cores 
cores <- c("1911" = "#5c4163", 
           "1936" = "#80c47d", 
           "1950" = "#d4a373") 

# 4. Tema Customizado
tema_customizado <- theme_minimal() +
  theme(
    panel.grid.major = element_line(linetype = "dashed", color = "gray90"),
    panel.grid.minor = element_line(linetype = "dashed", color = "gray95"),
    axis.line = element_line(color = "black", linewidth = 0.6),
    axis.ticks = element_line(color = "black", linewidth = 0.6),
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(color = "black", size = 11),
    plot.title = element_text(size = 13, hjust = 0),
    # LÓGICA ALTERADA: A posição da legenda agora não é mais fixa aqui internamente
    legend.title = element_text(face = "bold"),
    legend.background = element_blank(),
    legend.key = element_blank()
  )

pd <- position_dodge(width = 0.6) 

# 5. Construir o Gráfico A (GDP)
plot_gdp <- ggplot(df_gdp, aes(x = as.factor(ano_outcome), y = coeficiente, color = Treatment)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = cores) +
  scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
  labs(title = "A. Local GDP (log)", x = "Year", y = "Marginal Effect") +
  tema_customizado
# LÓGICA ALTERADA: Removido o 'legend.position = "none"' daqui

# 6. Construir o Gráfico B (Population)
plot_pop <- ggplot(df_pop, aes(x = as.factor(ano_outcome), y = coeficiente, color = Treatment)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = cores) +
  scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
  labs(title = "B. Population (log)", x = "Year", y = "") +
  tema_customizado
# LÓGICA ALTERADA: Removido o posicionamento interno c(0.85, 0.20) daqui

# 7. Combinar os gráficos lado a lado e coletar a legenda
# LÓGICA ALTERADA: guides = "collect" pega a legenda dos dois e unifica.
# O theme() global aplica a posição inferior e ajusta o layout para horizontal.
grafico_final <- (plot_gdp + plot_pop) + 
  plot_layout(guides = "collect") & 
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box.margin = margin(t = 10) # Dá um pequeno espaço entre o gráfico e a legenda
  )

# Exibir o resultado
print(grafico_final)

# 8. Exportar
ggsave(
  filename = "03-resultados/plots/long_run_persistence_effects.png",
  plot = grafico_final,
  width = 12, 
  height = 5.5, 
  dpi = 300,
  bg = "white"
)

cat("Gráfico exportado: 03-resultados/plots/long_run_persistence_effects.png\n")