# ==============================================================================
# VISUALIZAÇÃO: Efeitos de Spillover — Geral (1950 vs 1936)
# Baseado em visualização_vizi.R — substitui Served/Not Served por Network 1950 / Network 1936
# ==============================================================================

library(tidyverse)
library(patchwork)

if (!exists("data.wd")) {
  data.wd <- if (dir.exists("01-dados")) getwd() else normalizePath(file.path(getwd(), "..", ".."))
}
setwd(data.wd)

dir.create("03-resultados/plots", showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------------------------
# 1. Carregar e preparar dados de 1950 (grupo Geral)
# ------------------------------------------------------------------------------
df_1950 <- read_csv(
  "03-resultados/csv/second_stage_spillover_vizinhos_multidimensional_1950.csv",
  show_col_types = FALSE
) |>
  filter(subamostra == "Geral") |>
  mutate(tratamento = "Network 1950")

# ------------------------------------------------------------------------------
# 2. Carregar e preparar dados de 1936 (grupo Geral)
# ------------------------------------------------------------------------------
df_1936 <- read_csv(
  "03-resultados/csv/second_stage_spillover_1936_geral.csv",
  show_col_types = FALSE
) |>
  filter(subamostra == "Geral") |>
  mutate(tratamento = "Network 1936")

# ------------------------------------------------------------------------------
# 3. Empilhar e manipular
# ------------------------------------------------------------------------------
df_all <- bind_rows(df_1950, df_1936) |>
  mutate(
    ano_outcome = as.numeric(str_extract(outcome_var, "\\d{4}")),

    # Isolar PIB Total e População Total (mesmo critério do script original)
    tipo_outcome = case_when(
      str_detect(outcome_var, "^pib \\(")       ~ "GDP",
      str_detect(outcome_var, "^pop_total \\(") ~ "Population",
      TRUE ~ "Drop"
    ),

    ci_lower = coeficiente - 1.96 * erro_padrao,
    ci_upper = coeficiente + 1.96 * erro_padrao,

    tratamento = factor(tratamento, levels = c("Network 1950", "Network 1936"))
  ) |>
  filter(tipo_outcome != "Drop") |>
  filter(!is.na(ano_outcome)) |>
  filter(ano_outcome %in% c(1970, 1980, 1991, 1996, 2000, 2010, 2021, 2022))

df_gdp <- df_all |> filter(tipo_outcome == "GDP")
df_pop <- df_all |> filter(tipo_outcome == "Population")

# ------------------------------------------------------------------------------
# 4. Cores e Tema
# ------------------------------------------------------------------------------
cores <- c(
  "Network 1950" = "#5c4163",   # roxo
  "Network 1936" = "#d4a373"    # dourado/laranja
)

tema_customizado <- theme_minimal() +
  theme(
    panel.grid.major  = element_line(linetype = "dashed", color = "gray90"),
    panel.grid.minor  = element_line(linetype = "dashed", color = "gray95"),
    axis.line         = element_line(color = "black", linewidth = 0.6),
    axis.ticks        = element_line(color = "black", linewidth = 0.6),
    axis.text         = element_text(color = "black", size = 10),
    axis.title        = element_text(color = "black", size = 11),
    plot.title        = element_text(size = 13, face = "bold", hjust = 0),
    legend.title      = element_text(face = "bold"),
    legend.background = element_blank(),
    legend.key        = element_blank()
  )

pd <- position_dodge(width = 0.6)

# ------------------------------------------------------------------------------
# 5. Painel A — Local GDP (log)
# ------------------------------------------------------------------------------
plot_gdp <- ggplot(df_gdp,
                   aes(x = as.factor(ano_outcome), y = coeficiente, color = tratamento)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = cores, name = "Network:") +
  scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
  labs(title = "A. Local GDP (log)", x = "Year", y = "Marginal Effect") +
  tema_customizado

# ------------------------------------------------------------------------------
# 6. Painel B — Population (log)
# ------------------------------------------------------------------------------
plot_pop <- ggplot(df_pop,
                   aes(x = as.factor(ano_outcome), y = coeficiente, color = tratamento)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = cores, name = "Network:") +
  scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
  labs(title = "B. Population (log)", x = "Year", y = "") +
  tema_customizado

# ------------------------------------------------------------------------------
# 7. Combinar e exportar
# ------------------------------------------------------------------------------
grafico_final <- (plot_gdp + plot_pop) +
  plot_layout(guides = "collect") &
  theme(
    legend.position   = "bottom",
    legend.direction  = "horizontal",
    legend.box.margin = margin(t = 10)
  )

print(grafico_final)

ggsave(
  filename = "03-resultados/plots/spillover_effects_1950_vs_1936.png",
  plot     = grafico_final,
  width    = 12,
  height   = 5.5,
  dpi      = 300,
  bg       = "white"
)

cat("Gráfico exportado: 03-resultados/plots/spillover_effects_1950_vs_1936.png\n")
