# ==============================================================================
# VISUALIZAÇÃO: Efeitos de Longo Prazo — Subamostras (Tratamento 1936)
# Replicação exata do layout de long_run_effects_1950_subsamples.png
# ==============================================================================

library(tidyverse)
library(patchwork)

if (!exists("data.wd")) {
  data.wd <- if (dir.exists("01-dados")) getwd() else normalizePath(file.path(getwd(), "..", ".."))
}
setwd(data.wd)

dir.create("03-resultados/plots", showWarnings = FALSE, recursive = TRUE)

df_resultados <- read_csv(
  "03-resultados/csv/second_stage_longo_prazo_1936_subamostras.csv",
  show_col_types = FALSE
)

# ------------------------------------------------------------------------------
# 2. Manipulação — espelhando exatamente o script de 1950
# ------------------------------------------------------------------------------
df_plot <- df_resultados |>
  filter(grupo %in% c("Semiarido", "Nao_Semiarido")) |>
  mutate(
    ano_outcome  = as.numeric(str_extract(outcome_var, "\\d{4}")),
    tipo_outcome = case_when(
      str_detect(outcome_var, "pib") ~ "GDP",
      str_detect(outcome_var, "pop") ~ "Population",
      TRUE ~ "Others"
    ),
    ci_lower = coeficiente - 1.96 * erro_padrao,
    ci_upper = coeficiente + 1.96 * erro_padrao,
    Sample = case_when(
      grupo == "Semiarido"     ~ "Semi-arid",
      grupo == "Nao_Semiarido" ~ "Non Semi-arid"
    )
  ) |>
  filter(!ano_outcome %in% c(1990, 1991, 2023)) |>
  filter(!(str_detect(outcome_var, "pib") & ano_outcome == 2022)) |>
  filter(!(str_detect(outcome_var, "pop") & ano_outcome == 2021)) |>
  filter(!is.na(ano_outcome))

df_plot <- df_plot |>
  mutate(Sample = factor(Sample, levels = c("Semi-arid", "Non Semi-arid")))

df_gdp <- df_plot |> filter(tipo_outcome == "GDP")
df_pop <- df_plot |> filter(tipo_outcome == "Population")

# ------------------------------------------------------------------------------
# 3. Cores e Tema (idênticos ao gráfico de 1950)
# ------------------------------------------------------------------------------
cores <- c(
  "Semi-arid"     = "#5c4163",  # roxo escuro
  "Non Semi-arid" = "#80c47d"   # verde claro
)

tema_customizado <- theme_minimal() +
  theme(
    panel.grid.major = element_line(linetype = "dashed", color = "gray90"),
    panel.grid.minor = element_line(linetype = "dashed", color = "gray95"),
    axis.line        = element_line(color = "black", linewidth = 0.6),
    axis.ticks       = element_line(color = "black", linewidth = 0.6),
    axis.text        = element_text(color = "black", size = 10),
    axis.title       = element_text(color = "black", size = 11),
    plot.title       = element_text(size = 13, face = "bold", hjust = 0),
    legend.title     = element_text(face = "bold"),
    legend.background = element_blank(),
    legend.key        = element_blank()
  )

pd <- position_dodge(width = 0.6)

# ------------------------------------------------------------------------------
# 4. Painel A — Local GDP (log)
# ------------------------------------------------------------------------------
plot_gdp <- ggplot(df_gdp,
                   aes(x = as.factor(ano_outcome), y = coeficiente, color = Sample)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = cores) +
  scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
  labs(title = "A. Local GDP (log)", x = "Year", y = "Marginal Effect") +
  tema_customizado

# ------------------------------------------------------------------------------
# 5. Painel B — Population (log)
# ------------------------------------------------------------------------------
plot_pop <- ggplot(df_pop,
                   aes(x = as.factor(ano_outcome), y = coeficiente, color = Sample)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = cores) +
  scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
  labs(title = "B. Population (log)", x = "Year", y = "") +
  tema_customizado

# ------------------------------------------------------------------------------
# 6. Combinar e exportar
# ------------------------------------------------------------------------------
grafico_final <- (plot_gdp + plot_pop) +
  plot_layout(guides = "collect") &
  theme(
    legend.position  = "bottom",
    legend.direction = "horizontal",
    legend.box.margin = margin(t = 10)
  )

print(grafico_final)

ggsave(
  filename = "03-resultados/plots/long_run_effects_1936_subsamples.png",
  plot     = grafico_final,
  width    = 12,
  height   = 5.5,
  dpi      = 300,
  bg       = "white"
)

cat("Gráfico exportado: 03-resultados/plots/long_run_effects_1936_subsamples.png\n")
