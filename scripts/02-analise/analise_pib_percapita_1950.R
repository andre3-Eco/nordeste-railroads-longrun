# ==============================================================================
# IMPACTO DE 1950 SOBRE O PIB PER CAPITA AO LONGO DO TEMPO
# ==============================================================================

library(tidyverse)
library(fixest)
library(ggplot2)

# Setting working directory manually is removed because we run from the project root.

# ------------------------------------------------------------------------------
# 1. CARREGAMENTO DA BASE UNIFICADA
# ------------------------------------------------------------------------------

base <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
base <- base |> filter(state_abbr %in% ne_states)

painel_pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)
codes_pontas_1950 <- painel_pontas |> filter(ano_corte == 1950) |> pull(code_amc) |> unique()

# ------------------------------------------------------------------------------
# 2. CARREGAR E UNIR OUTCOMES INTERPOLADOS
# ------------------------------------------------------------------------------

outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")

outcomes_selecionados <- outcomes_interp |>
  select(
    code_amc,
    pib_1939, pib_1949, pib_1959, pib_1970, pib_1980, pib_1996, pib_2000, pib_2010,
    pop_total_1940, pop_total_1950, pop_total_1960, pop_total_1970, pop_total_1980, 
    pop_total_1996, pop_total_2000, pop_total_2010, pop_total_2022,
    pibag_2021, pibg_2021, pibi_2021, pibse_2021, imppib_2021
  ) |>
  mutate(
    pib_2021 = pibag_2021 + pibg_2021 + pibi_2021 + pibse_2021 + imppib_2021,
    pib_pc_1940 = pib_1939 / pop_total_1940,
    pib_pc_1950 = pib_1949 / pop_total_1950,
    pib_pc_1960 = pib_1959 / pop_total_1960,
    pib_pc_1970 = pib_1970 / pop_total_1970,
    pib_pc_1980 = pib_1980 / pop_total_1980,
    pib_pc_1996 = pib_1996 / pop_total_1996,
    pib_pc_2000 = pib_2000 / pop_total_2000,
    pib_pc_2010 = pib_2010 / pop_total_2010,
    pib_pc_2021 = pib_2021 / pop_total_2022
  )

colunas_sobrepostas <- setdiff(intersect(names(base), names(outcomes_selecionados)), "code_amc")
base <- base |> 
  select(-all_of(colunas_sobrepostas)) |> 
  left_join(outcomes_selecionados, by = "code_amc")

# ------------------------------------------------------------------------------
# 3. FILTRAGEM E DEFINIÇÃO DO MODELO
# ------------------------------------------------------------------------------

fixed_controls <- paste(
  "bio_1", "bio_12", "bio_15",
  "dist_rio_km", "densidade_hidro_km_km2",
  "pct_solo_latossolos", "pct_solo_neossolos",
  sep = " + "
)

endo_var <- "densidade_buffer_real_1950"
inst_var <- "densidade_buffer_sintetica_1950"

df <- base |>
  filter(!(code_amc %in% codes_pontas_1950)) |>
  filter(is.finite(.data[[endo_var]]), is.finite(.data[[inst_var]]), !is.na(state_abbr))

# ------------------------------------------------------------------------------
# 4. LOOP DE REGRESSÃO
# ------------------------------------------------------------------------------

anos_pc <- c(1940, 1950, 1960, 1970, 1980, 1996, 2000, 2010, 2021)
resultados <- list()

for (ano in anos_pc) {
  outcome_col <- paste0("pib_pc_", ano)
  outcome_var <- paste0("log(", outcome_col, ")")
  
  vals <- df[[outcome_col]]
  if (sum(!is.na(vals) & vals > 0, na.rm = TRUE) < 10) next
  
  form_str <- sprintf("%s ~ %s | state_abbr | %s ~ %s", outcome_var, fixed_controls, endo_var, inst_var)
  
  mod <- feols(as.formula(form_str), data = df, se = "hetero")
  ct <- summary(mod)$coeftable
  
  nome_coef <- paste0("fit_", endo_var)
  if (!(nome_coef %in% rownames(ct))) nome_coef <- endo_var
  
  resultados[[as.character(ano)]] <- tibble(
    ano_outcome = ano,
    outcome_var = outcome_var,
    coeficiente = ct[nome_coef, 1],
    erro_padrao = ct[nome_coef, 2],
    t_estatistica = ct[nome_coef, 3],
    p_valor = ct[nome_coef, 4],
    modelo_especificacao = "Baseline"
  )
}

resultados_df <- bind_rows(resultados) |>
  mutate(
    significancia = case_when(
      p_valor < 0.01 ~ "***",
      p_valor < 0.05 ~ "**",
      p_valor < 0.10 ~ "*",
      TRUE           ~ ""
    ),
    coeficiente_sig = sprintf("%+.4f%s", coeficiente, significancia),
    ci_lower = coeficiente - 1.96 * erro_padrao,
    ci_upper = coeficiente + 1.96 * erro_padrao
  )

dir.create("03-resultados/csv", showWarnings = FALSE, recursive = TRUE)
write_csv(resultados_df, "03-resultados/csv/impacto_pib_pc_1950.csv")
cat("Resultados de regressão salvos.\n")

# ------------------------------------------------------------------------------
# 5. GERAR GRÁFICO
# ------------------------------------------------------------------------------

tema_customizado <- function() {
  theme_minimal() +
    theme(
      panel.grid.major = element_line(linetype = "dashed", color = "gray90"),
      panel.grid.minor = element_line(linetype = "dashed", color = "gray95"),
      axis.line = element_line(color = "black", linewidth = 0.6),
      axis.ticks = element_line(color = "black", linewidth = 0.6),
      axis.text = element_text(color = "black", size = 10),
      axis.title = element_text(color = "black", size = 11),
      plot.title = element_text(size = 13, hjust = 0),
      legend.position = "right"
    )
}

pd <- position_dodge(width = 2.5)

p <- ggplot(resultados_df, aes(x = ano_outcome, y = coeficiente, color = modelo_especificacao)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_brewer(palette = "Set2") +
  scale_x_continuous(breaks = c(seq(1940, 2010, by = 10), 2021)) +
  labs(
    title = "Impacto da Densidade Ferroviária (1950) sobre log(PIB per capita)",
    x = "Ano",
    y = "Coeficiente"
  ) +
  tema_customizado()

dir.create("03-resultados/plots/impacto_pib_pc", showWarnings = FALSE, recursive = TRUE)
ggsave(
  filename = "03-resultados/plots/impacto_pib_pc/impacto_pib_pc_1950_grafico.png",
  plot = p,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)
cat("Gráfico salvo.\n")
