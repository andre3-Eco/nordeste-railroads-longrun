# ==============================================================================
# ANÁLISE DE ROBUSTEZ MAUP COMPLETA: AMC 1920 vs AMC 1940 vs AMC 1970
# Projeto: Ferrovias Nordeste
# Objetivo: Comparação sistemática em 3 níveis de agregação histórica:
#           - AMC 1920 (N = 394)
#           - AMC 1940 (N = 550)
#           - AMC 1970 (N = 1.323 - Baseline)
# ==============================================================================

library(tidyverse)
library(fixest)
library(ggplot2)

cat("========================================================================\n")
cat("TESTE DE ROBUSTEZ MAUP: AMC 1920 vs AMC 1940 vs AMC 1970\n")
cat("========================================================================\n\n")

# 1. CARREGAMENTO DAS TRÊS BASES
ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")

# Base 1970
cat("Carregando AMC 1970...\n")
base_1970 <- read_csv("01-dados/processados/base_completa_integrada_buffer.csv", show_col_types = FALSE) |>
  filter(state_abbr %in% ne_states)
pontas_1970 <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE)

if (!"pib_2010" %in% names(base_1970) || !"pop_total_2010" %in% names(base_1970)) {
  outcomes_interp <- readRDS("01-dados/processados/outcomes/interpolados/outcomes_amc_ne_interpolado.rds")
  cols_add <- setdiff(c("pib_2010", "pib_1949", "pop_total_2010", "pop_total_1950"), names(base_1970))
  if (length(cols_add) > 0) {
    base_1970 <- base_1970 |> left_join(outcomes_interp |> select(code_amc, any_of(cols_add)), by = "code_amc")
  }
}
base_1970 <- base_1970 |>
  mutate(
    ln_pib_2010       = log(pib_2010),
    ln_pop_total_2010 = log(pop_total_2010),
    ln_pib_1950       = log(pib_1949),
    ln_pop_total_1950 = log(pop_total_1950)
  )

# Base 1940
cat("Carregando AMC 1940...\n")
base_1940 <- readRDS("01-dados/processados/amc_1940/base_completa_integrada_buffer_1940.rds") |>
  filter(state_abbr %in% ne_states)
pontas_1940 <- read_csv("01-dados/processados/amc_1940/painel_amcs_pontas_ano_a_ano_1940.csv", show_col_types = FALSE)

# Base 1920
cat("Carregando AMC 1920...\n")
base_1920 <- readRDS("01-dados/processados/amc_1920/base_completa_integrada_buffer_1920.rds") |>
  filter(state_abbr %in% ne_states)
pontas_1920 <- read_csv("01-dados/processados/amc_1920/painel_amcs_pontas_ano_a_ano_1920.csv", show_col_types = FALSE)

cat(sprintf("\nAmostras carregadas: AMC 1920 (%d obs), AMC 1940 (%d obs), AMC 1970 (%d obs)\n\n",
            nrow(base_1920), nrow(base_1940), nrow(base_1970)))

controles_base <- "bio_1 + bio_12 + bio_15 + dist_rio_km + densidade_hidro_km_km2 + pct_solo_latossolos + pct_solo_neossolos"

# 2. FUNÇÃO DE ESTIMAÇÃO
estimar_iv <- function(data, pontas_df, ano_trat, var_outcome, formula_controles, nome_amc) {
  endo_var <- paste0("densidade_buffer_real_", ano_trat)
  inst_var <- paste0("densidade_buffer_sintetica_", ano_trat)
  
  if (!all(c(endo_var, inst_var, var_outcome) %in% names(data))) return(NULL)
  
  pontas_ano <- pontas_df |> filter(ano_corte == ano_trat) |> pull(code_amc) |> unique()
  
  df <- data |>
    filter(!(code_amc %in% pontas_ano)) |>
    filter(
      is.finite(.data[[endo_var]]),
      is.finite(.data[[inst_var]]),
      is.finite(.data[[var_outcome]]),
      !is.na(state_abbr)
    )
  
  if (nrow(df) < 20) return(NULL)
  
  # First Stage
  fmla_fs <- as.formula(paste0(endo_var, " ~ ", inst_var, " + ", formula_controles, " | state_abbr"))
  reg_fs <- feols(fmla_fs, data = df, vcov = "hetero")
  
  coef_fs <- coef(reg_fs)[inst_var]
  se_fs   <- se(reg_fs)[inst_var]
  t_fs    <- coef_fs / se_fs
  f_stat  <- t_fs^2
  
  # Second Stage
  fmla_ss <- as.formula(paste0(var_outcome, " ~ ", formula_controles, " | state_abbr | ", endo_var, " ~ ", inst_var))
  reg_ss <- feols(fmla_ss, data = df, vcov = "hetero")
  
  coef_iv <- coef(reg_ss)[paste0("fit_", endo_var)]
  if (is.na(coef_iv)) coef_iv <- coef(reg_ss)[endo_var]
  se_iv <- se(reg_ss)[paste0("fit_", endo_var)]
  if (is.na(se_iv)) se_iv <- se(reg_ss)[endo_var]
  p_iv <- pvalue(reg_ss)[paste0("fit_", endo_var)]
  if (is.na(p_iv)) p_iv <- pvalue(reg_ss)[endo_var]
  
  tibble(
    amc_baseline = nome_amc,
    ano_tratamento = ano_trat,
    outcome = var_outcome,
    n_obs = nobs(reg_ss),
    n_pontas_removidas = length(intersect(data$code_amc, pontas_ano)),
    fs_coef = coef_fs,
    fs_se = se_fs,
    fs_fstat = f_stat,
    iv_coef = coef_iv,
    iv_se = se_iv,
    iv_pval = p_iv,
    ci_95_low = coef_iv - 1.96 * se_iv,
    ci_95_high = coef_iv + 1.96 * se_iv
  )
}

# 3. EXECUTAR GRID
anos_teste <- c(1920, 1936, 1950, 1969, 2003)
outcomes_teste <- c("ln_pib_2010", "ln_pop_total_2010", "ln_pib_1950", "ln_pop_total_1950")

resultados_list <- list()

for (ano in anos_teste) {
  for (outc in outcomes_teste) {
    r20 <- estimar_iv(base_1920, pontas_1920, ano, outc, controles_base, "AMC 1920 (N=394)")
    r40 <- estimar_iv(base_1940, pontas_1940, ano, outc, controles_base, "AMC 1940 (N=550)")
    r70 <- estimar_iv(base_1970, pontas_1970, ano, outc, controles_base, "AMC 1970 (N=1323)")
    
    if (!is.null(r20)) resultados_list[[paste(ano, outc, "20")]] <- r20
    if (!is.null(r40)) resultados_list[[paste(ano, outc, "40")]] <- r40
    if (!is.null(r70)) resultados_list[[paste(ano, outc, "70")]] <- r70
  }
}

tabela_tripla <- bind_rows(resultados_list)

# Salvar CSV
write_csv(tabela_tripla, "03-resultados/csv/tabela_robustez_amc1920_1940_1970.csv")
cat("✓ Tabela salva em 03-resultados/csv/tabela_robustez_amc1920_1940_1970.csv\n\n")

print(tabela_tripla |>
        select(ano_tratamento, outcome, amc_baseline, n_obs, fs_fstat, iv_coef, iv_se, iv_pval) |>
        arrange(outcome, ano_tratamento, amc_baseline))

# 4. GRÁFICO COMPARATIVO TRIPLO
cat("\nGerando gráfico comparativo triplo...\n")
df_plot <- tabela_tripla |>
  filter(outcome %in% c("ln_pib_2010", "ln_pop_total_2010")) |>
  mutate(
    Outcome_Label = ifelse(outcome == "ln_pib_2010", "Log PIB (2010)", "Log População (2010)"),
    Ano_Fator = factor(ano_tratamento)
  )

p <- ggplot(df_plot, aes(x = Ano_Fator, y = iv_coef, color = amc_baseline, group = amc_baseline)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(position = position_dodge(width = 0.55), size = 2.8) +
  geom_errorbar(aes(ymin = ci_95_low, ymax = ci_95_high),
                position = position_dodge(width = 0.55), width = 0.28, linewidth = 0.75) +
  facet_wrap(~ Outcome_Label, scales = "free_y") +
  scale_color_manual(values = c(
    "AMC 1920 (N=394)"  = "#d62728",
    "AMC 1940 (N=550)"  = "#2ca02c",
    "AMC 1970 (N=1323)" = "#1f77b4"
  )) +
  theme_minimal(base_size = 13) +
  labs(
    title = "Gradiente de Robustez MAUP: Efeito 2SLS das Ferrovias (AMC 1920 vs 1940 vs 1970)",
    subtitle = "Estimativas pontuais e Intervalos de Confiança de 95% (Controles Ambientais + Efeitos Fixos de UF)",
    x = "Ano da Malha Ferroviária (Tratamento)",
    y = "Coeficiente 2SLS (Densidade de Buffer)",
    color = "Unidade Territorial"
  ) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 14),
    strip.text = element_text(face = "bold", size = 12)
  )

ggsave("03-resultados/figuras/grafico_comparativo_amc1920_1940_1970.png",
       p, width = 11, height = 5.8, dpi = 300)
cat("✓ Gráfico salvo em 03-resultados/figuras/grafico_comparativo_amc1920_1940_1970.png\n")

# 5. TABELA LATEX TRIPLA
cat("\nGerando tabela LaTeX formatada com as 3 malhas...\n")
format_num <- function(x, dec = 3) sprintf(paste0("%.", dec, "f"), x)
stars <- function(p) {
  sapply(p, function(val) {
    if (is.na(val)) return("")
    if (val < 0.01) return("***")
    if (val < 0.05) return("**")
    if (val < 0.10) return("*")
    return("")
  })
}

tab_sub <- tabela_tripla |>
  filter(ano_tratamento %in% c(1920, 1950, 2003),
         outcome %in% c("ln_pib_2010", "ln_pop_total_2010")) |>
  arrange(outcome, ano_tratamento, amc_baseline)

gerar_painel_tex <- function(df_sub, nome_painel, rotulo_amc) {
  sub_pib <- df_sub |> filter(amc_baseline == rotulo_amc, outcome == "ln_pib_2010")
  sub_pop <- df_sub |> filter(amc_baseline == rotulo_amc, outcome == "ln_pop_total_2010")
  
  c_pib <- paste0(format_num(sub_pib$iv_coef), stars(sub_pib$iv_pval))
  se_pib <- paste0("(", format_num(sub_pib$iv_se), ")")
  f_pib  <- format_num(sub_pib$fs_fstat, 1)
  
  c_pop <- paste0(format_num(sub_pop$iv_coef), stars(sub_pop$iv_pval))
  se_pop <- paste0("(", format_num(sub_pop$iv_se), ")")
  
  c(
    paste0("\\multicolumn{7}{l}{\\textit{", nome_painel, "}} \\\\"),
    paste("Coeficiente IV &", paste(c_pib, collapse = " & "), "&", paste(c_pop, collapse = " & "), "\\\\"),
    paste("Erro Padrão &", paste(se_pib, collapse = " & "), "&", paste(se_pop, collapse = " & "), "\\\\"),
    paste("F-Estatístico (1º Estágio) &", paste(f_pib, collapse = " & "), "&", paste(f_pib, collapse = " & "), "\\\\"),
    paste("Observações &", paste(sub_pib$n_obs, collapse = " & "), "&", paste(sub_pop$n_obs, collapse = " & "), "\\\\")
  )
}

linhas_tex <- c(
  "\\begin{table}[htbp]",
  "\\centering",
  "\\small",
  "\\caption{Gradiente de Robustez MAUP: Comparação entre AMC 1920, AMC 1940 e AMC 1970}",
  "\\label{tab:robustez_tripla_amc}",
  "\\begin{tabular}{lcccccc}",
  "\\toprule",
  "& \\multicolumn{3}{c}{\\textbf{Log PIB (2010)}} & \\multicolumn{3}{c}{\\textbf{Log População (2010)}} \\\\",
  "\\cmidrule(lr){2-4} \\cmidrule(lr){5-7}",
  "\\textbf{Variável / Ano de Corte} & \\textbf{1920} & \\textbf{1950} & \\textbf{2003} & \\textbf{1920} & \\textbf{1950} & \\textbf{2003} \\\\",
  "\\midrule",
  gerar_painel_tex(tab_sub, "Painel A: AMC 1970 (Baseline - N=1323)", "AMC 1970 (N=1323)"),
  "\\midrule",
  gerar_painel_tex(tab_sub, "Painel B: AMC 1940 (Agregação Intermediária - N=550)", "AMC 1940 (N=550)"),
  "\\midrule",
  gerar_painel_tex(tab_sub, "Painel C: AMC 1920 (Agregação Histórica Máxima - N=394)", "AMC 1920 (N=394)"),
  "\\midrule",
  "Controles Ambientais & Sim & Sim & Sim & Sim & Sim & Sim \\\\",
  "Efeitos Fixos de UF & Sim & Sim & Sim & Sim & Sim & Sim \\\\",
  "Exclusão de Terminais (Pontas) & Sim & Sim & Sim & Sim & Sim & Sim \\\\",
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{tablenotes}[flushleft]",
  "\\footnotesize",
  "\\item \\textit{Notas:} Estimativas por Mínimos Quadrados em 2 Estágios (2SLS). A variável instrumental é a densidade de buffer de 5km da malha sintética (Least Cost Path - LCP) sobre a malha real acumulada até o ano correspondente. Controles: WorldClim (BIO1, BIO12, BIO15), hidrografia (distância a rios e densidade), pedologia (Latossolos e Neossolos) e Efeitos Fixos de UF. Erros padrão robustos à heterocedasticidade entre parênteses. * p < 0.10, ** p < 0.05, *** p < 0.01.",
  "\\end{tablenotes}",
  "\\end{table}"
)

writeLines(linhas_tex, "03-resultados/tabelas/tabela_robustez_tripla_amc.tex")
cat("✓ Tabela LaTeX salva em 03-resultados/tabelas/tabela_robustez_tripla_amc.tex\n")
cat("\n=== ANÁLISE TRIPLA CONCLUÍDA COM SUCESSO! ===\n")
