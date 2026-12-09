# ==============================================================================
# GRÁFICOS COMPARATIVOS COM TRATAMENTO DUMMY (6 MÉTODOS TOTAIS)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(patchwork)
  library(scales)
})

if (!exists("data.wd")) data.wd <- getwd()
setwd(data.wd)

cat("Gerando gráficos com métodos dummy...\n")

tema_artigo <- theme_minimal() +
  theme(
    panel.grid.major = element_line(linetype = "dashed", color = "gray90"),
    panel.grid.minor = element_line(linetype = "dashed", color = "gray95"),
    axis.line = element_line(color = "black", linewidth = 0.6),
    axis.ticks = element_line(color = "black", linewidth = 0.6),
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(color = "black", size = 11),
    plot.title = element_text(size = 12, face = "bold", hjust = 0),
    plot.subtitle = element_text(size = 9.5, color = "gray30", hjust = 0),
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 9.5),
    legend.background = element_blank(),
    legend.key = element_blank(),
    legend.position = "bottom"
  )

# 6 cores para 6 métodos
cores6 <- c(
  "2SLS Buffer IV"         = "#2166AC",
  "OLS (FE Estado)"        = "#5c4163",
  "OLS (Sem FE)"           = "#D6604D",
  "2SLS Distância IV"      = "#1B7837",
  "2SLS Dummy IV"          = "#D4A373",
  "OLS Dummy (FE Estado)"  = "#762a83"
)

pd <- position_dodge(width = 0.65)

# --- CARREGAR DADOS ---
df_pers       <- read_csv("03-resultados/csv/exercicio_persistencia_comparativo.csv", show_col_types = FALSE)
df_pers_dummy <- read_csv("03-resultados/csv/exercicio_dummy_persistencia.csv", show_col_types = FALSE)
df_multi      <- read_csv("03-resultados/csv/exercicio_multidimensional_comparativo.csv", show_col_types = FALSE)
df_multi_dummy <- read_csv("03-resultados/csv/exercicio_dummy_multidimensional.csv", show_col_types = FALSE)

df_todos      <- bind_rows(df_pers, df_pers_dummy)
df_multi_todos <- bind_rows(df_multi, df_multi_dummy)

# ==============================================================================
# GRÁFICO 1: Persistência PIB e Pop — 6 métodos sobrepostos (1950)
# ==============================================================================
df50_gdp <- df_todos |>
  filter(ano_tratamento == 1950, tipo_outcome == "GDP") |>
  mutate(metodo = factor(metodo, levels = names(cores6)))

df50_pop <- df_todos |>
  filter(ano_tratamento == 1950, tipo_outcome == "Population") |>
  mutate(metodo = factor(metodo, levels = names(cores6)))

p_gdp6 <- ggplot(df50_gdp, aes(x = as.factor(ano_outcome), y = coeficiente,
                                 color = metodo, group = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.9) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.7, stroke = 1.3) +
  scale_color_manual(values = cores6) +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.15))) +
  labs(
    title = "A. Local GDP (log) — All 6 Estimation Methods, 1950 Network",
    subtitle = paste0("Dummy = 1 if buffer density > 0 (any exposure). ",
                      "Continuous = share of AMC area within 5 km of line."),
    x = "Outcome Year", y = "Marginal Effect", color = "Method:"
  ) +
  tema_artigo

p_pop6 <- ggplot(df50_pop, aes(x = as.factor(ano_outcome), y = coeficiente,
                                 color = metodo, group = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.9) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.7, stroke = 1.3) +
  scale_color_manual(values = cores6) +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.15))) +
  labs(
    title = "B. Population (log) — All 6 Methods, 1950 Network",
    x = "Outcome Year", y = "", color = "Method:"
  ) +
  tema_artigo

fig_6 <- (p_gdp6 + p_pop6) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom", legend.direction = "horizontal")
ggsave("03-resultados/figuras/fig_6metodos_persistencia_1950.png",
       fig_6, width = 14, height = 5.8, dpi = 300, bg = "white")
cat("  ✓ fig_6metodos_persistencia_1950\n")

# ==============================================================================
# GRÁFICO 2: Apenas métodos dummy — PIB e Pop lado a lado
# ==============================================================================
df_dummy_only <- df_pers_dummy |>
  filter(ano_tratamento == 1950) |>
  mutate(metodo = factor(metodo, levels = c("OLS Dummy (FE Estado)", "2SLS Dummy IV")))

p_d_gdp <- ggplot(df_dummy_only |> filter(tipo_outcome == "GDP"),
                   aes(x = as.factor(ano_outcome), y = coeficiente,
                       color = metodo, group = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.9) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 1.0) +
  geom_point(position = pd, shape = 21, fill = "white", size = 3.0, stroke = 1.4) +
  scale_color_manual(values = cores6[c("OLS Dummy (FE Estado)", "2SLS Dummy IV")]) +
  scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
  labs(
    title = "A. Log Local GDP — Dummy Treatment Only",
    subtitle = paste0("Dummy = 1 if AMC is within 5 km of 1950 railway. ",
                      "2SLS Dummy uses LCP synthetic dummy as instrument.\n",
                      "Coefficient = log GDP premium of being a 'railway municipality'."),
    x = "Outcome Year", y = "Marginal Effect", color = "Method:"
  ) +
  tema_artigo

p_d_pop <- ggplot(df_dummy_only |> filter(tipo_outcome == "Population"),
                   aes(x = as.factor(ano_outcome), y = coeficiente,
                       color = metodo, group = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.9) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 1.0) +
  geom_point(position = pd, shape = 21, fill = "white", size = 3.0, stroke = 1.4) +
  scale_color_manual(values = cores6[c("OLS Dummy (FE Estado)", "2SLS Dummy IV")]) +
  scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))) +
  labs(
    title = "B. Log Population — Dummy Treatment Only",
    x = "Outcome Year", y = "", color = "Method:"
  ) +
  tema_artigo

fig_dummy_pers <- (p_d_gdp + p_d_pop) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom")
ggsave("03-resultados/figuras/fig_dummy_persistencia.png",
       fig_dummy_pers, width = 13, height = 5.8, dpi = 300, bg = "white")
cat("  ✓ fig_dummy_persistencia\n")

# ==============================================================================
# GRÁFICO 3: Síntese em barras — Log PIB 2021, todos os 6 métodos
# ==============================================================================
df_pib2021_todos <- df_todos |>
  filter(ano_tratamento == 1950, tipo_outcome == "GDP", ano_outcome == 2021) |>
  mutate(
    sig = case_when(
      p_valor < 0.01 ~ "***", p_valor < 0.05 ~ "**",
      p_valor < 0.10 ~ "*",   TRUE ~ "(n.s.)"
    ),
    metodo = factor(metodo, levels = names(cores6)),
    label = sprintf("%.2f%s", coeficiente, sig)
  )

# Nota de rodapé explicando escalas diferentes
subtit <- paste0(
  "Continuous treatment (density 0-1) vs. binary dummy (0/1). ",
  "Magnitudes are not directly comparable across groups.\n",
  "*** p<0.01, ** p<0.05, * p<0.10, (n.s.) = not significant."
)

p_bar6 <- ggplot(df_pib2021_todos, aes(x = metodo, y = coeficiente, fill = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.9) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.25, linewidth = 0.9) +
  geom_text(aes(label = label,
                y = ifelse(coeficiente > 0, ci_upper + 0.08, ci_lower - 0.08)),
            size = 3.8, fontface = "bold") +
  scale_fill_manual(values = cores6, guide = "none") +
  annotate("rect", xmin = 4.5, xmax = 6.5, ymin = -Inf, ymax = Inf,
           fill = "gray95", alpha = 0.4) +
  annotate("text", x = 5.5, y = max(df_pib2021_todos$ci_upper) * 0.85,
           label = "Dummy\nMethods", color = "gray40", size = 3, fontface = "italic") +
  labs(
    title = "Log Local GDP (2021): Coefficients by Method — 6-Way Comparison",
    subtitle = subtit,
    x = "Estimation Method", y = "Marginal Effect on Log GDP (2021)"
  ) +
  tema_artigo +
  theme(axis.text.x = element_text(angle = 22, hjust = 1, size = 9.5))
ggsave("03-resultados/figuras/fig_sintese_6metodos_pib2021.png",
       p_bar6, width = 12, height = 6.5, dpi = 300, bg = "white")
cat("  ✓ fig_sintese_6metodos_pib2021\n")

# ==============================================================================
# GRÁFICO 4: Grade 2×3 — Todos os 6 métodos para PIB (1950), painéis separados
# ==============================================================================
df_grade6 <- df_todos |>
  filter(tipo_outcome == "GDP", ano_tratamento == 1950) |>
  mutate(metodo = factor(metodo, levels = names(cores6)),
         color_strip = cores6[as.character(metodo)])

p_grade6 <- ggplot(df_grade6, aes(x = as.factor(ano_outcome), y = coeficiente, group = 1)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.7) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper, group = 1),
              fill = "steelblue", alpha = 0.2) +
  geom_line(color = "steelblue", linewidth = 1.1) +
  geom_point(shape = 21, fill = "white", color = "steelblue", size = 2.5, stroke = 1.2) +
  facet_wrap(~metodo, scales = "free_y", ncol = 3) +
  labs(
    title = "Log Local GDP (1970-2021): 6-Method Structural Comparison — Free Y-Axis",
    subtitle = paste0("1950 network treatment. Each panel uses its own scale. ",
                      "Bottom row: dummy treatment methods (coefficient = log GDP premium of presence/absence)."),
    x = "Outcome Year", y = "Marginal Effect"
  ) +
  tema_artigo +
  theme(
    strip.text = element_text(face = "bold", size = 10),
    strip.background = element_rect(fill = "gray95", color = "gray80"),
    axis.text.x = element_text(angle = 35, hjust = 1, size = 9)
  )
ggsave("03-resultados/figuras/fig_grade_6metodos_gdp.png",
       p_grade6, width = 14, height = 9.5, dpi = 300, bg = "white")
cat("  ✓ fig_grade_6metodos_gdp\n")

# ==============================================================================
# GRÁFICO 5: Setorial — só métodos dummy (2020)
# ==============================================================================
df_set_dummy20 <- df_multi_dummy |>
  filter(painel == "Panel A", ano_outcome == 2020) |>
  mutate(
    metodo = factor(metodo, levels = c("OLS Dummy (FE Estado)", "2SLS Dummy IV")),
    categoria = factor(categoria, levels = c("Agriculture", "Industry", "Services")),
    sig = case_when(p_valor < 0.01 ~ "***", p_valor < 0.05 ~ "**",
                    p_valor < 0.10 ~ "*", TRUE ~ "")
  )

p_set_dummy <- ggplot(df_set_dummy20, aes(x = categoria, y = coeficiente, fill = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_col(position = position_dodge(0.68), width = 0.6, alpha = 0.85) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = position_dodge(0.68), width = 0.22, linewidth = 0.9) +
  geom_text(aes(label = sig, y = ifelse(coeficiente >= 0, ci_upper + 0.05, ci_lower - 0.05)),
            position = position_dodge(0.68), size = 4.5, fontface = "bold") +
  scale_fill_manual(values = cores6[c("OLS Dummy (FE Estado)", "2SLS Dummy IV")]) +
  labs(
    title = "Sectoral GDP (2020) — Dummy Treatment: OLS vs. 2SLS",
    subtitle = paste0("Dummy = 1 if within 5 km buffer of 1950 railway. ",
                      "*** p<0.01, ** p<0.05, * p<0.10."),
    x = "Sector", y = "Log GDP Premium (Dummy = 1 vs. 0)", fill = "Method:"
  ) +
  tema_artigo
ggsave("03-resultados/figuras/fig_dummy_setorial.png",
       p_set_dummy, width = 9, height = 5.5, dpi = 300, bg = "white")
cat("  ✓ fig_dummy_setorial\n")

# ==============================================================================
# GRÁFICO 6: Comparação contínua vs. dummy — GDP 2010 e 2021 (selecionados)
# ==============================================================================
df_comp_scale <- df_todos |>
  filter(ano_tratamento == 1950, tipo_outcome == "GDP",
         ano_outcome %in% c(2010, 2021),
         metodo %in% c("2SLS Buffer IV", "2SLS Dummy IV",
                        "OLS (FE Estado)", "OLS Dummy (FE Estado)")) |>
  mutate(
    tratamento_tipo = case_when(
      grepl("Dummy", metodo) ~ "Binary (Dummy = presence/absence)",
      TRUE ~ "Continuous (Buffer Density = share of area)"
    ),
    estimador = case_when(
      grepl("OLS", metodo) ~ "OLS (no IV)",
      TRUE ~ "2SLS (with IV)"
    ),
    metodo = factor(metodo, levels = names(cores6))
  )

p_scale_comp <- ggplot(df_comp_scale,
                        aes(x = as.factor(ano_outcome), y = coeficiente,
                            color = metodo, group = metodo)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 1.0) +
  geom_point(position = pd, shape = 21, fill = "white", size = 3.2, stroke = 1.4) +
  scale_color_manual(values = cores6) +
  facet_wrap(~tratamento_tipo, scales = "free_y") +
  labs(
    title = "Continuous vs. Binary Treatment: GDP Effects (2010 and 2021)",
    subtitle = paste0(
      "Left: buffer density (0-1 continuous share). Right: presence/absence dummy. ",
      "Both instrumented with LCP-based synthetic variable.\n",
      "Note different y-axis scales: binary coefficients = log-point premium of being a 'railway municipality'."
    ),
    x = "Outcome Year", y = "Marginal Effect", color = "Method:"
  ) +
  tema_artigo +
  theme(strip.text = element_text(face = "bold", size = 10.5),
        strip.background = element_rect(fill = "gray95", color = "gray80"))
ggsave("03-resultados/figuras/fig_continuo_vs_dummy_gdp.png",
       p_scale_comp, width = 12, height = 5.5, dpi = 300, bg = "white")
cat("  ✓ fig_continuo_vs_dummy_gdp\n")

# ==============================================================================
# TABELA RESUMO: Todos os métodos, Log PIB e Pop, anos selecionados
# ==============================================================================
anos_sel_pib <- c(1970, 2000, 2010, 2021)
anos_sel_pop <- c(1970, 2000, 2010, 2022)

metodos_ordem <- c("2SLS Buffer IV", "OLS (FE Estado)", "OLS (Sem FE)",
                   "2SLS Distância IV", "2SLS Dummy IV", "OLS Dummy (FE Estado)")

df_tab_completa <- df_todos |>
  filter(ano_tratamento == 1950) |>
  mutate(
    sig = case_when(p_valor < 0.01 ~ "***", p_valor < 0.05 ~ "**",
                    p_valor < 0.10 ~ "*", TRUE ~ ""),
    cel = sprintf("%.3f%s\n(%.3f)", coeficiente, sig, erro_padrao)
  )

# Salvar CSV
write_csv(
  df_tab_completa |> select(tipo_outcome, ano_outcome, metodo, coeficiente, erro_padrao, p_valor, ci_lower, ci_upper),
  "03-resultados/tabelas/tabela_todos_6metodos_1950.csv"
)

cat("  ✓ tabela_todos_6metodos_1950.csv\n")
cat("\n✅ TODOS OS GRÁFICOS E TABELAS DUMMY GERADOS COM SUCESSO!\n")
