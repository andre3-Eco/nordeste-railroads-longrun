# ==============================================================================
# VISUALIZAÇÃO: EVOLUÇÃO TEMPORAL - REDE REAL VS PLACEBOS (EMPREGO ADH)
# ==============================================================================
library(tidyverse)
library(fixest)
library(patchwork)

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

# 1. Carregar Bases
base_main <- read_csv("01-dados/processados/base_completa_integrada.csv", show_col_types = FALSE)
base_densidade <- read_csv("01-dados/processados/base_densidade_buffer_multiraio.csv", show_col_types = FALSE) 
outcomes_interp <- readRDS("01-dados/processados/outcomes/outcomes_amc_wide.rds")
ctrl_clima  <- readRDS("01-dados/processados/controles_clima_amcs_nordeste.rds")
ctrl_rios   <- readRDS("01-dados/processados/controles_rios_amcs_nordeste.rds")
ctrl_solos  <- readRDS("01-dados/processados/controles_solo_amcs_nordeste.rds")

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")

base <- base_main %>%
  filter(state_abbr %in% ne_states) %>%
  select(-starts_with("densidade_")) %>% 
  left_join(base_densidade, by = "code_amc") %>%
  left_join(outcomes_interp, by = "code_amc") %>%
  left_join(ctrl_clima, by = "code_amc") %>%
  left_join(ctrl_rios, by = "code_amc") %>%
  left_join(ctrl_solos, by = "code_amc")

# Placebos
placebo_lcp <- read_csv("01-dados/processados/painel_densidade_placebo_lcp_long.csv", show_col_types = FALSE)
placebo_des <- read_csv("01-dados/processados/painel_densidade_placebo_long.csv", show_col_types = FALSE)

# Adicionar os placebos à base para o ano 1950, raio 5km
# LCP
lcp_1950 <- placebo_lcp %>% filter(ano == 1950) %>% select(code_amc, dens_placebo_5km) %>% rename(inst_lcp = dens_placebo_5km)
# Deslocada
des_1950 <- placebo_des %>% filter(ano == 1950) %>% select(code_amc, dens_placebo_5km) %>% rename(inst_des = dens_placebo_5km)

base <- base %>%
  left_join(lcp_1950, by = "code_amc") %>%
  left_join(des_1950, by = "code_amc")

# Controles
fixed_controls <- paste(
  "bio_1", "bio_12", "bio_15",
  "dist_rio_km", "densidade_hidro_km_km2",
  "pct_solo_latossolos", "pct_solo_neossolos",
  sep = " + "
)

# Resultados
resultados <- list()

rodar_e_salvar <- function(out_var, out_ano, rede, endo_var, inst_var) {
  form_str <- sprintf("%s ~ %s | state_abbr | %s ~ %s", out_var, fixed_controls, endo_var, inst_var)
  
  df_model <- base %>% filter(!is.na(!!sym(out_var)), !is.na(!!sym(endo_var)), !is.na(!!sym(inst_var)))
  
  mod <- feols(as.formula(form_str), data = df_model, se = "hetero")
  ct <- summary(mod)$coeftable
  nome_coef <- paste0("fit_", endo_var)
  if (!(nome_coef %in% rownames(ct))) nome_coef <- endo_var
  
  coef <- ct[nome_coef, "Estimate"]
  se <- ct[nome_coef, "Std. Error"]
  
  return(data.frame(
    Rede = rede,
    Sector = ifelse(str_detect(out_var, "transf"), "Industrial Employment", "Agricultural Employment"),
    ano_outcome = out_ano,
    coeficiente = coef,
    ci_lower = coef - 1.96 * se,
    ci_upper = coef + 1.96 * se
  ))
}

outcomes_list <- list(
  
  list(var="adh_p_transf_2000", ano=2000),
  list(var="adh_p_transf_2010", ano=2010),
  
  list(var="adh_p_agro_2000", ano=2000),
  list(var="adh_p_agro_2010", ano=2010)
)

for (o in outcomes_list) {
  # Real
  res <- rodar_e_salvar(o$var, o$ano, "Real Railway", "densidade_buffer_real_5km_1950", "densidade_buffer_sintetica_5km_1950")
  resultados[[length(resultados)+1]] <- res
  # LCP
  res <- rodar_e_salvar(o$var, o$ano, "LCP Random", "densidade_buffer_real_5km_1950", "inst_lcp")
  resultados[[length(resultados)+1]] <- res
  # Deslocada
  res <- rodar_e_salvar(o$var, o$ano, "Rigid Displaced", "densidade_buffer_real_5km_1950", "inst_des")
  resultados[[length(resultados)+1]] <- res
}

df_plot <- bind_rows(resultados) %>%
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
pd <- position_dodge(width = 1.2)

plot_ind <- ggplot(df_plot %>% filter(Sector == "Industrial Employment"), aes(x = ano_outcome, y = coeficiente, color = Rede)) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 1) +
  geom_point(position = pd, shape = 21, fill = "white", size = 3, stroke = 1.2) +
  geom_line(position = pd, linewidth = 0.8, alpha = 0.5) +
  scale_color_manual(values = cores_redes) +
  scale_x_continuous(breaks = c(1991, 2000, 2010)) +
  labs(title = "Industrial Employment Impact Over Time", subtitle = "Treatment in 1950 (5km radius)", x = "Year (Outcome)", y = "2SLS Estimate") +
  tema_customizado

plot_agr <- ggplot(df_plot %>% filter(Sector == "Agricultural Employment"), aes(x = ano_outcome, y = coeficiente, color = Rede)) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), position = pd, width = 0, linewidth = 1) +
  geom_point(position = pd, shape = 21, fill = "white", size = 3, stroke = 1.2) +
  geom_line(position = pd, linewidth = 0.8, alpha = 0.5) +
  scale_color_manual(values = cores_redes) +
  scale_x_continuous(breaks = c(1991, 2000, 2010)) +
  labs(title = "Agricultural Employment Impact Over Time", subtitle = "Treatment in 1950 (5km radius)", x = "Year (Outcome)", y = "") +
  tema_customizado

grafico_final <- plot_ind + plot_agr + plot_layout(guides = "collect") & theme(legend.position = "bottom")

dir.create("03-resultados/plots", showWarnings = FALSE, recursive = TRUE)
ggsave(
  filename = "03-resultados/plots/placebo_networks_temporal_emprego.png",
  plot = grafico_final,
  width = 12, height = 5.5, dpi = 300, bg = "white"
)

cat("Gráfico temporal salvo em 03-resultados/plots/placebo_networks_temporal_emprego.png\n")
