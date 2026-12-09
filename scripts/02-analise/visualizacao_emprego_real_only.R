# ==============================================================================
# VISUALIZAÇÃO: EVOLUÇÃO TEMPORAL - APENAS REDE REAL (EMPREGO ADH)
# ==============================================================================
library(tidyverse)
library(fixest)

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
ctrl_solo   <- readRDS("01-dados/processados/controles_solo_amcs_nordeste.rds")

ne_states <- c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")

base <- base_main %>%
  filter(state_abbr %in% ne_states) %>%
  select(-starts_with("densidade_")) %>% 
  left_join(base_densidade, by = "code_amc") %>%
  left_join(outcomes_interp, by = "code_amc") %>%
  left_join(ctrl_clima, by = "code_amc") %>%
  left_join(ctrl_rios, by = "code_amc") %>%
  left_join(ctrl_solo, by = "code_amc")

# Controles
fixed_controls <- paste(
  "bio_1", "bio_12", "bio_15",
  "dist_rio_km", "densidade_hidro_km_km2",
  "pct_solo_latossolos", "pct_solo_neossolos",
  sep = " + "
)

resultados <- list()

rodar_e_salvar <- function(out_var, out_ano, setor, endo_var, inst_var) {
  form_str <- sprintf("%s ~ %s | state_abbr | %s ~ %s", out_var, fixed_controls, endo_var, inst_var)
  
  df_model <- base %>% filter(!is.na(!!sym(out_var)), !is.na(!!sym(endo_var)), !is.na(!!sym(inst_var)))
  
  mod <- feols(as.formula(form_str), data = df_model, se = "hetero")
  ct <- summary(mod)$coeftable
  nome_coef <- paste0("fit_", endo_var)
  if (!(nome_coef %in% rownames(ct))) nome_coef <- endo_var
  
  coef <- ct[nome_coef, "Estimate"]
  se <- ct[nome_coef, "Std. Error"]
  
  return(data.frame(
    Sector = setor,
    ano_outcome = out_ano,
    coeficiente = coef,
    ci_lower = coef - 1.96 * se,
    ci_upper = coef + 1.96 * se
  ))
}

resultados[[1]] <- rodar_e_salvar("adh_p_transf_2000", 2000, "Industrial Employment", "densidade_buffer_real_5km_1950", "densidade_buffer_sintetica_5km_1950")
resultados[[2]] <- rodar_e_salvar("adh_p_transf_2010", 2010, "Industrial Employment", "densidade_buffer_real_5km_1950", "densidade_buffer_sintetica_5km_1950")
resultados[[3]] <- rodar_e_salvar("adh_p_agro_2000", 2000, "Agricultural Employment", "densidade_buffer_real_5km_1950", "densidade_buffer_sintetica_5km_1950")
resultados[[4]] <- rodar_e_salvar("adh_p_agro_2010", 2010, "Agricultural Employment", "densidade_buffer_real_5km_1950", "densidade_buffer_sintetica_5km_1950")

df_plot <- bind_rows(resultados) %>%
  mutate(Sector = factor(Sector, levels = c("Industrial Employment", "Agricultural Employment")))

# Tema Idêntico aos outros gráficos do projeto
tema_customizado <- theme_minimal() +
  theme(
    panel.grid.major = element_line(linetype = "dashed", color = "gray90"),
    panel.grid.minor = element_line(linetype = "dashed", color = "gray95"),
    axis.line = element_line(color = "black", linewidth = 0.6),
    axis.ticks = element_line(color = "black", linewidth = 0.6),
    axis.text.y = element_text(color = "black", size = 10),
    axis.text.x = element_text(color = "black", size = 10, angle = 0, hjust = 0.5), 
    axis.title = element_text(color = "black", size = 11),
    plot.title = element_text(size = 13, hjust = 0),
    legend.title = element_text(face = "bold"),
    legend.background = element_blank(),
    legend.key = element_blank(),
    legend.position = "bottom" 
  )

cores_setor <- c("Industrial Employment" = "#80c47d", "Agricultural Employment" = "#5c4163") # Cores originais do painel A
pd <- position_dodge(width = 0.6) 

plot_unico <- ggplot(df_plot, aes(x = as.factor(ano_outcome), y = coeficiente, color = Sector)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = cores_setor) +
  scale_y_continuous(breaks = seq(-100, 100, by = 10), expand = expansion(mult = c(0.1, 0.1))) +
  labs(title = "Real Railway Impact on Employment", subtitle = "Treatment in 1950 (5km radius)", x = "Year", y = "Marginal Effect", color = "Sector:") +
  tema_customizado

dir.create("03-resultados/plots", showWarnings = FALSE, recursive = TRUE)
ggsave(
  filename = "03-resultados/plots/real_network_temporal_emprego_final.png",
  plot = plot_unico,
  width = 7, height = 5, dpi = 300, bg = "white"
)

cat("Gráfico exportado: 03-resultados/plots/real_network_temporal_emprego_final.png\n")
