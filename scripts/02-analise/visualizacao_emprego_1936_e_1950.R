# ==============================================================================
# VISUALIZAÇÃO: EVOLUÇÃO TEMPORAL EMPREGO - 1936 vs 1950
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
i <- 1

rodar_e_salvar <- function(out_var, out_ano, setor, tratamento, endo_var, inst_var) {
  form_str <- sprintf("%s ~ %s | state_abbr | %s ~ %s", out_var, fixed_controls, endo_var, inst_var)
  
  df_model <- base %>% filter(!is.na(!!sym(out_var)), !is.na(!!sym(endo_var)), !is.na(!!sym(inst_var)))
  
  # Ensure the variables are numeric just in case
  df_model[[out_var]] <- as.numeric(df_model[[out_var]])
  
  mod <- tryCatch({
    feols(as.formula(form_str), data = df_model, se = "hetero")
  }, error = function(e) return(NULL))
  
  if (is.null(mod)) return(NULL)
  
  ct <- summary(mod)$coeftable
  nome_coef <- paste0("fit_", endo_var)
  if (!(nome_coef %in% rownames(ct))) nome_coef <- endo_var
  
  coef <- ct[nome_coef, "Estimate"]
  se <- ct[nome_coef, "Std. Error"]
  
  return(data.frame(
    Sector = setor,
    Treatment = tratamento,
    ano_outcome = out_ano,
    coeficiente = coef,
    ci_lower = coef - 1.96 * se,
    ci_upper = coef + 1.96 * se
  ))
}

# 1950 - Industria
resultados[[i]] <- rodar_e_salvar("adh_p_transf_1991", 1991, "Industrial Employment", "1950 Network", "densidade_buffer_real_5km_1950", "densidade_buffer_sintetica_5km_1950"); i<-i+1
resultados[[i]] <- rodar_e_salvar("adh_p_transf_2000", 2000, "Industrial Employment", "1950 Network", "densidade_buffer_real_5km_1950", "densidade_buffer_sintetica_5km_1950"); i<-i+1
resultados[[i]] <- rodar_e_salvar("adh_p_transf_2010", 2010, "Industrial Employment", "1950 Network", "densidade_buffer_real_5km_1950", "densidade_buffer_sintetica_5km_1950"); i<-i+1

# 1936 - Industria
resultados[[i]] <- rodar_e_salvar("adh_p_transf_1991", 1991, "Industrial Employment", "1936 Network", "densidade_buffer_real_5km_1936", "densidade_buffer_sintetica_5km_1936"); i<-i+1
resultados[[i]] <- rodar_e_salvar("adh_p_transf_2000", 2000, "Industrial Employment", "1936 Network", "densidade_buffer_real_5km_1936", "densidade_buffer_sintetica_5km_1936"); i<-i+1
resultados[[i]] <- rodar_e_salvar("adh_p_transf_2010", 2010, "Industrial Employment", "1936 Network", "densidade_buffer_real_5km_1936", "densidade_buffer_sintetica_5km_1936"); i<-i+1

# 1950 - Agro
resultados[[i]] <- rodar_e_salvar("adh_p_agro_1991", 1991, "Agricultural Employment", "1950 Network", "densidade_buffer_real_5km_1950", "densidade_buffer_sintetica_5km_1950"); i<-i+1
resultados[[i]] <- rodar_e_salvar("adh_p_agro_2000", 2000, "Agricultural Employment", "1950 Network", "densidade_buffer_real_5km_1950", "densidade_buffer_sintetica_5km_1950"); i<-i+1
resultados[[i]] <- rodar_e_salvar("adh_p_agro_2010", 2010, "Agricultural Employment", "1950 Network", "densidade_buffer_real_5km_1950", "densidade_buffer_sintetica_5km_1950"); i<-i+1

# 1936 - Agro
resultados[[i]] <- rodar_e_salvar("adh_p_agro_1991", 1991, "Agricultural Employment", "1936 Network", "densidade_buffer_real_5km_1936", "densidade_buffer_sintetica_5km_1936"); i<-i+1
resultados[[i]] <- rodar_e_salvar("adh_p_agro_2000", 2000, "Agricultural Employment", "1936 Network", "densidade_buffer_real_5km_1936", "densidade_buffer_sintetica_5km_1936"); i<-i+1
resultados[[i]] <- rodar_e_salvar("adh_p_agro_2010", 2010, "Agricultural Employment", "1936 Network", "densidade_buffer_real_5km_1936", "densidade_buffer_sintetica_5km_1936"); i<-i+1

df_plot <- bind_rows(resultados[!sapply(resultados, is.null)]) %>%
  mutate(
    Treatment = factor(Treatment, levels = c("1936 Network", "1950 Network")),
    Sector = factor(Sector, levels = c("Industrial Employment", "Agricultural Employment"))
  )

tema_customizado <- theme_minimal() +
  theme(
    panel.grid.major = element_line(linetype = "dashed", color = "gray90"),
    panel.grid.minor = element_line(linetype = "dashed", color = "gray95"),
    axis.line = element_line(color = "black", linewidth = 0.6),
    axis.ticks = element_line(color = "black", linewidth = 0.6),
    axis.text.y = element_text(color = "black", size = 10),
    axis.text.x = element_text(color = "black", size = 10, angle = 0, hjust = 0.5), 
    axis.title = element_text(color = "black", size = 11),
    plot.title = element_text(face = "bold", size = 13, hjust = 0),
    legend.title = element_text(face = "bold"),
    legend.background = element_blank(),
    legend.key = element_blank(),
    legend.position = "bottom" 
  )

cores_trat <- c("1936 Network" = "#3182bd", "1950 Network" = "#e6550d")
pd <- position_dodge(width = 0.5)

plot_ind <- ggplot(df_plot %>% filter(Sector == "Industrial Employment"), 
                   aes(x = as.factor(ano_outcome), y = coeficiente, color = Treatment)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = cores_trat) +
  labs(title = "A. Industrial Employment", x = "Year", y = "Marginal Effect", color = "Treatment:") +
  tema_customizado

plot_agro <- ggplot(df_plot %>% filter(Sector == "Agricultural Employment"), 
                    aes(x = as.factor(ano_outcome), y = coeficiente, color = Treatment)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = pd, width = 0, linewidth = 0.8) +
  geom_point(position = pd, shape = 21, fill = "white", size = 2.5, stroke = 1.2) +
  scale_color_manual(values = cores_trat) +
  labs(title = "B. Agricultural Employment", x = "Year", y = "Marginal Effect", color = "Treatment:") +
  tema_customizado

grafico_final <- plot_ind + plot_agro + plot_layout(guides = "collect") & theme(legend.position = "bottom")

dir.create("03-resultados/plots", showWarnings = FALSE, recursive = TRUE)
ggsave(
  filename = "03-resultados/plots/real_network_temporal_emprego_1936_vs_1950.png",
  plot = grafico_final,
  width = 10, height = 5, dpi = 300, bg = "white"
)

cat("Gráfico exportado: 03-resultados/plots/real_network_temporal_emprego_1936_vs_1950.png\n")
