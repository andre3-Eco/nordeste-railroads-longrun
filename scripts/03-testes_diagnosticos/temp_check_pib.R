library(tidyverse)
library(fixest)

base <- read_csv("01-dados/processados/base_completa_integrada.csv", show_col_types = FALSE) %>%
  left_join(read_csv("01-dados/processados/base_densidade_buffer_multiraio.csv", show_col_types = FALSE), by = "code_amc") %>%
  left_join(readRDS("01-dados/processados/outcomes/outcomes_amc_wide.rds"), by = "code_amc") %>%
  left_join(readRDS("01-dados/processados/controles_clima_amcs_nordeste.rds"), by = "code_amc") %>%
  left_join(readRDS("01-dados/processados/controles_rios_amcs_nordeste.rds"), by = "code_amc") %>%
  left_join(readRDS("01-dados/processados/controles_solo_amcs_nordeste.rds"), by = "code_amc") %>%
  left_join(readRDS("01-dados/processados/controles_relevo_amcs_nordeste.rds"), by = "code_amc") %>%
  filter(state_abbr %in% c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA"))

pontas <- read_csv("01-dados/processados/painel_amcs_pontas_ano_a_ano.csv", show_col_types = FALSE) %>%
  filter(ano_corte == 2003) %>% pull(code_amc) %>% unique()

fixed_controls <- "bio_1 + bio_12 + bio_15 + dist_rio_km + densidade_hidro_km_km2 + pct_solo_latossolos + pct_solo_neossolos + altitude_media_m + declividade_media + rugosidade_media"
endo <- "densidade_buffer_real_50km_2003"
inst <- "densidade_buffer_sintetica_50km_2003"

df <- base %>% 
  filter(!(code_amc %in% pontas)) %>%
  filter(!is.na(.data[[endo]]), !is.na(.data[[inst]]))

for (out in c("pib_2010", "pibag_2010", "pibi_2010", "pibse_2010", "tx_urbanizacao_2010", "adh_idhm_2010")) {
  if (out %in% c("tx_urbanizacao_2010", "adh_idhm_2010")) {
    form <- sprintf("%s ~ %s | state_abbr | %s ~ %s", out, fixed_controls, endo, inst)
  } else {
    form <- sprintf("log(%s) ~ %s | state_abbr | %s ~ %s", out, fixed_controls, endo, inst)
  }
  
  try({
    mod <- feols(as.formula(form), data = df, se = "hetero", warn=FALSE)
    ct <- summary(mod)$coeftable
    nome_coef <- grep(endo, rownames(ct), value = TRUE)[1]
    cat(sprintf("%-20s : coef = %8.4f | p-val = %8.4f\n", out, ct[nome_coef, 1], ct[nome_coef, 4]))
  })
}
