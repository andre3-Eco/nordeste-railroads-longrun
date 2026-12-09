library(fixest)
library(dplyr)
library(readr)

b20 <- readRDS("01-dados/processados/amc_1920/base_completa_integrada_buffer_1920.rds")
pontas20 <- read_csv("01-dados/processados/amc_1920/painel_amcs_pontas_ano_a_ano_1920.csv", show_col_types = FALSE)
p20 <- unique(pontas20$code_amc[pontas20$ano_corte == 1920])

df <- b20 |> filter(!code_amc %in% p20)
ctrls <- "bio_1 + bio_12 + bio_15 + dist_rio_km + densidade_hidro_km_km2 + pct_solo_latossolos + pct_solo_neossolos"

vars <- c(
  "taxa_alfab_15a_1920",
  "ln_fabeofi_1920",
  "ln_commaquinas_1920",
  "ln_estabelecimentos_1920",
  "ln_casaneg_1920",
  "prop_estab_maquinas_1920",
  "fabricas_oficinas_pc_1920"
)

cat("=== MECANISMOS CONTEMPORÂNEOS: 2SLS NO CENSO DE 1920 (AMC 1920) ===\n")
res_list <- list()

for (v in vars) {
  fmla <- as.formula(paste0(v, " ~ ", ctrls, " | state_abbr | densidade_buffer_real_1920 ~ densidade_buffer_sintetica_1920"))
  fit <- feols(fmla, data = df, vcov = "hetero")
  cf <- coef(fit)["fit_densidade_buffer_real_1920"]
  se_val <- se(fit)["fit_densidade_buffer_real_1920"]
  pv <- pvalue(fit)["fit_densidade_buffer_real_1920"]
  cat(sprintf("%-28s: Coef = %8.3f (SE = %6.3f, p = %.4f, N = %d)\n", v, cf, se_val, pv, nobs(fit)))
  res_list[[v]] <- tibble(
    variavel = v,
    iv_coef = cf,
    iv_se = se_val,
    iv_pval = pv,
    n_obs = nobs(fit)
  )
}

tabela_mec <- bind_rows(res_list)
write_csv(tabela_mec, "03-resultados/csv/tabela_mecanismos_censo1920_amc1920.csv")
cat("✓ Salvo em 03-resultados/csv/tabela_mecanismos_censo1920_amc1920.csv\n")
