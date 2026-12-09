# ==============================================================================
# ETAPA 06 - AMC 1920: UNIFICAÇÃO DA BASE COMPLETA INTEGRADA
# Projeto: Ferrovias Nordeste - Robustez MAUP (AMC 1920-2010)
# Saídas: base_completa_integrada_buffer_1920.rds / .csv
# ==============================================================================

library(dplyr)
library(tidyr)
library(readr)
library(sf)

cat("=== ETAPA 6: Integrando Todas as Bases para AMC 1920 ===\n")

dir_dados <- "01-dados/processados/amc_1920"

# 1. Carregar componentes
cat("  • Carregando base de tratamento (buffers 5km)...\n")
base_buffers <- readRDS(file.path(dir_dados, "base_densidade_buffer_1920.rds"))

cat("  • Carregando distâncias contínuas...\n")
base_dist <- readRDS(file.path(dir_dados, "base_distancia_continua_1920.rds")) |>
  select(-any_of(c("state_abbr", "area_amc_km2")))

cat("  • Carregando controles ambientais...\n")
controles <- readRDS(file.path(dir_dados, "controles_ambientais_unificados_1920.rds")) |>
  select(-any_of(c("state_abbr", "area_amc_km2")))

cat("  • Carregando outcomes de desenvolvimento e Censo 1920...\n")
outcomes <- readRDS(file.path(dir_dados, "outcomes_amc_1920_wide.rds"))

# 2. Integração Limpa via left_join
cat("  • Realizando merge integrado...\n")
base_unificada <- base_buffers |>
  left_join(base_dist, by = "code_amc") |>
  left_join(controles, by = "code_amc") |>
  left_join(outcomes, by = "code_amc")

# 3. Remover possíveis colunas duplicadas
if (any(duplicated(colnames(base_unificada)))) {
  col_dup <- colnames(base_unificada)[duplicated(colnames(base_unificada))]
  cat("  ⚠️ Removendo colunas duplicadas:", paste(col_dup, collapse = ", "), "\n")
  base_unificada <- base_unificada[, !duplicated(colnames(base_unificada))]
}

# 4. Criar variáveis de log dos outcomes principais para análise econométrica
base_unificada <- base_unificada |>
  mutate(
    # Logs contemporâneos / longo prazo
    ln_pib_2010         = log(pib_2010),
    ln_pib_2003         = log(pib_2003),
    ln_pib_2000         = log(pib_2000),
    ln_pib_1996         = log(pib_1996),
    ln_pib_1985         = log(pib_1985),
    ln_pib_1970         = log(pib_1970),
    ln_pib_1950         = log(pib_1949), # 1949 é o censo econômico de 1950
    ln_pib_1920         = log(pib_1920),
    
    ln_pop_total_2022   = log(pop_total_2022),
    ln_pop_total_2010   = log(pop_total_2010),
    ln_pop_total_2000   = log(pop_total_2000),
    ln_pop_total_1970   = log(pop_total_1970),
    ln_pop_total_1950   = log(pop_total_1950),
    ln_pop_total_1940   = log(pop_total_1940),
    
    ln_pib_per_capita_2010 = log(pib_per_capita_2010),
    ln_pib_per_capita_1950 = log(pib_per_capita_1950),
    
    # Logs do Censo 1920
    ln_sabem_15a_1920       = log(sabem_15a + 1),
    ln_popu_1920            = log(popu_1920 + 1),
    ln_estabelecimentos_1920= log(numeroestabelecimento + 1),
    ln_commaquinas_1920     = log(commaquinas + 1),
    ln_fabeofi_1920         = log(fabeofi + 1),
    ln_casaneg_1920         = log(casaneg + 1)
  )

cat(sprintf("\n✓ Base Integrada gerada com sucesso: %d linhas × %d colunas!\n",
            nrow(base_unificada), ncol(base_unificada)))

# 5. Validação de Variáveis-Chave do Modelo
cat("\n--- Checagem de Variáveis-Chave ---\n")
vars_essenciais <- c(
  "code_amc", "state_abbr", "area_amc_km2",
  "densidade_buffer_real_1950", "densidade_buffer_sintetica_1950",
  "densidade_buffer_real_1920", "densidade_buffer_sintetica_1920",
  "bio_1", "bio_12", "bio_15",
  "dist_rio_km", "densidade_hidro_km_km2",
  "pct_solo_latossolos", "pct_solo_neossolos",
  "altitude_media_m", "declividade_media", "semiarido",
  "pib_2010", "pop_total_2010", "ln_pib_2010", "ln_pop_total_2010"
)

faltantes <- setdiff(vars_essenciais, colnames(base_unificada))
if (length(faltantes) > 0) {
  stop(sprintf("ERRO: Variáveis essenciais ausentes: %s", paste(faltantes, collapse = ", ")))
} else {
  cat("  ✓ Todas as variáveis essenciais para a regressão estão presentes!\n")
}

# 6. Salvar Arquivos Finais
arq_rds <- file.path(dir_dados, "base_completa_integrada_buffer_1920.rds")
arq_csv <- file.path(dir_dados, "base_completa_integrada_buffer_1920.csv")

saveRDS(base_unificada, arq_rds)
write_csv(base_unificada, arq_csv)

cat("  ✓ RDS Salvo:", arq_rds, "\n")
cat("  ✓ CSV Salvo:", arq_csv, "\n")
cat("\n=== ETAPA 6 CONCLUÍDA COM SUCESSO! ===\n")
