# ==============================================================================
# Script: calculo_agregado_total.R
# Objetivo: Calcular o efeito agregado (em R$) de toda a infraestrutura
# ==============================================================================

library(tidyverse)

data.wd <- if (dir.exists("01-dados")) getwd() else normalizePath(file.path(getwd(), "..", ".."))
setwd(data.wd)

cat("Calculando efeito agregado...\n")
base <- readRDS("01-dados/processados/base_completa_integrada_buffer.rds")
res_baseline <- read_csv("03-resultados/csv/second_stage_buffer_density_sem_pontas_baseline.csv", show_col_types = FALSE)

# 1. Encontrar coluna de área
cols <- names(base)
col_area <- cols[grepl("(?i)area", cols)][1]
if(is.na(col_area)) {
  base$area_estimada <- 1195.0
  col_area <- "area_estimada"
}

# 2. Parâmetros Gerais
taxa_desconto <- 0.08
anos_projecao <- 30

# Função para calcular agregado
calcular_agregado <- function(ano_ref, pib_ref_col) {
  
  # Buscar coeficiente de longo prazo (PIB 2010)
  resultado <- res_baseline |> 
    filter(ano == ano_ref, tipo_outcome == "persistencia", grepl("pib_2010", outcome_var)) |> 
    head(1)
  
  if(nrow(resultado) == 0) return(NULL)
  
  beta <- resultado$coeficiente
  col_densidade <- paste0("densidade_buffer_real_", ano_ref)
  
  # Estimar a extensão em km de cada município: Extensão = Densidade * Área
  base_calc <- base |>
    filter(!is.na(.data[[col_densidade]]), .data[[col_densidade]] > 0) |>
    mutate(
      extensao_km = .data[[col_densidade]] * .data[[col_area]]
    )
  
  extensao_total_km <- sum(base_calc$extensao_km, na.rm = TRUE)
  area_media <- mean(base[[col_area]], na.rm = TRUE)
  
  # Impacto por km
  perc_km <- beta / area_media
  
  # PIB Total de todos os municípios da base (Tamanho da economia agregada)
  # Usaremos o PIB de 2010 real agregado
  pib_total_ne_2010 <- sum(base$pib_2010, na.rm = TRUE)
  
  # Ganho Anual Total (Se cada km aumenta a economia, a rede total aumentou X%)
  # Forma mais correta: Aumento total no PIB = (beta * densidade média) -> Não.
  # Forma macro: (Ganho R$ por km) * Extensão Total
  
  pib_medio_2010 <- mean(base$pib_2010, na.rm = TRUE)
  ganho_anual_por_km <- perc_km * pib_medio_2010
  vpl_por_km <- sum(ganho_anual_por_km / (1 + taxa_desconto)^(1:anos_projecao))
  
  # Agregação
  ganho_anual_total_rede <- ganho_anual_por_km * extensao_total_km
  vpl_total_rede <- vpl_por_km * extensao_total_km
  
  return(list(
    ano = ano_ref,
    extensao_total = extensao_total_km,
    ganho_anual = ganho_anual_total_rede,
    vpl_total = vpl_total_rede
  ))
}

# 3. Rodar para 1920 e 1950
res_1920 <- calcular_agregado(1920, "pib_2010")
res_1950 <- calcular_agregado(1950, "pib_2010")

cat("\n============================================================\n")
cat("EFEITO AGREGADO DA REDE FERROVIÁRIA NORDESTINA (VALORES TOTAIS)\n")
cat("============================================================\n")
if(!is.null(res_1920)) {
  cat(sprintf("REDE DE %d:\n", res_1920$ano))
  cat(sprintf("-> Extensão Total Estimada na Amostra: %.0f km\n", res_1920$extensao_total))
  cat(sprintf("-> Geração Anual de Riqueza para a Região: %.0f (em unidades de PIB)\n", res_1920$ganho_anual))
  cat(sprintf("-> VPL TOTAL GERADO PELA REDE (30 anos): %.0f\n\n", res_1920$vpl_total))
}

if(!is.null(res_1950)) {
  cat(sprintf("REDE DE %d (Auge da Transformação):\n", res_1950$ano))
  cat(sprintf("-> Extensão Total Estimada na Amostra: %.0f km\n", res_1950$extensao_total))
  cat(sprintf("-> Geração Anual de Riqueza para a Região: %.0f (em unidades de PIB)\n", res_1950$ganho_anual))
  cat(sprintf("-> VPL TOTAL GERADO PELA REDE (30 anos): %.0f\n", res_1950$vpl_total))
}
cat("============================================================\n")
