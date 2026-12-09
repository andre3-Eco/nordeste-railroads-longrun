# ==============================================================================
# ETAPA 03 - AMC 1920: IDENTIFICAÇÃO CRONOLÓGICA DAS AMCs NAS PONTAS (TERMINAIS)
# Projeto: Ferrovias Nordeste - Robustez MAUP (AMC 1920-2010)
# Saída: painel_amcs_pontas_ano_a_ano_1920.csv
# ==============================================================================

library(sf)
library(dplyr)
library(tidyr)
library(readr)

sf_use_s2(FALSE)

cat("=== ETAPA 3: Identificando Terminais/Pontas das Ferrovias para AMC 1920 ===\n")

dir_dados <- "01-dados/processados/amc_1920"

# 1. Carregar Geometrias
amcs_ne_utm <- readRDS(file.path(dir_dados, "amcs_geometria_1920_utm.rds"))
ferrovias_reais <- st_read("05-geometrias/ferrovias_cronologicas.gpkg", quiet = TRUE)

crs_utm <- 31984
ferro_reais_utm <- st_transform(ferrovias_reais, crs = crs_utm)

snap_tol <- 50 # Tolerância de 50 metros

anos_expansao <- sort(unique(na.omit(ferro_reais_utm$ano_inaug)))
cat(sprintf("Processando %d anos de expansão ferroviária para identificar pontas...\n", length(anos_expansao)))

lista_pontas_ano <- list()

for (ano_atual in anos_expansao) {
  rede_ano <- ferro_reais_utm |> filter(ano_inaug <= ano_atual)
  
  if (nrow(rede_ano) == 0) next
  
  terminais_df <- rede_ano |>
    arrange(id, cod_part) |>
    group_by(id, Nome) |>
    group_modify(~ {
      pts_list <- lapply(seq_len(nrow(.x)), function(i) {
        coords <- st_coordinates(st_geometry(.x[i, ]))[, 1:2]
        rbind(coords[1, ], coords[nrow(coords), ])
      })
      todos <- as.data.frame(do.call(rbind, pts_list))
      names(todos) <- c("X", "Y")
      
      todos$Xr <- round(todos$X / snap_tol) * snap_tol
      todos$Yr <- round(todos$Y / snap_tol) * snap_tol
      
      terminais <- todos |>
        dplyr::count(Xr, Yr) |>
        dplyr::filter(n == 1) |>
        dplyr::left_join(
          todos |> dplyr::distinct(Xr, Yr, .keep_all = TRUE) |> dplyr::select(Xr, Yr, X, Y),
          by = c("Xr", "Yr")
        )
      return(terminais)
    }) |>
    ungroup()
  
  if (nrow(terminais_df) == 0) next
  
  terminais_sf <- terminais_df |>
    st_as_sf(coords = c("X", "Y"), crs = crs_utm)
  
  pontas_com_amc <- suppressWarnings(st_join(terminais_sf, amcs_ne_utm, join = st_intersects)) |>
    filter(!is.na(code_amc))
  
  if (nrow(pontas_com_amc) > 0) {
    res_ano <- pontas_com_amc |>
      st_drop_geometry() |>
      select(id_ferrovia = id, nome_ferrovia = Nome, code_amc, state_abbr) |>
      mutate(ano_corte = ano_atual) |>
      distinct()
    
    lista_pontas_ano[[as.character(ano_atual)]] <- res_ano
  }
}

painel_pontas <- bind_rows(lista_pontas_ano) |>
  arrange(code_amc, ano_corte)

cat(sprintf("✓ Painel de pontas gerado: %d observações (AMC × ano)\n", nrow(painel_pontas)))

arq_saida <- file.path(dir_dados, "painel_amcs_pontas_ano_a_ano_1920.csv")
write_csv(painel_pontas, arq_saida)
cat("✓ Arquivo salvo:", arq_saida, "\n")
