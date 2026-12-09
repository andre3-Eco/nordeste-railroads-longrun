# ==============================================================================
# RECRIAÇÃO DOS MAPAS DE EVOLUÇÃO DA REDE (1880, 1900, 1920, 1940, 1970, 2000)
# Com legenda redimensionada
# ==============================================================================

library(sf)
library(ggplot2)
library(dplyr)

if (!exists("data.wd")) {
  data.wd <- normalizePath(getwd())
}
setwd(data.wd)

# -------------------- 1. CARREGAR DADOS --------------------
crs_projeto <- 31984

amcs_ne <- readRDS("01-dados/processados/amcs_geometria.rds") |> 
  st_transform(crs_projeto)

fronteira_ne <- st_union(amcs_ne)

ferrovias_reais <- st_read("05-geometrias/ferrovias_cronologicas.gpkg", quiet = TRUE) |> 
  st_transform(crs_projeto)

ferrovias_sinteticas <- st_read("05-geometrias/Rotas_LCP_OD_Real.gpkg", quiet = TRUE) |> 
  st_transform(crs_projeto)

anos <- c(1880, 1900, 1920, 1940, 1970, 2000)

dir.create("03-resultados/mapas", showWarnings = FALSE, recursive = TRUE)

for (ano in anos) {
  
  # Filtra as linhas para o ano correspondente
  real_ano <- ferrovias_reais |> filter(ano_inaug <= ano)
  sint_ano <- ferrovias_sinteticas |> filter(ano_inaug <= ano)
  
  p <- ggplot() +
    geom_sf(data = amcs_ne, fill = "#fcfcfc", color = "#eaeaea", linewidth = 0.1) +
    geom_sf(data = fronteira_ne, fill = NA, color = "black", linewidth = 0.5) +
    
    geom_sf(data = sint_ano, aes(color = "Sintética (Instrumento)", linetype = "Sintética (Instrumento)"), linewidth = 0.8) +
    geom_sf(data = real_ano, aes(color = "Real (Tratamento)", linetype = "Real (Tratamento)"), linewidth = 0.8) +
    
    scale_color_manual(
      name = "Rede Ferroviária",
      values = c("Real (Tratamento)" = "#08519c", "Sintética (Instrumento)" = "#cb181d")
    ) +
    scale_linetype_manual(
      name = "Rede Ferroviária",
      values = c("Real (Tratamento)" = "solid", "Sintética (Instrumento)" = "dashed")
    ) +
    
    theme_void() +
    labs(
      title = sprintf("Expansão Ferroviária no Nordeste até %d", ano),
      subtitle = "Comparação entre o traçado real e a linha de menor custo (LCP)",
      caption = "Elaboração própria."
    ) +
    theme(
      legend.position = "bottom",
      legend.title = element_text(face = "bold", size = 16),
      legend.text = element_text(size = 14),
      plot.title = element_text(face = "bold", size = 18, hjust = 0.5),
      plot.subtitle = element_text(color = "grey40", size = 14, hjust = 0.5),
      legend.key.width = unit(2, "cm"),
      plot.caption = element_text(size = 12, color = "black", hjust = 0.95),
      plot.margin = margin(10, 10, 10, 10)
    )
  
  arquivo_mapa <- sprintf("03-resultados/mapas/Evolucao_Rede_%d.png", ano)
  ggsave(arquivo_mapa, plot = p, width = 10, height = 10, dpi = 300, bg = "white")
  cat(sprintf("Mapa salvo: %s\n", arquivo_mapa))
}
