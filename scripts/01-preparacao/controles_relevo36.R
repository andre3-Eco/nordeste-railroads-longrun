# ==============================================================================
# Etapa 36
# CRIAR CONTROLES TOPOGRÁFICOS / RELEVO
# Gera controles de Altitude Média, Rugosidade (TRI) e Declividade (Slope)
# para as AMCs do Nordeste.
# ==============================================================================

# Instalar pacotes se necessário
pacotes <- c("sf", "terra", "elevatr", "dplyr", "readr")
for (p in pacotes) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}

library(sf)
library(terra)
library(elevatr)
library(dplyr)
library(readr)

if (!exists("data.wd")) {
  data.wd <- "C:/Users/André Elias/Documents/Pesquisa (Ferrovias)"
}
setwd(data.wd)

cat("1. Carregando geometrias das AMCs...\n")
amcs_ne <- readRDS("01-dados/processados/amcs_geometria.rds")

# Para garantir compatibilidade com elevatr, passamos para WGS84
amcs_ne_wgs84 <- st_transform(amcs_ne, 4326)

cat("2. Baixando dados de elevação (SRTM via AWS) para o Nordeste...\n")
# z = 5 ou 6 oferece uma resolução razoável (1~2km) sem explodir a memória do PC
elev_ras <- get_elev_raster(locations = amcs_ne_wgs84, z = 6, clip = "locations")
dem <- rast(elev_ras) # converter para o formato rápido do pacote 'terra'

cat("3. Calculando índices topográficos...\n")
# Altitude
names(dem) <- "altitude_m"
# Declividade em graus
slope <- terrain(dem, v = "slope", unit = "degrees")
names(slope) <- "declividade_graus"
# Terrain Ruggedness Index (Rugosidade)
tri <- terrain(dem, v = "TRI")
names(tri) <- "rugosidade_tri"

# Empilhar os três rasters
topo_stack <- c(dem, slope, tri)

cat("4. Extraindo médias para cada AMC...\n")
# A extração faz a média dos pixels que caem dentro de cada AMC
amc_terra <- vect(amcs_ne_wgs84)
extraidos <- terra::extract(topo_stack, amc_terra, fun = mean, na.rm = TRUE)

# Associar de volta aos códigos AMC
controles_relevo <- amcs_ne |>
  st_drop_geometry() |>
  select(code_amc) |>
  mutate(
    altitude_media_m  = extraidos$altitude_m,
    declividade_media = extraidos$declividade_graus,
    rugosidade_media  = extraidos$rugosidade_tri
  )

# Lidar com eventuais NAs (AMCs muito pequenas podem não sobrepor o centro do pixel no nível z=6)
controles_relevo <- controles_relevo |>
  mutate(across(c(altitude_media_m, declividade_media, rugosidade_media), 
                ~ ifelse(is.na(.), mean(., na.rm = TRUE), .)))

cat("5. Salvando dados...\n")
saveRDS(controles_relevo, "01-dados/processados/controles_relevo_amcs_nordeste.rds")
write_csv(controles_relevo, "01-dados/processados/controles_relevo_amcs_nordeste.csv")

cat("✅ Controles de relevo gerados com sucesso!\n")
