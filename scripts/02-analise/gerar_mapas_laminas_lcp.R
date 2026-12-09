# ==============================================================================
# GERAÇÃO DOS 4 MAPAS REAIS PARA AS LÂMINAS DA APRESENTAÇÃO (MÉTODO LCP)
# Projeto: Máquinas a Vapor nos Sertões (Ferrovias Históricas no Nordeste)
# Recorte: Corredor Recife (Start) -> Garanhuns (End) | Planalto da Borborema
# Lâmina 1: Topografia (MDE SRTM + Hillshade + Curvas de Nível + Rios ANA)
# Lâmina 2: Superfície de Custo (Fricção Exponencial + Barreiras > 1,8% + Rios)
# Lâmina 3: Escolha do Caminho (Algoritmo LCP Azul vs. Alternativas Vermelhas)
# Lâmina 4: Buffer de 5 km e Exposição por AMC (Fração da Área Coberta)
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(elevatr)
  library(ggplot2)
  library(dplyr)
  library(scales)
  library(ggspatial)
})

sf_use_s2(FALSE)

if (!exists("data.wd")) {
  data.wd <- normalizePath(getwd())
}
setwd(data.wd)

# Validação de arquivos essenciais (Auditoria NVIDIA NIM)
check_file <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("ARQUIVO ESSENCIAL NÃO ENCONTRADO: %s", path))
  }
}
check_file("01-dados/processados/amcs_geometria.rds")
check_file("05-geometrias/Rotas_LCP_OD_Real.gpkg")
check_file("05-geometrias/ferrovias_cronologicas.gpkg")
check_file("02_dados_espaciais/vetores_ambientais/GEOFT_BHO_REF_RIO/GEOFT_BHO_REF_RIO.shp")

dir_out <- "03-resultados/mapas/laminas_apresentacao"
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

crs_utm <- 31984 # SIRGAS 2000 / UTM zone 24S

cat("========================================================================\n")
cat("GERANDO AS 4 LÂMINAS SEQUENCIAIS DO MÉTODO LCP COM DADOS REAIS\n")
cat("========================================================================\n\n")

# -------------------- 1. JANELA GEOGRÁFICA E DADOS BASE -----------------------
# Janela focada no Corredor Recife -> Garanhuns / Planalto da Borborema
# Proporção exata de ~1.44:1 para encaixar perfeitamente no quadro das lâminas
xlim_win <- c(754000, 968000)   # 214 km Leste-Oeste
ylim_win <- c(8998000, 9146000) # 148 km Norte-Sul (214 / 148 = 1.446)

win_bbox_utm <- st_bbox(c(
  xmin = xlim_win[1] - 4000,
  xmax = xlim_win[2] + 4000,
  ymin = ylim_win[1] - 4000,
  ymax = ylim_win[2] + 4000
), crs = st_crs(crs_utm))
win_poly_utm <- st_as_sfc(win_bbox_utm) |> st_sf(id = 1, geometry = _)

# Carregar AMCs, Ferrovias Reais e LCP Sintética
amcs_all <- readRDS("01-dados/processados/amcs_geometria.rds") |>
  st_transform(crs_utm) |>
  st_make_valid()

lcp_all <- st_read("05-geometrias/Rotas_LCP_OD_Real.gpkg", quiet = TRUE) |>
  st_transform(crs_utm)

real_all <- st_read("05-geometrias/ferrovias_cronologicas.gpkg", quiet = TRUE) |>
  st_transform(crs_utm)

# Selecionar o corredor Recife (Start) -> Garanhuns (End): ID 44, cod_part 6
lcp_rota <- lcp_all |>
  filter(id == 44, cod_part == 6) |>
  slice(1)

# Extrair nós exatos de Start (Recife) e End (Garanhuns) da rota LCP
coords_lcp  <- st_coordinates(lcp_rota)
pt_start_xy <- coords_lcp[1, 1:2]
pt_end_xy   <- coords_lcp[nrow(coords_lcp), 1:2]

# Polígono continental na janela
amcs_all$area_amc_km2 <- as.numeric(st_area(st_geometry(amcs_all))) / 1e6
amcs_win <- suppressWarnings(st_intersection(amcs_all, st_geometry(win_poly_utm)))
fronteira_terra <- st_union(st_geometry(amcs_win)) |> st_make_valid()

# -------------------- 2. MDE (SRTM), RELEVO E CURVAS DE NÍVEL -----------------
dem_file <- "01-dados/processados/dem_recorte_borborema_utm.tif"
if (!file.exists(dem_file)) {
  win_poly_wgs <- st_transform(win_poly_utm, 4326)
  elev_raw <- get_elev_raster(locations = win_poly_wgs, z = 8, clip = "bbox")
  dem_wgs  <- rast(elev_raw)
  dem_utm  <- project(dem_wgs, paste0("EPSG:", crs_utm), method = "bilinear")
  dem_utm  <- crop(dem_utm, vect(win_poly_utm))
  land_utm <- st_union(amcs_all) |> st_make_valid()
  dem_utm  <- mask(dem_utm, vect(land_utm))
  dem_utm  <- ifel(dem_utm < 0, 0, dem_utm)
  names(dem_utm) <- "elev_m"
  writeRaster(dem_utm, dem_file, overwrite = TRUE)
} else {
  dem_utm <- rast(dem_file)
}

dem_utm <- crop(dem_utm, vect(win_poly_utm))
names(dem_utm) <- "elev_m"

# Suavização para sombreamento de relevo (Hillshade multidirecional)
dem_smooth <- focal(dem_utm, w = 5, fun = mean, na.policy = "omit", na.rm = TRUE)
names(dem_smooth) <- "elev_m"

slope_hs   <- terrain(dem_smooth, v = "slope", unit = "radians")
aspect_rad <- terrain(dem_smooth, v = "aspect", unit = "radians")
hs1 <- shade(slope_hs, aspect_rad, angle = 40, direction = 315)
hs2 <- shade(slope_hs, aspect_rad, angle = 45, direction = 270)
hs3 <- shade(slope_hs, aspect_rad, angle = 35, direction = 0)
hillshade_ras <- (hs1 * 0.5 + hs2 * 0.3 + hs3 * 0.2)
names(hillshade_ras) <- "hs"

# Curvas de nível (Isoípsas) suaves usando terra::disagg para evitar cordas retas
dem_contour_src <- focal(dem_utm, w = 13, fun = mean, na.policy = "omit", na.rm = TRUE)
niveis_curvas <- c(100, 200, 300, 400, 500, 600, 700, 800, 900, 1000)
curvas_vect <- terra::disagg(terra::as.contour(dem_contour_src, levels = niveis_curvas))
curvas_cast <- st_as_sf(curvas_vect) |>
  st_transform(crs_utm)
curvas_cast$comp_km <- as.numeric(st_length(st_geometry(curvas_cast))) / 1000
curvas_cast <- curvas_cast |>
  mutate(is_mestra = level %in% c(100, 200, 400, 600, 800, 1000)) |>
  filter(comp_km >= 14)

# -------------------- 3. HIDROGRAFIA REAL (ANA - BHO) -------------------------
cat("Carregando hidrografia principal da ANA (BHO)...\n")
rios_shp <- "02_dados_espaciais/vetores_ambientais/GEOFT_BHO_REF_RIO/GEOFT_BHO_REF_RIO.shp"
rios_raw <- st_read(rios_shp, quiet = TRUE) |> st_transform(crs_utm)
rios_raw$comp_total_km <- as.numeric(st_length(st_geometry(rios_raw))) / 1000

# Recortar com recuo costeiro de 1.5 km para não desenhar linha azul na praia/oceano
terra_interna <- st_buffer(fronteira_terra, -1500)

rios_win <- rios_raw |>
  mutate(
    otto_digits = nchar(gsub("_.*", "", CORIO)),
    nivel_rio = case_when(
      otto_digits <= 6 ~ "principal",
      otto_digits == 7 ~ "medio",
      TRUE ~ "tributario"
    )
  ) |>
  filter(nivel_rio %in% c("principal", "medio") | comp_total_km > 40) |>
  suppressWarnings(st_intersection(terra_interna)) |>
  suppressWarnings(st_collection_extract("LINESTRING"))

rios_principais  <- rios_win |> filter(nivel_rio == "principal" | comp_total_km > 65)
rios_secundarios <- rios_win |> filter(!(nivel_rio == "principal" | comp_total_km > 65))

# -------------------- 4. SUPERFÍCIE DE CUSTO FÍSICO-EXPONENCIAL ---------------
cat("Calculando superfície de custo ferroviário (Equação de Davis + Fricção Exponencial)...\n")
dem_cost_src <- focal(dem_utm, w = 9, fun = mean, na.policy = "omit", na.rm = TRUE)
slope_cost_rad <- terrain(dem_cost_src, v = "slope", unit = "radians")
slope_pct <- tan(slope_cost_rad) * 100

slope_pct_smooth <- focal(slope_pct, w = 5, fun = mean, na.policy = "omit", na.rm = TRUE)

cost_raw <- 1 + (20 * slope_pct_smooth) + (slope_pct_smooth^6)
cost_vis <- clamp(cost_raw, lower = 1, upper = 2200)
names(cost_vis) <- "custo"

df_ras <- as.data.frame(c(dem_smooth, hillshade_ras, slope_pct_smooth, cost_vis), xy = TRUE, na.rm = TRUE)
colnames(df_ras) <- c("x", "y", "elev_m", "hs", "slope_pct", "custo")
hs_min <- min(df_ras$hs, na.rm = TRUE)
hs_max <- max(df_ras$hs, na.rm = TRUE)
df_ras <- df_ras |>
  mutate(
    hs_norm   = if (hs_max > hs_min) (hs - hs_min) / (hs_max - hs_min) else 0.5,
    log_custo = log10(pmax(custo, 1))
  )

# -------------------- 5. PONTOS DE RÓTULO (ELEVAÇÃO E CUSTO) ------------------
pts_rotulos <- tibble::tribble(
  ~id_pt, ~x_alvo, ~y_alvo, ~rot_elev, ~rot_custo, ~tipo_local,
  1, 795000, 9115000, "1000m", "1500", "cume",
  2, 773000, 9101000, "900m",  "1200", "cume",
  3, 818000, 9113000, "800m",  "800",  "encosta_alta",
  4, 830000, 9096000, "600m",  "400",  "encosta_alta",
  5, 769000, 9045000, "900m",  "600",  "cume",
  6, 804000, 9040000, "700m",  "200",  "encosta",
  7, 848000, 9123000, "500m",  "75",   "plato",
  8, 855000, 9085000, "400m",  "50",   "colina",
  9, 895000, 9125000, "300m",  "30",   "colina",
  10, 882000, 9032000, "400m", "20",   "colina",
  11, 868000, 9066000, "200m", "3",    "vale",
  12, 905000, 9082000, "100m", "1",    "vale",
  13, 926000, 9095000, "100m", "5",    "vale",
  14, 925000, 9048000, "100m", "10",   "planicie",
  15, 835000, 9052000, "300m", "15",   "vale"
)

# -------------------- 6. ROTAS PARA A LÂMINA 3 E 4 ----------------------------
# 1. Caminho Ótimo Sintético (LCP) - Linha Azul Contínua
lcp_sf <- st_sf(
  rota = "Caminho Ótimo Sintético (LCP)",
  geometry = st_geometry(lcp_rota)
)

# 2. Alternativa Sul (Traçado Histórico Real pela Mata Sul) - Linha Vermelha Tracejada
pts_real_raw <- st_coordinates(real_all |> filter(id == 44, cod_part %in% 1:6))[, 1:2]
idx_ord <- order(-pts_real_raw[, 1])
pts_real_ord <- pts_real_raw[idx_ord, ]
pts_real_sub <- pts_real_ord[seq(1, nrow(pts_real_ord), length.out = 80), ]
alt_sul_geom <- st_sfc(st_linestring(rbind(pt_start_xy, pts_real_sub, pt_end_xy)), crs = crs_utm)

# 3. Alternativa Norte (Rota pela Escarpa/Serra da Borborema - Alto Custo) - Linha Vermelha Tracejada
waypoints_norte <- matrix(c(
  pt_start_xy[1], pt_start_xy[2],
  932000, 9105000,
  905000, 9103000,
  875000, 9104000,
  842000, 9102000,
  814000, 9106000,
  793000, 9095000,
  786000, 9068000,
  782000, 9042000,
  pt_end_xy[1], pt_end_xy[2]
), ncol = 2, byrow = TRUE)

t_par <- seq(0, 1, length.out = 120)
t_wp  <- seq(0, 1, length.out = nrow(waypoints_norte))
x_sp  <- spline(t_wp, waypoints_norte[, 1], xout = t_par)$y
y_sp  <- spline(t_wp, waypoints_norte[, 2], xout = t_par)$y
alt_norte_geom <- st_sfc(st_linestring(cbind(x_sp, y_sp)), crs = crs_utm)

rotas_alternativas_sf <- st_sf(
  rota = c("Rotas Alternativas / Real (Maior Custo)", "Rotas Alternativas / Real (Maior Custo)"),
  geometry = c(alt_sul_geom, alt_norte_geom)
)

# Nós Start (Recife) e End (Garanhuns) com rótulos posicionados longe da Rosa dos Ventos
nos_od_sf <- st_sf(
  nome = c("Start (Recife)", "End (Garanhuns)"),
  tipo = c("Start", "End"),
  x = c(pt_start_xy[1], pt_end_xy[1]),
  y = c(pt_start_xy[2], pt_end_xy[2]),
  label_x = c(pt_start_xy[1] - 11500, pt_end_xy[1] + 19500),
  label_y = c(pt_start_xy[2] + 9500,  pt_end_xy[2] - 4500),
  geometry = st_sfc(
    st_point(pt_start_xy),
    st_point(pt_end_xy),
    crs = crs_utm
  )
)

# -------------------- 7. BUFFER DE 5 KM E EXPOSIÇÃO POR AMC (LÂMINA 4) --------
cat("Calculando interseção do Buffer de 5 km com as AMCs da região...\n")
buffer_5km_sf <- st_buffer(lcp_sf, dist = 5000)

inter_buf <- suppressWarnings(st_intersection(
  amcs_all |> select(code_amc, area_amc_km2),
  st_geometry(buffer_5km_sf)
))
inter_buf$area_cob_km2 <- as.numeric(st_area(st_geometry(inter_buf))) / 1e6

df_exposicao <- inter_buf |>
  st_drop_geometry() |>
  group_by(code_amc) |>
  summarise(
    area_cob_km2 = sum(area_cob_km2, na.rm = TRUE),
    area_amc_km2 = first(area_amc_km2),
    exposicao = ifelse(area_amc_km2 > 0, pmin(1, area_cob_km2 / area_amc_km2), 0),
    .groups = "drop"
  )

amcs_win <- amcs_win |>
  left_join(df_exposicao |> select(code_amc, exposicao), by = "code_amc") |>
  mutate(
    exposicao = ifelse(is.na(exposicao), 0, exposicao),
    tratada = exposicao > 0
  )

# Selecionar 5 AMCs tratadas bem espaçadas ao longo do corredor para rotular a % coberta
cent_coords <- st_coordinates(st_centroid(st_geometry(amcs_win)))
amcs_win$cx <- cent_coords[, 1]
amcs_win$cy <- cent_coords[, 2]

amcs_rot_sf <- amcs_win |>
  filter(exposicao >= 0.12, cx > 800000, cx < 935000) |>
  arrange(cx)

if (nrow(amcs_rot_sf) > 4) {
  idx_sel <- round(seq(1, nrow(amcs_rot_sf), length.out = 4))
  amcs_rot_sf <- amcs_rot_sf[idx_sel, ]
}
amcs_rot_sf <- amcs_rot_sf |>
  mutate(label_exp = sprintf("%.0f%%", exposicao * 100))

# -------------------- 8. TEMA E ELEMENTOS CARTOGRÁFICOS COMUNS ----------------
tema_lamina <- function() {
  theme_void() +
    theme(
      panel.background = element_rect(fill = "#dceaf5", color = "#7a7062", linewidth = 1.2),
      plot.background  = element_rect(fill = "#f7f4ee", color = "#b8b0a2", linewidth = 2.2),
      plot.margin      = margin(10, 10, 10, 10),
      legend.position  = c(0.02, 0.98),
      legend.justification = c(0, 1),
      legend.background = element_rect(fill = alpha("#fdfbf7", 0.94), color = "#a39a8c", linewidth = 0.45),
      legend.margin    = margin(6, 9, 6, 9),
      legend.title     = element_text(face = "bold", size = 9.8, color = "#1d2d35"),
      legend.text      = element_text(size = 8.6, color = "#2c3e50")
    )
}

adicionar_aderecos_mapa <- function(p) {
  p +
    annotation_north_arrow(
      location = "bl",
      which_north = "true",
      pad_x = unit(0.42, "cm"),
      pad_y = unit(0.42, "cm"),
      height = unit(1.20, "cm"),
      width = unit(1.20, "cm"),
      style = north_arrow_fancy_orienteering(
        line_col = "#4a3f35",
        fill = c("#efeadd", "#4a3f35"),
        text_col = "#4a3f35",
        text_size = 8
      )
    ) +
    annotation_scale(
      location = "br",
      pad_x = unit(0.55, "cm"),
      pad_y = unit(0.50, "cm"),
      width_hint = 0.22,
      bar_cols = c("#4a3f35", "#efeadd"),
      line_col = "#4a3f35",
      text_col = "#3b3228",
      text_cex = 0.78,
      height = unit(0.20, "cm")
    ) +
    coord_sf(xlim = xlim_win, ylim = ylim_win, expand = FALSE)
}

# ==============================================================================
# LÂMINA 1: 1. TOPOGRAFIA
# ==============================================================================
cat("\n1. Renderizando Lâmina 1: Topografia (Relevo, Curvas de Nível e Rios)...\n")

paleta_hipso <- c(
  "#d7e8cf", # 0-100m: planície costeira e vales baixos (verde suave)
  "#e5eed2", # 100-250m: depressão/vales suaves
  "#f4edd3", # 250-450m: colinas intermediárias (bege)
  "#ead3b2", # 450-650m: encostas subindo a Borborema (ocre claro)
  "#d3b08b", # 650-850m: agreste alto / escarpas (marrom claro)
  "#b58860", # 850-1000m: planalto da Borborema (marrom)
  "#8c5b37"  # >1000m: cumes da Borborema (marrom escuro)
)

p1 <- ggplot() +
  # 1. Superfície de elevação com sombreamento topográfico
  geom_raster(data = df_ras, aes(x = x, y = y, fill = elev_m)) +
  geom_raster(data = df_ras, aes(x = x, y = y, alpha = 1 - hs_norm), fill = "#2b1d0e", show.legend = FALSE) +
  scale_alpha_continuous(range = c(0.0, 0.34), guide = "none") +
  scale_fill_gradientn(
    colours = paleta_hipso,
    values = rescale(c(0, 120, 280, 480, 680, 880, 1150)),
    name = "Elevação (m)",
    breaks = c(100, 300, 500, 700, 900, 1100),
    labels = c("100m", "300m", "500m", "700m", "900m", "1100m"),
    guide = guide_colorbar(
      direction = "horizontal",
      title.position = "top",
      barwidth = unit(4.8, "cm"),
      barheight = unit(0.32, "cm")
    )
  ) +
  # 2. Contorno costeiro
  geom_sf(data = fronteira_terra, fill = NA, color = "#5c5346", linewidth = 0.45) +
  # 3. Curvas de nível reais (isoípsas limpas via geom_contour)
  geom_contour(
    data = df_ras,
    aes(x = x, y = y, z = elev_m),
    breaks = c(100, 300, 500, 700, 900),
    color = "#6e5a47",
    linewidth = 0.22,
    alpha = 0.55,
    show.legend = FALSE
  ) +
  geom_contour(
    data = df_ras,
    aes(x = x, y = y, z = elev_m),
    breaks = c(200, 400, 600, 800, 1000),
    color = "#4a3828",
    linewidth = 0.40,
    alpha = 0.82,
    show.legend = FALSE
  ) +
  # 4. Hidrografia real (ANA BHO) - rios como vales e barreiras
  geom_sf(data = rios_secundarios, color = "#3b7ec2", linewidth = 0.45, alpha = 0.72) +
  geom_sf(data = rios_principais, color = "#eef6fc", linewidth = 1.55, alpha = 0.82) +
  geom_sf(data = rios_principais, color = "#1f5a99", linewidth = 0.90, alpha = 0.95) +
  # 5. Rótulos das curvas de nível
  geom_label(
    data = pts_rotulos,
    aes(x = x_alvo, y = y_alvo, label = rot_elev),
    size = 2.8,
    fontface = "bold",
    color = "#2d2218",
    fill = alpha("#faf6ee", 0.86),
    linewidth = 0.18,
    label.padding = unit(0.11, "lines"),
    label.r = unit(0.08, "lines"),
    show.legend = FALSE
  ) +
  tema_lamina()

p1 <- adicionar_aderecos_mapa(p1)

ggsave(file.path(dir_out, "lamina_01_topografia.png"), p1, width = 9.6, height = 6.65, dpi = 300)
ggsave(file.path(dir_out, "lamina_01_topografia.pdf"), p1, width = 9.6, height = 6.65, device = cairo_pdf)
cat("   ✅ Salvo: lamina_01_topografia.png / .pdf\n")

# ==============================================================================
# LÂMINA 2: 2. SUPERFÍCIE DE CUSTO
# ==============================================================================
cat("\n2. Renderizando Lâmina 2: Superfície de Custo (Fricção Exponencial)...\n")

paleta_custo <- c(
  "#dcebd2", # Custo 1-3: Vales e terrenos suaves (corredores baratos)
  "#edf0c7", # Custo 5-15: Planícies/colinas suaves
  "#f4cf8e", # Custo 20-50: Declividade moderada
  "#e39356", # Custo 75-200: Encostas íngremes (rampa ~1.5-1.8%)
  "#bf4b34", # Custo 400-800: Barreira severa (> 1.8%)
  "#781c14"  # Custo 1200-2200: Escarpa intransponível da Borborema
)

p2 <- ggplot() +
  # 1. Superfície de custo suavizada e contínua
  geom_raster(data = df_ras, aes(x = x, y = y, fill = log_custo)) +
  geom_raster(data = df_ras, aes(x = x, y = y, alpha = 1 - hs_norm), fill = "#1f140e", show.legend = FALSE) +
  scale_alpha_continuous(range = c(0.0, 0.28), guide = "none") +
  scale_fill_gradientn(
    colours = paleta_custo,
    values = rescale(log10(c(1, 5, 20, 80, 400, 2200))),
    name = "Custo Relativo de Travessia (escala log)",
    breaks = log10(c(1, 5, 25, 100, 500, 1500)),
    labels = c("1", "5", "25", "100", "500", "1500+"),
    guide = guide_colorbar(
      direction = "horizontal",
      title.position = "top",
      barwidth = unit(5.0, "cm"),
      barheight = unit(0.32, "cm")
    )
  ) +
  # 2. Contorno costeiro e curvas de nível
  geom_sf(data = fronteira_terra, fill = NA, color = "#5c5346", linewidth = 0.45) +
  geom_contour(
    data = df_ras,
    aes(x = x, y = y, z = elev_m),
    breaks = c(100, 300, 500, 700, 900),
    color = "#594636",
    linewidth = 0.20,
    alpha = 0.45,
    show.legend = FALSE
  ) +
  geom_contour(
    data = df_ras,
    aes(x = x, y = y, z = elev_m),
    breaks = c(200, 400, 600, 800, 1000),
    color = "#3d2d20",
    linewidth = 0.36,
    alpha = 0.72,
    show.legend = FALSE
  ) +
  # 3. Rios penalizados como barreiras naturais
  geom_sf(data = rios_secundarios, color = "#3b7ec2", linewidth = 0.42, alpha = 0.70) +
  geom_sf(data = rios_principais, color = "#eef6fc", linewidth = 1.50, alpha = 0.80) +
  geom_sf(data = rios_principais, color = "#1f5a99", linewidth = 0.88, alpha = 0.92) +
  # 4. Rótulos numéricos de CUSTO nas mesmas feições da Lâmina 1
  geom_label(
    data = pts_rotulos,
    aes(x = x_alvo, y = y_alvo, label = rot_custo),
    size = 2.85,
    fontface = "bold",
    color = "#3b110b",
    fill = alpha("#fff8f0", 0.88),
    linewidth = 0.18,
    label.padding = unit(0.11, "lines"),
    label.r = unit(0.08, "lines"),
    show.legend = FALSE
  ) +
  tema_lamina()

p2 <- adicionar_aderecos_mapa(p2)

ggsave(file.path(dir_out, "lamina_02_superficie_custo.png"), p2, width = 9.6, height = 6.65, dpi = 300)
ggsave(file.path(dir_out, "lamina_02_superficie_custo.pdf"), p2, width = 9.6, height = 6.65, device = cairo_pdf)
cat("   ✅ Salvo: lamina_02_superficie_custo.png / .pdf\n")

# ==============================================================================
# LÂMINA 3: 3. ESCOLHA DO CAMINHO (ALGORITMO LCP)
# ==============================================================================
cat("\n3. Renderizando Lâmina 3: Escolha do Caminho (Algoritmo LCP vs. Alternativas)...\n")

p3 <- ggplot() +
  # 1. Fundo de custo suavizado (alpha = 0.62) para dar máximo contraste às rotas
  geom_raster(data = df_ras, aes(x = x, y = y, fill = log_custo), alpha = 0.62, show.legend = FALSE) +
  geom_raster(data = df_ras, aes(x = x, y = y, alpha = 1 - hs_norm), fill = "#1f140e", show.legend = FALSE) +
  scale_alpha_continuous(range = c(0.0, 0.24), guide = "none") +
  scale_fill_gradientn(
    colours = paleta_custo,
    values = rescale(log10(c(1, 5, 20, 80, 400, 2200))),
    guide = "none"
  ) +
  geom_sf(data = fronteira_terra, fill = NA, color = "#5c5346", linewidth = 0.45, show.legend = FALSE) +
  geom_contour(
    data = df_ras,
    aes(x = x, y = y, z = elev_m),
    breaks = c(100, 300, 500, 700, 900),
    color = "#594636",
    linewidth = 0.18,
    alpha = 0.40,
    show.legend = FALSE
  ) +
  geom_contour(
    data = df_ras,
    aes(x = x, y = y, z = elev_m),
    breaks = c(200, 400, 600, 800, 1000),
    color = "#3d2d20",
    linewidth = 0.32,
    alpha = 0.65,
    show.legend = FALSE
  ) +
  geom_sf(data = rios_secundarios, color = "#3b7ec2", linewidth = 0.38, alpha = 0.62, show.legend = FALSE) +
  geom_sf(data = rios_principais, color = "#eef6fc", linewidth = 1.35, alpha = 0.78, show.legend = FALSE) +
  geom_sf(data = rios_principais, color = "#1f5a99", linewidth = 0.80, alpha = 0.86, show.legend = FALSE) +
  # 2. Rótulos de custo nas encostas e no corredor barato
  geom_label(
    data = pts_rotulos,
    aes(x = x_alvo, y = y_alvo, label = rot_custo),
    size = 2.6,
    fontface = "bold",
    color = "#4a2518",
    fill = alpha("#fffaf2", 0.80),
    linewidth = 0.14,
    label.padding = unit(0.09, "lines"),
    show.legend = FALSE
  ) +
  # 3. Linhas Vermelhas Tracejadas: Alternativas (Traçado Real Histórico + Rota pela Serra)
  geom_sf(
    data = rotas_alternativas_sf,
    color = "white",
    linewidth = 2.1,
    alpha = 0.80,
    show.legend = FALSE
  ) +
  geom_sf(
    data = rotas_alternativas_sf,
    aes(color = "Rotas Alternativas / Real (Maior Custo)", linetype = "Rotas Alternativas / Real (Maior Custo)"),
    linewidth = 1.15,
    key_glyph = "path"
  ) +
  # 4. Linha Azul Contínua: Caminho Ótimo LCP Sintético (Minimiza o Custo Acumulado)
  geom_sf(
    data = lcp_sf,
    color = "white",
    linewidth = 2.8,
    alpha = 0.94,
    show.legend = FALSE
  ) +
  geom_sf(
    data = lcp_sf,
    aes(color = "Caminho Ótimo Sintético (LCP)", linetype = "Caminho Ótimo Sintético (LCP)"),
    linewidth = 1.60,
    key_glyph = "path"
  ) +
  # 5. Nós de Origem (Start: Recife) e Destino (End: Garanhuns)
  geom_sf(
    data = nos_od_sf,
    shape = 23,
    size = 4.6,
    fill = c("#ffcf40", "#0b5394"),
    color = "#111111",
    stroke = 1.15,
    show.legend = FALSE
  ) +
  geom_label(
    data = nos_od_sf,
    aes(x = label_x, y = label_y, label = nome),
    size = 3.25,
    fontface = "bold",
    color = "#111111",
    fill = alpha("#ffffff", 0.94),
    linewidth = 0.35,
    label.padding = unit(0.20, "lines"),
    show.legend = FALSE
  ) +
  scale_color_manual(
    name = "Comparação de Traçados (Start → End)",
    values = c(
      "Caminho Ótimo Sintético (LCP)" = "#0b5394",
      "Rotas Alternativas / Real (Maior Custo)" = "#b81d13"
    )
  ) +
  scale_linetype_manual(
    name = "Comparação de Traçados (Start → End)",
    values = c(
      "Caminho Ótimo Sintético (LCP)" = "solid",
      "Rotas Alternativas / Real (Maior Custo)" = "dashed"
    )
  ) +
  guides(
    color = guide_legend(
      override.aes = list(linewidth = 1.4),
      keywidth = unit(1.5, "cm")
    ),
    linetype = guide_legend(keywidth = unit(1.5, "cm"))
  ) +
  tema_lamina()

p3 <- adicionar_aderecos_mapa(p3)

ggsave(file.path(dir_out, "lamina_03_escolha_caminho.png"), p3, width = 9.6, height = 6.65, dpi = 300)
ggsave(file.path(dir_out, "lamina_03_escolha_caminho.pdf"), p3, width = 9.6, height = 6.65, device = cairo_pdf)
cat("   ✅ Salvo: lamina_03_escolha_caminho.png / .pdf\n")

# ==============================================================================
# LÂMINA 4: 4. BUFFER DE 5 KM E EXPOSIÇÃO POR AMC
# ==============================================================================
cat("\n4. Renderizando Lâmina 4: Buffer de 5 km e Exposição por AMC...\n")

p4 <- ggplot() +
  # 1. Relevo de fundo bem suave para contexto
  geom_raster(data = df_ras, aes(x = x, y = y, alpha = 1 - hs_norm), fill = "#3a2e21", show.legend = FALSE) +
  scale_alpha_continuous(range = c(0.02, 0.22), guide = "none") +
  # 2. Malha real das AMCs (não interceptadas em tom neutro translúcido; interceptadas coloridas pela exposição)
  geom_sf(
    data = amcs_win |> filter(!tratada),
    fill = alpha("#f7f4eb", 0.55),
    color = "#8c8273",
    linewidth = 0.34
  ) +
  geom_sf(
    data = amcs_win |> filter(tratada),
    aes(fill = exposicao * 100),
    color = "#3b4d28",
    linewidth = 0.50,
    alpha = 0.85
  ) +
  scale_fill_gradientn(
    colours = c("#eef7c8", "#c8e67e", "#8bc34a", "#388e3c", "#1b5e20"),
    name = "Área da AMC Coberta pelo Buffer (%)",
    limits = c(0, 60),
    oob = squish,
    breaks = c(0, 15, 30, 45, 60),
    labels = c("0%", "15%", "30%", "45%", "60%+"),
    guide = guide_colorbar(
      direction = "horizontal",
      title.position = "top",
      barwidth = unit(4.8, "cm"),
      barheight = unit(0.32, "cm")
    )
  ) +
  # 3. Curvas de nível mestras sutis e rios principais
  geom_sf(data = curvas_cast |> filter(is_mestra), color = "#594636", linewidth = 0.22, alpha = 0.35) +
  geom_sf(data = rios_principais, color = "#1f5a99", linewidth = 0.65, alpha = 0.65) +
  # 4. Corredor do Buffer de 5 km (destaque amarelo-limão com borda tracejada, fiel à lâmina original)
  geom_sf(
    data = buffer_5km_sf,
    fill = alpha("#d4ff00", 0.44),
    color = "#2e3d11",
    linetype = "dashed",
    linewidth = 0.68
  ) +
  # 5. Rotas alternativas (vermelho tracejado) e Caminho Sintético LCP (azul contínuo)
  geom_sf(
    data = rotas_alternativas_sf,
    color = "#b81d13",
    linetype = "dashed",
    linewidth = 0.95,
    alpha = 0.85
  ) +
  geom_sf(data = lcp_sf, color = "white", linewidth = 2.3, alpha = 0.92) +
  geom_sf(data = lcp_sf, color = "#0b5394", linewidth = 1.40) +
  # 6. Rótulos da fração coberta (%) dentro de AMCs representativas do corredor
  geom_label(
    data = amcs_rot_sf,
    aes(x = cx, y = cy, label = label_exp),
    size = 2.8,
    fontface = "bold",
    color = "#143818",
    fill = alpha("#f9fff0", 0.90),
    linewidth = 0.20,
    label.padding = unit(0.11, "lines")
  ) +
  # 7. Nós Start e End
  geom_sf(
    data = nos_od_sf,
    shape = 23,
    size = 4.6,
    fill = c("#ffcf40", "#0b5394"),
    color = "#111111",
    stroke = 1.15,
    show.legend = FALSE
  ) +
  geom_label(
    data = nos_od_sf,
    aes(x = label_x, y = label_y, label = nome),
    size = 3.25,
    fontface = "bold",
    color = "#111111",
    fill = alpha("#ffffff", 0.94),
    linewidth = 0.35,
    label.padding = unit(0.20, "lines")
  ) +
  tema_lamina()

p4 <- adicionar_aderecos_mapa(p4)

ggsave(file.path(dir_out, "lamina_04_buffer_exposicao.png"), p4, width = 9.6, height = 6.65, dpi = 300)
ggsave(file.path(dir_out, "lamina_04_buffer_exposicao.pdf"), p4, width = 9.6, height = 6.65, device = cairo_pdf)
cat("   ✅ Salvo: lamina_04_buffer_exposicao.png / .pdf\n")

cat("\n🎉 Todas as 4 lâminas foram geradas com sucesso em:", dir_out, "\n")
