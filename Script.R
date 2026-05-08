library(sf)
library(dplyr)
library(ggplot2)
library(rnaturalearth)
library(ggspatial)
library(grid)

# Leer datos
Rios <- st_read("HydroRIVERS_v10_sa.shp", quiet = TRUE)

# Sudamérica
sudamerica <- ne_countries(
  continent = "South America",
  returnclass = "sf",
  scale = "medium"
)

# Proyección estética para Sudamérica
crs_mapa <- "+proj=aea +lat_1=-5 +lat_2=-42 +lat_0=-25 +lon_0=-60 +datum=WGS84 +units=m +no_defs"

Rios_proj <- st_transform(Rios, crs_mapa)
sudamerica_proj <- st_transform(sudamerica, crs_mapa)

# Filtrar ríos por jerarquía
rios_finos <- Rios_proj %>% filter(ORD_FLOW <= 7)
rios_medios <- Rios_proj %>% filter(ORD_FLOW <= 5)
rios_grandes <- Rios_proj %>% filter(ORD_FLOW <= 3)
rios_principales <- Rios_proj %>% filter(ORD_FLOW <= 2)

# Extensión del mapa con espacio libre a la derecha
bbox <- st_bbox(sudamerica_proj)

x_min <- bbox["xmin"] - 300000
x_max <- bbox["xmax"] + 2500000
y_min <- bbox["ymin"] - 600000
y_max <- bbox["ymax"] + 300000

mapa_rios <- ggplot() +
  
  # Silueta de Sudamérica
  geom_sf(
    data = sudamerica_proj,
    fill = "black",
    color = NA
  ) +
  
  # Efecto brillo base
  geom_sf(
    data = rios_finos,
    color = "#003B63",
    linewidth = 0.04,
    alpha = 0.70
  ) +
  
  # Ríos secundarios
  geom_sf(
    data = rios_finos,
    color = "#0077B6",
    linewidth = 0.06,
    alpha = 0.85
  ) +
  
  # Ríos medios
  geom_sf(
    data = rios_medios,
    color = "#00A6FB",
    linewidth = 0.13,
    alpha = 0.95
  ) +
  
  # Ríos grandes
  geom_sf(
    data = rios_grandes,
    color = "#8FDBFF",
    linewidth = 0.28,
    alpha = 1
  ) +
  
  # Ríos principales en blanco azulado
  geom_sf(
    data = rios_principales,
    color = "#EAF8FF",
    linewidth = 0.45,
    alpha = 1
  ) +
  
  # Título principal
  annotate(
    "text",
    x = bbox["xmax"] + 1300000,
    y = bbox["ymin"] + 2200000,
    label = "LOS RÍOS DE",
    color = "white",
    size = 7,
    fontface = "bold",
    hjust = 0.5
  ) +
  
  annotate(
    "text",
    x = bbox["xmax"] + 1300000,
    y = bbox["ymin"] + 1700000,
    label = "SUDAMÉRICA",
    color = "#36A9FF",
    size = 9,
    fontface = "bold",
    hjust = 0.5
  ) +
  
  # Créditos
  annotate(
    "text",
    x = bbox["xmax"] + 1300000,
    y = bbox["ymin"] + 850000,
    label = "Elaborado por: Gflorezc\nSoftware: R / QGIS\nFuente de datos: HydroSHEDS - HydroRIVERS\n© Gflorezc",
    color = "white",
    size = 3.2,
    lineheight = 1.15,
    hjust = 0.5
  ) +
  
  # Escala en zona limpia
  annotation_scale(
    location = "br",
    width_hint = 0.20,
    text_col = "white",
    line_col = "white",
    text_cex = 0.8,
    pad_x = unit(2.2, "cm"),
    pad_y = unit(4.5, "cm")
  ) +
  
  coord_sf(
    xlim = c(x_min, x_max),
    ylim = c(y_min, y_max),
    expand = FALSE,
    datum = NA
  ) +
  
  theme_void() +
  theme(
    plot.background = element_rect(fill = "black", color = NA),
    panel.background = element_rect(fill = "black", color = NA),
    plot.margin = margin(5, 5, 5, 5)
  )

mapa_rios

ggsave(
  "Mapa_Rios_Sudamerica_Gflorezc_mejorado.png",
  mapa_rios,
  width = 24,
  height = 32,
  units = "cm",
  dpi = 600,
  bg = "black"
)














# ============================================================
# MAPA DE RÍOS DEL PERÚ - ESTILO PÓSTER
# Elaborado por: Gflorezc
# Datos: HydroSHEDS / HydroRIVERS
# ============================================================

library(sf)
library(dplyr)
library(ggplot2)
library(rnaturalearth)
library(ggspatial)
library(grid)

# 1. Leer ríos de Sudamérica
Rios <- st_read("HydroRIVERS_v10_sa.shp", quiet = TRUE)

# 2. Obtener límite de Perú
peru <- ne_countries(
  country = "Peru",
  returnclass = "sf",
  scale = "medium"
)

# 3. Proyección recomendada para Perú
crs_peru <- 32718  # WGS 84 / UTM zona 18S

Rios_proj <- st_transform(Rios, crs_peru)
peru_proj <- st_transform(peru, crs_peru)

# 4. Recortar ríos al límite del Perú
Rios_peru <- st_intersection(Rios_proj, peru_proj)

# 5. Filtrar ríos por jerarquía
rios_finos <- Rios_peru %>% filter(ORD_FLOW <= 7)
rios_medios <- Rios_peru %>% filter(ORD_FLOW <= 5)
rios_grandes <- Rios_peru %>% filter(ORD_FLOW <= 3)
rios_principales <- Rios_peru %>% filter(ORD_FLOW <= 2)

# 6. Extensión del mapa
bbox <- st_bbox(peru_proj)

x_min <- bbox["xmin"] - 120000
x_max <- bbox["xmax"] + 850000
y_min <- bbox["ymin"] - 250000
y_max <- bbox["ymax"] + 150000

# Posición del bloque de texto
x_txt <- bbox["xmax"] + 420000
y_titulo1 <- bbox["ymin"] + 1700000
y_titulo2 <- bbox["ymin"] + 1450000
y_creditos <- bbox["ymin"] + 950000

# 7. Crear mapa
mapa_rios_peru <- ggplot() +
  
  # Silueta del Perú
  geom_sf(
    data = peru_proj,
    fill = "black",
    color = NA
  ) +
  
  # Efecto brillo base
  geom_sf(
    data = rios_finos,
    color = "#003B63",
    linewidth = 0.05,
    alpha = 0.70
  ) +
  
  # Ríos secundarios
  geom_sf(
    data = rios_finos,
    color = "#0077B6",
    linewidth = 0.08,
    alpha = 0.85
  ) +
  
  # Ríos medios
  geom_sf(
    data = rios_medios,
    color = "#00A6FB",
    linewidth = 0.16,
    alpha = 0.95
  ) +
  
  # Ríos grandes
  geom_sf(
    data = rios_grandes,
    color = "#8FDBFF",
    linewidth = 0.35,
    alpha = 1
  ) +
  
  # Ríos principales
  geom_sf(
    data = rios_principales,
    color = "#EAF8FF",
    linewidth = 0.60,
    alpha = 1
  ) +
  
  # Título
  annotate(
    "text",
    x = x_txt,
    y = y_titulo1,
    label = "LOS RÍOS DEL",
    color = "white",
    size = 7,
    fontface = "bold",
    hjust = 0.5
  ) +
  
  annotate(
    "text",
    x = x_txt,
    y = y_titulo2,
    label = "PERÚ",
    color = "#36A9FF",
    size = 10,
    fontface = "bold",
    hjust = 0.5
  ) +
  
  # Créditos
  annotate(
    "text",
    x = x_txt,
    y = y_creditos,
    label = "Elaborado por: Gflorezc\nSoftware: R / QGIS\nFuente de datos: HydroSHEDS - HydroRIVERS\n© Gflorezc",
    color = "white",
    size = 3.2,
    lineheight = 1.15,
    hjust = 0.5
  ) +
  
  # Escala
  annotation_scale(
    location = "br",
    width_hint = 0.20,
    text_col = "white",
    line_col = "white",
    text_cex = 0.75,
    pad_x = unit(2.6, "cm"),
    pad_y = unit(6.2, "cm")
  ) +
  
  coord_sf(
    xlim = c(x_min, x_max),
    ylim = c(y_min, y_max),
    expand = FALSE,
    datum = NA
  ) +
  
  theme_void() +
  theme(
    plot.background = element_rect(fill = "black", color = NA),
    panel.background = element_rect(fill = "black", color = NA),
    plot.margin = margin(5, 5, 5, 5)
  )

mapa_rios_peru

# 8. Exportar
ggsave(
  "Mapa_Rios_Peru_Gflorezc.png",
  mapa_rios_peru,
  width = 24,
  height = 32,
  units = "cm",
  dpi = 600,
  bg = "black"
)

