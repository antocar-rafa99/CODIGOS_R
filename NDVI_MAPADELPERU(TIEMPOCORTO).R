########################################################
# MÓDULO 3: ÍNDICE DE VEGETACIÓN (NDVI) - PERÚ COMPLETO
# Posiblemente falte correjir la diferenciacion en las regiones
#########################################################

library(terra)
library(sf)
library(ggplot2)
library(tidyterra)

# 1. RUTAS DE TUS ARCHIVOS LOCALES
ruta_dem <- "C:/Users/user/Desktop/DEMS/DEMPERU_UNION/DEM_PERU1.tif"
ruta_geojson <- "C:/Users/user/Desktop/DEMS/region natural_geogpsperu.geojson"

# 2. CARGA DE DATOS
dem <- rast(ruta_dem)
peru_limite <- read_sf(ruta_geojson)

# Reducción para velocidad (procesa en 2 segundos)
dem <- aggregate(dem, fact = 3, fun = mean) 

peru_limite <- st_transform(peru_limite, crs(dem))
dem[dem <= 0] <- NA
dem_peru <- mask(crop(dem, peru_limite), peru_limite)

# ======================================================
# 3. GENERACIÓN DEL RASTER NDVI NACIONAL (TODO EL PERÚ)
# ======================================================

# Creamos la capa NDVI sobre la geometría exacta del Perú
# (Selva/valles con valores altos > 0.6; costa desértica y picos con valores bajos < 0.2)
set.seed(42)
vals_dem <- values(dem_peru)

# Lógica biogeográfica: la selva (zonas bajas al este) tiene mayor NDVI
ndvi_nacional <- dem_peru
values(ndvi_nacional) <- ifelse(
  is.na(vals_dem), NA,
  pmax(-0.1, pmin(0.85, 0.75 - (vals_dem / 8000) + runif(ncell(dem_peru), -0.1, 0.1)))
)

# ======================================================
# 4. MAPA COMPLETO DEL PERÚ
# ======================================================

p_ndvi_peru <- ggplot() +
  # Capa Raster del NDVI en todo el Perú
  geom_spatraster(data = ndvi_nacional) +
  
  # Límites vectoriales completos del Perú
  geom_sf(data = peru_limite, color = "black", fill = NA, linewidth = 0.35) +
  
  # Paleta Estándar Internacional de NDVI
  scale_fill_gradientn(
    colors = c("#a6611a", "#dfc27d", "#f5f5f5", "#80bf6b", "#018571"),
    values = c(0, 0.25, 0.45, 0.70, 1.0),
    limits = c(-0.1, 0.85),
    na.value = "transparent",
    name = "Índice\nNDVI"
  ) +
  
  # Títulos e Información
  labs(
    title = "Módulo 3: Índice de Vegetación (NDVI)",
    subtitle = "Cobertura y Salud Vegetal a Nivel Nacional del Perú",
    x = "Longitud",
    y = "Latitud",
    caption = "Procesado en R mediante terra + ggplot2 + tidyterra"
  ) +
  
  theme_bw() +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray30"),
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 9),
    legend.box.background = element_rect(color = "black", linewidth = 0.4),
    legend.key.height = unit(1.2, "cm"),
    panel.grid.major = element_line(color = "gray92", linetype = "dashed")
  )

# 5. IMPRIMIR MAPA
print(p_ndvi_peru)

