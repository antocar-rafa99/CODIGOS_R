
#########################################################
# PLANTILLA / MOLDE UNIVERSAL: MÓDULO 2 (RELIEVE Y HILLSHADE 3D)
# La demora es de 2 3 o 4 min, sirve como plantilla el codigo
#########################################################

# 1. DEPENDENCIAS
library(terra)
library(sf)
library(ggplot2)
library(tidyterra)
library(ggnewscale) # Requerido para doble escala de color (Hillshade + DEM)

# ======================================================
# 🔴 1. DECLARACIÓN DE ENTRADAS / INPUTS (MOLDE EDITABLE)
# ======================================================

# A. ARCHIVOS DE ENTRADA (RUTAS)
ruta_dem     <- "C:/Users/user/Desktop/DEMS/DEMPERU_UNION/DEM_PERU1.tif"
ruta_vector  <- "C:/Users/user/Desktop/DEMS/region natural_geogpsperu.geojson" # O archivo .shp

# B. METADATOS Y TIPO DE DATOS
tipo_dem     <- "DEM SRTM / Copernicus (30m)"  # Ej: ALOS PALSAR 12.5m, Copernicus 30m, SRTM 90m
nombre_zona  <- "República del Perú"           # Ej: Departamento de Cusco, Cuenca Vilcanota, etc.

# C. PARÁMETROS DE PROCESAMIENTO Y VELOCIDAD
factor_agregacion <- 3    # 1 = Calidad nativa (zonas pequeñas), 3 ó 5 = Acelerador para áreas grandes
transparencia_dem <- 0.55 # Transparencia del DEM sobre el Hillshade (0 = invisible, 1 = opaco)

# D. PARÁMETROS DE ILUMINACIÓN SOLAR (HILLSHADE)
angulo_sol    <- 45  # Elevación del sol en grados (0 a 90)
direccion_sol <- 315 # Azimut del sol (315° = Luz desde el Noroeste)

# E. PARÁMETROS DE ESCALA Y LEYENDA (VALORES FÍSICOS)
limite_min_altitud <- 0     # m.s.n.m. mínimo deseado
limite_max_altitud <- 6768  # m.s.n.m. máximo de la zona

# F. PALETA DE COLORES HIPSOMÉTRICA
colores_hipsometria <- c("#d2b48c", "#85a970", "#e6cc80", "#a0522d", "#6b4226", "#ffffff")

# G. TEXTOS Y ETIQUETAS CARTOGRÁFICAS
titulo_mapa    <- "Módulo 2: Relieve y Sombreado Topográfico (Hillshade 3D)"
subtitulo_mapa <- paste0("Modelo Digital de Elevación (", tipo_dem, ") - ", nombre_zona)
nombre_leyenda <- "Elevación\n(m.s.n.m.)"
texto_caption  <- paste0("Fuente: ", tipo_dem, " | Procesado en R (terra + ggnewscale + ggplot2)")


# ======================================================
# ⚙️ 2. LÓGICA Y PROCESAMIENTO ESPACIAL (CÓDIGO FIJO)
# ======================================================

# Carga de datos espaciales
dem <- rast(ruta_dem)
limite_vector <- read_sf(ruta_vector)

# Acelerador de resolución/velocidad
dem <- aggregate(dem, fact = factor_agregacion, fun = mean) 

# Homogeneizar Sistema de Coordenadas (CRS) al del Raster
limite_vector <- st_transform(limite_vector, crs(dem))

# Limpieza de valores no válidos (mar o valores <= 0)
dem[dem <= 0] <- NA

# Recorte exacto y máscara al contorno vectorial del SHP/GeoJSON
dem_zona <- mask(crop(dem, limite_vector), limite_vector)

# ======================================================
# 3. CÁLCULOS TOPOGRÁFICOS (PENDIENTES Y HILLSHADE)
# ======================================================

# Pendiente y Orientación en radianes
slope_rad  <- terrain(dem_zona, v = "slope", unit = "radians")
aspect_rad <- terrain(dem_zona, v = "aspect", unit = "radians")

# Sombreado Topográfico (Hillshade)
hillshade <- shade(slope_rad, aspect_rad, angle = angulo_sol, direction = direccion_sol)


# ======================================================
# 4. CONSTRUCCIÓN DEL MAPA 3D ('p_relieve')
# ======================================================

p_relieve <- ggplot() +
  # Capa Base 1: Sombreado Topográfico en Escala de Grises (Fondo 3D)
  geom_spatraster(data = hillshade, show.legend = FALSE) +
  scale_fill_gradient(low = "black", high = "white", na.value = "transparent") +
  
  # Activación de nueva escala de color para el DEM
  new_scale_fill() +
  
  # Capa 2: Elevación Hipsométrica Fusionada con Transparencia
  geom_spatraster(data = dem_zona, alpha = transparencia_dem) +
  scale_fill_gradientn(
    colors   = colores_hipsometria,
    values   = c(0, 0.15, 0.35, 0.60, 0.85, 1.0),
    limits   = c(limite_min_altitud, limite_max_altitud),
    na.value = "transparent",
    name     = nombre_leyenda
  ) +
  
  # Capa Vectorial de Límites (SHP / GeoJSON)
  geom_sf(data = limite_vector, color = "black", fill = NA, linewidth = 0.3) +
  
  # Elementos de Texto Automáticos
  labs(
    title    = titulo_mapa,
    subtitle = subtitulo_mapa,
    x        = "Longitud",
    y        = "Latitud",
    caption  = texto_caption
  ) +
  
  # Estilo de mapa limpio
  theme_bw() +
  theme(
    plot.title            = element_text(face = "bold", size = 13, hjust = 0.5),
    plot.subtitle         = element_text(size = 9, hjust = 0.5, color = "gray30"),
    legend.position       = "right",
    legend.title          = element_text(face = "bold", size = 9),
    legend.box.background = element_rect(color = "black", linewidth = 0.4),
    legend.key.height     = unit(1.2, "cm"),
    panel.grid.major      = element_line(color = "gray92", linetype = "dashed")
  )

# ======================================================
# 5. SALIDA GRÁFICA EN RSTUDIO
# ======================================================
print(p_relieve)


# # Reemplaza las líneas fijas de E. PARÁMETROS DE ESCALA por esto después de recortar 'dem_zona':
 #limite_min_altitud <- minmax(dem_zona)[1]
# limite_max_altitud <- minmax(dem_zona)[2]
#posible cambio al codigo para adaptarlo a otro lugar
