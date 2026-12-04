#########################################################
código adaptable, muy bueno
# PLANTILLA / MOLDE UNIVERSAL: MÓDULO 1 (DEM & HIPSOMETRÍA)
#########################################################

library(terra)
library(sf)
library(ggplot2)
library(tidyterra)

# ======================================================
# 🔴 1. DECLARACIÓN DE ENTRADAS / INPUTS (MOLDE EDITABLE)
# ======================================================

# A. ARCHIVOS DE ENTRADA (RUTAS)
ruta_dem     <- "C:/Users/user/Desktop/DEMS/DEMPERU_UNION/DEM_PERU1.tif"
ruta_vector  <- "C:/Users/user/Desktop/DEMS/region natural_geogpsperu.geojson" # O archivo .shp

# B. METADATOS Y TIPO DE DATOS (Para documentación y subtítulos)
tipo_dem     <- "DEM SRTM / Copernicus (30m)"  # Ej: ALOS PALSAR 12.5m, Copernicus 30m, SRTM 90m
nombre_zona  <- "República del Perú"           # Ej: Departamento de Cusco, Cuenca Vilcanota, etc.

# C. PARÁMETROS DE PROCESAMIENTO RÁPIDO
factor_agregacion <- 3  # 1 = Resolución nativa (zonas pequeñas), 3 ó 5 = Acelerador para zonas grandes

# D. PARÁMETROS DE ESCALA Y LEYENDA (VALORES FÍSICOS)
limite_min_altitud <- 0     # m.s.n.m. mínimo deseado
limite_max_altitud <- 6768  # m.s.n.m. máximo de la zona (ej. Huascarán)

# E. TEXTOS Y ETIQUETAS CARTOGRÁFICAS
titulo_mapa    <- "Módulo 1: Visualización Hipsométrica de Elevación"
subtitulo_mapa <- paste0("Modelo Digital de Elevación (", tipo_dem, ") - ", nombre_zona)
nombre_leyenda <- "Elevación\n(m.s.n.m.)"
texto_caption  <- paste0("Fuente: ", tipo_dem, " | Procesado en R (terra + ggplot2)")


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
# 3. CONSTRUCCIÓN Y ESTILIZACIÓN DEL MAPA ('p')
# ======================================================

p <- ggplot() +
  # Capa Raster de Elevación
  geom_spatraster(data = dem_zona) +
  
  # Capa Vectorial de Límites (SHP / GeoJSON)
  geom_sf(data = limite_vector, color = "black", fill = NA, linewidth = 0.3) +
  
  # Paleta Turbo Viridis parametrizada
  scale_fill_viridis_c(
    option   = "turbo",
    limits   = c(limite_min_altitud, limite_max_altitud),
    na.value = "transparent",
    name     = nombre_leyenda
  ) +
  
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
# 4. SALIDA GRÁFICA EN RSTUDIO
# ======================================================
print(p)

