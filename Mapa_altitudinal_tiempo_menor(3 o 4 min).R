library(terra)
library(sf)

# 1. Cargar archivos
dem <- rast("C:/Users/user/Desktop/DEMS/DEMPERU_UNION/DEM_PERU1.tif")
regiones <- read_sf("C:/Users/user/Desktop/DEMS/region natural_geogpsperu.geojson")

# 2. Reducir resolución para mapa nacional (baja el tiempo de 20 min a segundos)
dem_peru <- aggregate(dem, fact = 10, fun = mean)
dem_peru[dem_peru <= 0] <- NA
regiones <- st_transform(regiones, crs(dem_peru))

# 3. Sombras 3D
slope <- terrain(dem_peru, v = "slope", unit = "radians")
aspect <- terrain(dem_peru, v = "aspect", unit = "radians")
hillshade <- shade(slope, aspect, angle = 45, direction = 315)

# 4. Recortar DEM solo para la Sierra (Costa y Selva van como polígonos)
pol_costa  <- regiones[regiones$Nm_RegNat == "Costa", ]
pol_sierra <- regiones[regiones$Nm_RegNat == "Sierra", ]
pol_selva  <- regiones[regiones$Nm_RegNat == "Selva", ]

dem_sierra <- mask(crop(dem_peru, pol_sierra), pol_sierra)

# 5. Colores sincronizados con la leyenda (4 rangos = 4 colores)
cortes_sierra  <- c(0, 3000, 4500, 5500, 6768)
colores_sierra <- c("#b07d62", "#6c584c", "#d6ccc2", "#ffffff")

# 6. Dibujar mapa (mar dentro de plot para que terra lo respete)
plot(hillshade,
     col = gray(0:100 / 100),
     legend = FALSE,
     main = "Mapa Altitudinal del Perú",
     axes = TRUE,
     mar = c(4, 4, 3, 11))

# Superponer Costa y Selva como polígonos con transparencia (instantáneo)
plot(st_geometry(pol_costa), col = adjustcolor("#e9c46a", alpha.f = 0.55), border = NA, add = TRUE)
plot(st_geometry(pol_selva), col = adjustcolor("#2d6a4f", alpha.f = 0.55), border = NA, add = TRUE)

# Superponer Sierra por pisos altitudinales y bordes
plot(dem_sierra, breaks = cortes_sierra, col = colores_sierra, alpha = 0.60, add = TRUE, legend = FALSE)
plot(st_geometry(regiones), border = "black", lwd = 0.5, add = TRUE)

# 7. Leyenda (asumiendo que el DEM está en WGS84 / grados)
par(xpd = TRUE)
legend(x = -68.5, y = -6,
       legend = c("Costa (Desértica)",
                  "Selva (Amazonía)",
                  "Sierra: Valles (<3000m)",
                  "Sierra: Puna (3000-4500m)",
                  "Sierra: Alta Montaña (4500-5500m)",
                  "Sierra: Nevados (>5500m)"),
       fill = c("#e9c46a", "#2d6a4f", "#b07d62", "#6c584c", "#d6ccc2", "#ffffff"),
       border = "black",
       title = "Leyenda",
       bty = "n",
       cex = 0.65)
par(xpd = FALSE)

