# este codigo no sirme como plantilla pero parece ser mas estable y carga menos
library(terra)
library(sf)

# 1. Cargar archivos
dem <- rast("C:/Users/user/Desktop/DEMS/DEMPERU_UNION/DEM_PERU1.tif")
regiones <- read_sf("C:/Users/user/Desktop/DEMS/region natural_geogpsperu.geojson")

# 2. Reducir resolución para mapa nacional
dem_peru <- aggregate(dem, fact = 10, fun = mean)
dem_peru[dem_peru <= 0] <- NA

# Transformar CRS y convertir a SpatVector para evitar conflictos con terra
regiones <- st_transform(regiones, crs(dem_peru))
reg_vect <- vect(regiones)

# 3. Sombras 3D
slope <- terrain(dem_peru, v = "slope", unit = "radians")
aspect <- terrain(dem_peru, v = "aspect", unit = "radians")
hillshade <- shade(slope, aspect, angle = 45, direction = 315)

# 4. Recortar DEM solo para la Sierra
pol_costa  <- reg_vect[reg_vect$Nm_RegNat == "Costa", ]
pol_sierra <- reg_vect[reg_vect$Nm_RegNat == "Sierra", ]
pol_selva  <- reg_vect[reg_vect$Nm_RegNat == "Selva", ]

dem_sierra <- mask(crop(dem_peru, pol_sierra), pol_sierra)

# 5. Rangos y colores de la Sierra
cortes_sierra  <- c(0, 3000, 4500, 5500, 6768)
colores_sierra <- c("#b07d62", "#6c584c", "#d6ccc2", "#ffffff")

# 6. Dibujar mapa
plot(hillshade,
     col = gray(0:100 / 100),
     legend = FALSE,
     main = "Mapa Altitudinal del Perú",
     axes = TRUE,
     mar = c(4, 4, 3, 11))

plot(pol_costa, col = adjustcolor("#e9c46a", alpha.f = 0.55), border = NA, add = TRUE)
plot(pol_selva, col = adjustcolor("#2d6a4f", alpha.f = 0.55), border = NA, add = TRUE)
plot(dem_sierra, breaks = cortes_sierra, col = colores_sierra, alpha = 0.60, add = TRUE, legend = FALSE)
plot(reg_vect, border = "black", lwd = 0.5, add = TRUE)

# 7. Leyenda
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

