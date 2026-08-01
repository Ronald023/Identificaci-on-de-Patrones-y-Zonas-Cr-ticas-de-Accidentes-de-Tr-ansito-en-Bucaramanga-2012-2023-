setwd("C:/Users/Ronal/OneDrive - UNIVERSIDAD INDUSTRIAL DE SANTANDER/Math/Trabajo de grado/accidentes_colombia_2025")

# ==============================================================================
# PROYECTO: Patrones y Zonas Críticas de Accidentes en Bucaramanga (2012-2023)
# SCRIPT: Análisis Espacial Integrado (Normalización + I de Moran)
# ==============================================================================

# 1. INSTALACIÓN Y CARGA DE LIBRERÍAS
packages <- c("tidyverse", "sf", "spdep", "stringr", "ggplot2", "viridis")
new_packages <- packages[!(packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)

library(tidyverse)
library(sf)
library(spdep)
library(stringr)
library(viridis)

# 2. CONFIGURACIÓN DE RUTAS (Ajusta la ruta a tu carpeta)
# Nota: Usamos "/" para evitar errores de escape de Windows
path_base <- "C:/Users/Ronal/OneDrive - UNIVERSIDAD INDUSTRIAL DE SANTANDER/Math/Trabajo de grado/accidentes_colombia_2025"
setwd(path_base)



# A. Accidentes
df_acc <- read.csv("accidentes_bmanga.csv") %>%
  mutate(BARRIO_LIMPIO = str_to_upper(str_trim(BARRIO))) %>%
  filter(BARRIO_LIMPIO != "NO DISPONIBLE") %>%
  group_by(BARRIO_LIMPIO) %>%
  summarise(total_accidentes = n())

# B. Población
df_pop <- read.csv("poblacionbga.csv") %>%
  mutate(
    BARRIO_LIMPIO = str_to_upper(str_trim(Barrio_poligono)),
    poblacion = as.numeric(gsub(",", "", personas))
  ) %>%
  group_by(BARRIO_LIMPIO) %>%
  summarise(poblacion_total = sum(poblacion, na.rm = TRUE))

# C. Cartografía (Shapefile)
# Asegúrate de que Barrios.shx y Barrios.dbf estén en la misma subcarpeta
bga_sf <- st_read("Barrios/Barrios.shp") %>%
  mutate(NOMBRE_LIMPIO = str_to_upper(str_trim(NOMBRE)))

# 4. UNIÓN ESPACIAL Y CÁLCULO DE TASAS
bga_data <- bga_sf %>%
  left_join(df_acc, by = c("NOMBRE_LIMPIO" = "BARRIO_LIMPIO")) %>%
  left_join(df_pop, by = c("NOMBRE_LIMPIO" = "BARRIO_LIMPIO")) %>%
  mutate(
    total_accidentes = replace_na(total_accidentes, 0),
    # Tasa por cada 10,000 habitantes
    tasa_10k = (total_accidentes / poblacion_total) * 10000
  ) %>%
  filter(!is.na(tasa_10k)) # Eliminamos registros sin datos de población

# ==============================================================================
# CORRECCIÓN DE ERRORES: LIMPIEZA DE INFINITOS Y NAs
# ==============================================================================

# 1. UNIÓN Y LIMPIEZA ESTRICTA
bga_data_clean <- bga_sf %>%
  left_join(df_acc, by = c("NOMBRE_LIMPIO" = "BARRIO_LIMPIO")) %>%
  left_join(df_pop, by = c("NOMBRE_LIMPIO" = "BARRIO_LIMPIO")) %>%
  mutate(
    total_accidentes = replace_na(total_accidentes, 0),
    poblacion_total = replace_na(poblacion_total, 0) # Rellenar NAs con 0 temporalmente
  ) %>%
  # PASO CRÍTICO: Filtrar barrios con población 0 o nula para evitar Infinitos
  filter(poblacion_total > 0) %>% 
  mutate(
    tasa_10k = (total_accidentes / poblacion_total) * 10000
  ) %>%
  # Asegurar que no queden NAs ni Infinitos
  filter(!is.na(tasa_10k) & !is.infinite(tasa_10k))

# Verificar cuántos barrios quedaron para el análisis
cat("Barrios válidos para análisis espacial:", nrow(bga_data_clean), "\n")

# ==============================================================================
# 2. RE-CALCULO DE VECINDAD (Sobre los datos limpios)
# ==============================================================================

# Calcular coordenadas de los barrios que SÍ tienen datos
coords <- st_coordinates(st_centroid(st_geometry(bga_data_clean)))

# Crear vecindad (K=5 vecinos más cercanos para evitar islas)
#nb <- knn2nb(knearneigh(coords, k = 5))
nb <- knn2nb(knearneigh(coords, k = 6))
#nb <- knn2nb(knearneigh(coords, k = 4))
lw <- nb2listw(nb, style = "W")

# ==============================================================================
# 3. EJECUCIÓN DEL TEST DE MORAN (Ahora sí funcionará)
# ==============================================================================

# A. Moran Global
moran_global <- moran.test(bga_data_clean$tasa_10k, lw)
print(moran_global)

# B. Moran Local (LISA)
local_m <- localmoran(bga_data_clean$tasa_10k, lw)

# Escalar y clasificar
bga_data_clean$s_tasa <- scale(bga_data_clean$tasa_10k)
bga_data_clean$lag_s_tasa <- lag.listw(lw, bga_data_clean$s_tasa)

bga_data_clean <- bga_data_clean %>%
  mutate(lisa_cluster = case_when(
    s_tasa > 0 & lag_s_tasa > 0 & local_m[,5] < 0.05 ~ "Hotspot (High-High)",
    s_tasa < 0 & lag_s_tasa < 0 & local_m[,5] < 0.05 ~ "Coldspot (Low-Low)",
    s_tasa > 0 & lag_s_tasa < 0 & local_m[,5] < 0.05 ~ "Outlier (High-Low)",
    s_tasa < 0 & lag_s_tasa > 0 & local_m[,5] < 0.05 ~ "Outlier (Low-High)",
    TRUE ~ "No Significativo"
  ))

# 4. Visualización Rápida para Confirmar
plot(bga_data_clean["lisa_cluster"], main = "Mapa LISA Validado")



# Ver los barrios que son Hotspots (High-High)
hotspots <- bga_data_clean %>%
  filter(lisa_cluster == "Hotspot (High-High)") %>%
  arrange(desc(tasa_10k)) %>%
  select(NOMBRE_LIMPIO, tasa_10k, total_accidentes)

print(hotspots)

# Guardar esta tabla para tu documento
write.csv(hotspots, "tabla_barrios_criticos_hotspots.csv")


# ==============================================================================
# VISUALIZACIÓN FINAL: MAPA DE HOTSPOTS (LISA) CON ETIQUETAS
# ==============================================================================

# Instalar ggrepel si no lo tienes (para etiquetas inteligentes)
if (!require("ggrepel")) install.packages("ggrepel")
library(ggrepel)
library(ggplot2)
library(sf)
library(dplyr)

# 1. Preparar Etiquetas para los 3 Barrios Más Críticos
top_hotspots_labels <- bga_data_clean %>%
  filter(lisa_cluster == "Hotspot (High-High)") %>%
  arrange(desc(tasa_10k)) %>%
  slice(1:3) # Tomamos solo el Top 3

# 2. Generar el Mapa
mapa_final <- ggplot(data = bga_data_clean) +
  # Capa Base: Dibujar todos los barrios
  geom_sf(aes(fill = lisa_cluster), color = "white", size = 0.1) +
  
  # Definir Colores Profesionales (Rojo = Peligro, Azul = Seguro, Gris = No sig.)
  scale_fill_manual(values = c(
    "Hotspot (High-High)" = "#d73027",  # Rojo Intenso
    "Coldspot (Low-Low)"  = "#4575b4",  # Azul Fuerte
    "Outlier (High-Low)"  = "#fdae61",  # Naranja
    "Outlier (Low-High)"  = "#abd9e9",  # Azul Claro
    "No Significativo"    = "#f0f0f0"   # Gris muy claro
  ), na.value = "#f0f0f0") +
  
  # Añadir etiquetas inteligentes a los puntos críticos
  geom_label_repel(
    data = top_hotspots_labels,
    aes(label = NOMBRE_LIMPIO, geometry = geometry),
    stat = "sf_coordinates",
    min.segment.length = 0,
    box.padding = 0.5,
    size = 3,
    fontface = "bold",
    fill = alpha("white", 0.9), # Fondo blanco semitransparente
    segment.color = "black"
  ) +
  
  # Títulos y Estética
  labs(
    title = "Zonas Críticas de Siniestralidad Vial en Bucaramanga",
    subtitle = "Análisis de Autocorrelación Local (LISA) basado en tasas por 10k hab.",
    caption = "Fuente: Elaboración propia. Datos: DTB 2012-2023.",
    fill = "Clasificación Espacial"
  ) +
  theme_void() + # Quita ejes y fondo gris (estilo mapa limpio)
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray40"),
    legend.title = element_text(face = "bold", size = 10)
  )

# 3. Mostrar el mapa
print(mapa_final)

# 4. Guardar en Alta Calidad para el Documento
ggsave("Mapa_Hotspots_Final.png", plot = mapa_final, width = 10, height = 8, dpi = 300)

