setwd("C:/users/Ronal/OneDrive - UNIVERSIDAD INDUSTRIAL DE SANTANDER/Math/Trabajo de grado/accidentes_colombia_2025/Barrios/")

if (!require("sf")) install.packages("sf")
if (!require("dplyr")) install.packages("dplyr")
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("tidyr")) install.packages("tidyr")
if (!require("stringr")) install.packages("stringr")
if (!require("patchwork")) install.packages("patchwork")  # Para combinar gráficos

library(sf)
library(dplyr)
library(ggplot2)
library(tidyr)
library(stringr)
library(patchwork)




accidentes <- read.csv("accidentes_bmanga.csv", stringsAsFactors = FALSE)

barrios <- st_read("Barrios.shp")

#FUNCIÓN PARA CONTAR ACCIDENTES POR BARRIO
contar_accidentes_por_barrio <- function(accidentes_df) {
  cat("Contando accidentes por barrio...\n")
  
  # Limpiar y estandarizar nombres de barrios
  accidentes_limpio <- accidentes_df %>%
    mutate(
      BARRIO_LIMPIO = str_to_upper(str_trim(BARRIO)),
      BARRIO_LIMPIO = str_replace_all(BARRIO_LIMPIO, "[^A-Z0-9 ]", ""),
      BARRIO_LIMPIO = case_when(
        BARRIO_LIMPIO == "NO DISPONIBLE" ~ NA_character_,
        BARRIO_LIMPIO == "" ~ NA_character_,
        TRUE ~ BARRIO_LIMPIO
      )
    ) %>%
    filter(!is.na(BARRIO_LIMPIO))
  
  # Contar accidentes por barrio
  accidentes_por_barrio <- accidentes_limpio %>%
    group_by(BARRIO_LIMPIO) %>%
    summarise(
      total_accidentes = n(),
      con_heridos = sum(GRAVEDAD == "Con heridos", na.rm = TRUE),
      con_muertos = sum(GRAVEDAD == "Con muertos", na.rm = TRUE),
      solo_danos = sum(GRAVEDAD == "Solo daños", na.rm = TRUE),
      involucra_peatones = sum(PEATON > 0, na.rm = TRUE),
      involucra_motos = sum(MOTO > 0, na.rm = TRUE),
      involucra_automoviles = sum(AUTOMOVIL > 0, na.rm = TRUE),
      involucra_bicicletas = sum(BICICLETA > 0, na.rm = TRUE),
      involucra_camiones = sum(CAMION > 0, na.rm = TRUE),
      involucra_buses = sum(BUS > 0, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    arrange(desc(total_accidentes))
  
  cat("Conteo completado. Se encontraron", nrow(accidentes_por_barrio), "barrios con accidentes.\n")
  return(accidentes_por_barrio)
}

# EJECUTAR LA FUNCIÓN
accidentes_por_barrio <- contar_accidentes_por_barrio(accidentes)

# Verificar resultados
cat("\n=== PRIMEROS 10 BARRIOS CON MÁS ACCIDENTES ===\n")
print(head(accidentes_por_barrio, 10))

# IDENTIFICAR COLUMNA CORRECTA EN EL SHAPEFILE
cat("\n=== IDENTIFICANDO COLUMNAS EN SHAPEFILE ===\n")
print(names(barrios))

# Buscar columnas que puedan contener nombres
posibles_nombres <- c("NOMBRE", "BARRIO", "NAME", "NOMBRE_BAR", "BARRIO_NOM", "NOMBRES", "BARRIOS")
columna_barrio <- NULL

for (col in posibles_nombres) {
  if (col %in% names(barrios)) {
    columna_barrio <- col
    cat("Columna encontrada:", col, "\n")
    break
  }
}

if (is.null(columna_barrio)) {
  cat("No se encontró columna con nombres. Usando primera columna:", names(barrios)[1], "\n")
  columna_barrio <- names(barrios)[1]
}

# LIMPIAR Y UNIR DATOS
barrios_limpio <- barrios %>%
  mutate(
    NOMBRE_LIMPIO = str_to_upper(str_trim(!!sym(columna_barrio))),
    NOMBRE_LIMPIO = str_replace_all(NOMBRE_LIMPIO, "[^A-Z0-9 ]", "")
  )

# Unir con estadísticas de accidentes
barrios_accidentes <- barrios_limpio %>%
  left_join(accidentes_por_barrio, by = c("NOMBRE_LIMPIO" = "BARRIO_LIMPIO")) %>%
  mutate(
    across(c(total_accidentes:involucra_buses), 
           ~ifelse(is.na(.), 0, .)),
    # Calcular métricas adicionales
    tasa_gravedad = ifelse(total_accidentes > 0, 
                           (con_heridos + con_muertos) / total_accidentes * 100, 0),
    porcentaje_motos = ifelse(total_accidentes > 0, 
                              involucra_motos / total_accidentes * 100, 0),
    porcentaje_peatones = ifelse(total_accidentes > 0,
                                 involucra_peatones / total_accidentes * 100, 0),
    categoria_riesgo = case_when(
      total_accidentes == 0 ~ "Sin accidentes",
      total_accidentes <= 5 ~ "Bajo (1-5)",
      total_accidentes <= 15 ~ "Medio (6-15)",
      total_accidentes <= 30 ~ "Alto (16-30)",
      TRUE ~ "Muy alto (>30)"
    )
  )

# ANÁLISIS ESTADÍSTICO COMPLETO
cat("\n=== ANÁLISIS ESTADÍSTICO COMPLETO ===\n")

# Resumen general
resumen_general <- barrios_accidentes %>%
  st_drop_geometry() %>%
  summarise(
    total_barrios = n(),
    barrios_con_accidentes = sum(total_accidentes > 0),
    total_accidentes = sum(total_accidentes),
    total_heridos = sum(con_heridos),
    total_muertos = sum(con_muertos),
    promedio_accidentes_por_barrio = mean(total_accidentes),
    max_accidentes_barrio = max(total_accidentes),
    barrio_mas_peligroso = first(accidentes_por_barrio$BARRIO_LIMPIO)
  )
print(resumen_general)

# Distribución por categoría de riesgo
cat("\n=== DISTRIBUCIÓN POR CATEGORÍA DE RIESGO ===\n")
distribucion_riesgo <- barrios_accidentes %>%
  st_drop_geometry() %>%
  count(categoria_riesgo) %>%
  mutate(porcentaje = n / sum(n) * 100)
print(distribucion_riesgo)

# Top barrios más peligrosos
cat("\n=== TOP 15 BARRIOS MÁS PELIGROSOS ===\n")
top_peligrosos <- barrios_accidentes %>%
  st_drop_geometry() %>%
  select(NOMBRE_LIMPIO, total_accidentes, con_heridos, con_muertos, tasa_gravedad) %>%
  filter(total_accidentes > 0) %>%
  arrange(desc(total_accidentes)) %>%
  head(15)
print(top_peligrosos)

# Análisis por tipo de vehículo
cat("\n=== ANÁLISIS POR TIPO DE VEHÍCULO ===\n")
resumen_vehiculos <- barrios_accidentes %>%
  st_drop_geometry() %>%
  summarise(
    total_accidentes = sum(total_accidentes),
    con_motos = sum(involucra_motos),
    con_automoviles = sum(involucra_automoviles),
    con_peatones = sum(involucra_peatones),
    con_bicicletas = sum(involucra_bicicletas),
    con_camiones = sum(involucra_camiones),
    con_buses = sum(involucra_buses),
    porcentaje_motos = round(sum(involucra_motos) / sum(total_accidentes) * 100, 1),
    porcentaje_peatones = round(sum(involucra_peatones) / sum(total_accidentes) * 100, 1),
    porcentaje_bicicletas = round(sum(involucra_bicicletas) / sum(total_accidentes) * 100, 1),
    porcentaje_automoviles = round(sum(involucra_automoviles) / sum(total_accidentes) * 100, 1)
  )
print(resumen_vehiculos)

# 7. VISUALIZACIONES CON GGPLOT2
cat("\nCreando visualizaciones...\n")

# Paleta de colores profesional
colores_accidentes <- c(
  "Sin accidentes" = "#f7f7f7",
  "Bajo (1-5)" = "#fee5d9",
  "Medio (6-15)" = "#fcae91",
  "Alto (16-30)" = "#fb6a4a",
  "Muy alto (>30)" = "#cb181d"
)

# Mapa 1: Categorías de riesgo
mapa_categorias <- ggplot() +
  geom_sf(data = barrios_accidentes, 
          aes(fill = categoria_riesgo), 
          color = "white", size = 0.2) +
  scale_fill_manual(values = colores_accidentes, name = "Categoría de Riesgo") +
  labs(
    title = "MAPA DE RIESGO DE ACCIDENTES POR BARRIO",
    subtitle = "Bucaramanga - Clasificación por número de accidentes",
    caption = paste("Fuente: Datos de accidentes | Total barrios:", nrow(barrios_accidentes))
  ) +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16, margin = margin(b = 10)),
    plot.subtitle = element_text(hjust = 0.5, size = 12, margin = margin(b = 15)),
    plot.caption = element_text(hjust = 0.5, size = 9, margin = margin(t = 10)),
    legend.position = "right",
    legend.title = element_text(face = "bold")
  )

# Mapa 2: Accidentes con heridos (mapa de calor)
mapa_heridos <- ggplot() +
  geom_sf(data = barrios_accidentes, 
          aes(fill = con_heridos), 
          color = "white", size = 0.2) +
  scale_fill_gradientn(
    colors = c("#fff7ec", "#fee8c8", "#fdd49e", "#fdbb84", "#fc8d59", "#ef6548", "#d7301f", "#b30000", "#7f0000"),
    name = "Accidentes con Heridos",
    na.value = "grey90"
  ) +
  labs(
    title = "ACCIDENTES CON HERIDOS POR BARRIO",
    subtitle = "Bucaramanga - Zonas de Mayor Gravedad"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 10)
  )

# Mapa 3: Porcentaje de accidentes con motos
mapa_motos <- ggplot() +
  geom_sf(data = barrios_accidentes %>% filter(total_accidentes > 0), 
          aes(fill = porcentaje_motos), 
          color = "white", size = 0.2) +
  scale_fill_gradientn(
    colors = c("#f7fcf5", "#e5f5e0", "#c7e9c0", "#a1d99b", "#74c476", "#41ab5d", "#238b45", "#006d2c", "#00441b"),
    name = "% Accidentes\ncon Motos",
    limits = c(0, 100)
  ) +
  labs(
    title = "PARTICIPACIÓN DE MOTOS EN ACCIDENTES",
    subtitle = "Porcentaje de accidentes que involucran motocicletas"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14)
  )

# Mapa 4: Densidad de accidentes (usando tamaño del barrio)
mapa_densidad <- ggplot() +
  geom_sf(data = barrios_accidentes, 
          aes(fill = total_accidentes), 
          color = "white", size = 0.2) +
  scale_fill_gradientn(
    colors = c("#f7fbff", "#deebf7", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#08519c", "#08306b"),
    name = "Total Accidentes"
  ) +
  labs(
    title = "DENSIDAD DE ACCIDENTES POR BARRIO",
    subtitle = "Bucaramanga - Distribución espacial"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14)
  )

# 8. GRÁFICOS ESTADÍSTICOS ADICIONALES
# Gráfico de barras: Top 10 barrios
top_10_barrios <- barrios_accidentes %>%
  st_drop_geometry() %>%
  filter(total_accidentes > 0) %>%
  arrange(desc(total_accidentes)) %>%
  head(10)

grafico_top_barrios <- ggplot(top_10_barrios, 
                              aes(x = reorder(NOMBRE_LIMPIO, total_accidentes), y = total_accidentes)) +
  geom_bar(stat = "identity", fill = "#3182bd", alpha = 0.8) +
  geom_text(aes(label = total_accidentes), hjust = -0.2, size = 3) +
  coord_flip(ylim = c(0, max(top_10_barrios$total_accidentes) * 1.1)) +
  labs(
    title = "TOP 10 BARRIOS CON MÁS ACCIDENTES",
    x = "",
    y = "Número de Accidentes"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text.y = element_text(size = 9),
    panel.grid.major.y = element_blank()
  )

# Gráfico de distribución de tipos de vehículos
datos_vehiculos <- data.frame(
  Tipo = c("Motocicletas", "Automóviles", "Peatones", "Bicicletas", "Camiones", "Buses"),
  Porcentaje = c(
    resumen_vehiculos$porcentaje_motos,
    resumen_vehiculos$porcentaje_automoviles,
    resumen_vehiculos$porcentaje_peatones,
    resumen_vehiculos$porcentaje_bicicletas,
    round(resumen_vehiculos$con_camiones / resumen_vehiculos$total_accidentes * 100, 1),
    round(resumen_vehiculos$con_buses / resumen_vehiculos$total_accidentes * 100, 1)
  )
)

grafico_vehiculos <- ggplot(datos_vehiculos, aes(x = reorder(Tipo, Porcentaje), y = Porcentaje)) +
  geom_bar(stat = "identity", fill = "#74c476", alpha = 0.8) +
  geom_text(aes(label = paste0(Porcentaje, "%")), hjust = -0.2, size = 3.5) +
  coord_flip(ylim = c(0, max(datos_vehiculos$Porcentaje) * 1.15)) +
  labs(
    title = "DISTRIBUCIÓN POR TIPO DE VEHÍCULO",
    x = "",
    y = "Porcentaje de Accidentes (%)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    panel.grid.major.y = element_blank()
  )

# 9. MOSTRAR TODAS LAS VISUALIZACIONES
print(mapa_categorias)
print(mapa_heridos)
print(mapa_motos)
print(mapa_densidad)
print(grafico_top_barrios)
print(grafico_vehiculos)

# 10. EXPORTAR RESULTADOS
cat("\nExportando resultados...\n")

# Guardar mapas principales
ggsave("01_mapa_categorias_riesgo.png", mapa_categorias, width = 14, height = 10, dpi = 300)
ggsave("02_mapa_accidentes_heridos.png", mapa_heridos, width = 12, height = 9, dpi = 300)
ggsave("03_mapa_porcentaje_motos.png", mapa_motos, width = 12, height = 9, dpi = 300)
ggsave("04_mapa_densidad_accidentes.png", mapa_densidad, width = 12, height = 9, dpi = 300)
ggsave("05_grafico_top_barrios.png", grafico_top_barrios, width = 10, height = 6, dpi = 300)
ggsave("06_grafico_tipos_vehiculos.png", grafico_vehiculos, width = 10, height = 6, dpi = 300)

# Guardar shapefile con estadísticas
st_write(barrios_accidentes, "barrios_accidentes_analisis.shp", delete_dsn = TRUE)

# Guardar tablas de resultados
write.csv(accidentes_por_barrio, "estadisticas_accidentes_por_barrio.csv", row.names = FALSE)
write.csv(top_peligrosos, "top_barrios_peligrosos.csv", row.names = FALSE)
write.csv(resumen_vehiculos, "resumen_vehiculos.csv", row.names = FALSE)
write.csv(distribucion_riesgo, "distribucion_categorias_riesgo.csv", row.names = FALSE)

