setwd("C:/Users/Ronal/OneDrive - UNIVERSIDAD INDUSTRIAL DE SANTANDER/Math/Trabajo de grado/accidentes_colombia_2025")

# ============================================
# ANÁLISIS DE TASAS ESTANDARIZADAS POR POBLACIÓN
# ============================================

library(tidyverse)
library(sf)

accidentes <- read.csv("accidentes_bmanga.csv", stringsAsFactors = FALSE)

accidentes <- accidentes %>%
  mutate(
    AÑO = as.factor(AÑO),
    MES = as.factor(MES),
    DÍA = as.factor(DÍA),
    GRAVEDAD = as.factor(GRAVEDAD),
    BARRIO = as.factor(BARRIO),
    COMUNA = as.factor(COMUNA),
    Propietario.de.Vehículo = as.factor(Propietario.de.Vehículo),
    DIURNIO.NOCTURNO = as.factor(DIURNIO.NOCTURNO)
  )


# ============================================
# 1. CARGAR Y PREPARAR DATOS DE POBLACIÓN
# ============================================

preparar_poblacion <- function() {
  cat("\n=== PREPARANDO DATOS DE POBLACIÓN ===\n")
  
  poblacion <- read.csv("poblacionbga.csv", stringsAsFactors = FALSE)
  
  # Limpiar y agregar por comuna
  poblacion_comuna <- poblacion %>%
    mutate(
      poblacion_num = as.numeric(gsub(",", "", personas)),
      comuna = Comunas_poligonos,
      año = AÑO
    ) %>%
    group_by(comuna, año) %>%
    summarise(
      poblacion_total = sum(poblacion_num, na.rm = TRUE),
      .groups = 'drop'
    )
  
  # Para barrios (si está disponible)
  poblacion_barrio <- poblacion %>%
    mutate(
      poblacion_num = as.numeric(gsub(",", "", personas)),
      barrio = str_to_upper(str_trim(Barrio_poligono)),
      comuna = Comunas_poligonos,
      año = AÑO
    ) %>%
    group_by(barrio, comuna, año) %>%
    summarise(
      poblacion = sum(poblacion_num, na.rm = TRUE),
      .groups = 'drop'
    )
  
  cat("✓ Población procesada:\n")
  cat("  - Comunas:", n_distinct(poblacion_comuna$comuna), "\n")
  cat("  - Barrios:", n_distinct(poblacion_barrio$barrio), "\n")
  cat("  - Año:", unique(poblacion_comuna$año), "\n")
  
  return(list(
    por_comuna = poblacion_comuna,
    por_barrio = poblacion_barrio
  ))
}

# ============================================
# 2. CALCULAR TASAS DE ACCIDENTALIDAD
# ============================================

calcular_tasas_accidentalidad <- function(accidentes, poblacion) {
  cat("\n=== CALCULANDO TASAS DE ACCIDENTALIDAD ===\n")
  
  # Contar accidentes por comuna y año
  accidentes_comuna_año <- accidentes %>%
    filter(!is.na(COMUNA)) %>%
    mutate(año = year(FECHA)) %>%
    group_by(COMUNA, año) %>%
    summarise(
      total_accidentes = n(),
      con_heridos = sum(GRAVEDAD == "Con heridos", na.rm = TRUE),
      con_muertos = sum(GRAVEDAD == "Con muertos", na.rm = TRUE),
      solo_daños = sum(GRAVEDAD == "Solo daños", na.rm = TRUE),
      .groups = 'drop'
    )
  
  # Usar población de 2021 (año más completo)
  pob_2021 <- poblacion$por_comuna %>%
    filter(año == 2021) %>%
    select(comuna, poblacion_total)
  
  # Unir accidentes con población
  tasas_comuna <- accidentes_comuna_año %>%
    left_join(pob_2021, by = c("COMUNA" = "comuna")) %>%
    filter(!is.na(poblacion_total), poblacion_total > 0) %>%
    mutate(
      # Tasas por 10,000 habitantes
      tasa_total = (total_accidentes / poblacion_total) * 10000,
      tasa_heridos = (con_heridos / poblacion_total) * 10000,
      tasa_muertos = (con_muertos / poblacion_total) * 10000,
      tasa_daños = (solo_daños / poblacion_total) * 10000
    )
  
  cat("✓ Tasas calculadas para", nrow(tasas_comuna), "observaciones\n")
  
  return(tasas_comuna)
}

# ============================================
# 3. TASAS PROMEDIO POR COMUNA (TODO EL PERÍODO)
# ============================================

calcular_tasas_promedio_comuna <- function(tasas_comuna) {
  cat("\n=== CALCULANDO TASAS PROMEDIO POR COMUNA ===\n")
  
  tasas_promedio <- tasas_comuna %>%
    group_by(COMUNA) %>%
    summarise(
      años_observados = n(),
      total_accidentes = sum(total_accidentes),
      total_heridos = sum(con_heridos),
      total_muertos = sum(con_muertos),
      poblacion_promedio = mean(poblacion_total),
      tasa_anual_promedio = mean(tasa_total),
      tasa_heridos_promedio = mean(tasa_heridos),
      tasa_muertos_promedio = mean(tasa_muertos),
      .groups = 'drop'
    ) %>%
    arrange(desc(tasa_anual_promedio))
  
  cat("✓ Tasas promedio calculadas para", nrow(tasas_promedio), "comunas\n\n")
  
  # Mostrar top 10
  cat("TOP 10 COMUNAS CON MAYOR TASA DE ACCIDENTALIDAD:\n")
  cat("(por cada 10,000 habitantes/año)\n\n")
  print(tasas_promedio %>% 
          select(COMUNA, tasa_anual_promedio, total_accidentes, poblacion_promedio) %>%
          head(10), 
        n = 10)
  
  return(tasas_promedio)
}

# ============================================
# 4. TASAS POR BARRIO
# ============================================

calcular_tasas_por_barrio <- function(accidentes, poblacion) {
  cat("\n=== CALCULANDO TASAS POR BARRIO ===\n")
  
  # Estandarizar nombres de barrios en accidentes
  accidentes_limpio <- accidentes %>%
    mutate(
      BARRIO_LIMPIO = str_to_upper(str_trim(BARRIO)),
      BARRIO_LIMPIO = str_replace_all(BARRIO_LIMPIO, "[^A-Z0-9 ]", ""),
      BARRIO_LIMPIO = ifelse(BARRIO_LIMPIO == "NO DISPONIBLE", NA, BARRIO_LIMPIO)
    ) %>%
    filter(!is.na(BARRIO_LIMPIO))
  
  # Contar accidentes por barrio (todo el período)
  accidentes_barrio <- accidentes_limpio %>%
    group_by(BARRIO_LIMPIO, COMUNA) %>%
    summarise(
      total_accidentes = n(),
      con_heridos = sum(GRAVEDAD == "Con heridos", na.rm = TRUE),
      con_muertos = sum(GRAVEDAD == "Con muertos", na.rm = TRUE),
      años = n_distinct(year(FECHA)),
      .groups = 'drop'
    )
  
  # Población por barrio (año 2021)
  pob_barrio_2021 <- poblacion$por_barrio %>%
    filter(año == 2021) %>%
    select(barrio, poblacion)
  
  # Unir y calcular tasas
  tasas_barrio <- accidentes_barrio %>%
    left_join(pob_barrio_2021, by = c("BARRIO_LIMPIO" = "barrio")) %>%
    filter(!is.na(poblacion), poblacion > 0) %>%
    mutate(
      # Tasa por 10,000 habitantes por año
      años_observados = años,
      tasa_anual_promedio = (total_accidentes / años_observados / poblacion) * 10000,
      tasa_heridos = (con_heridos / años_observados / poblacion) * 10000,
      tasa_muertos = (con_muertos / años_observados / poblacion) * 10000
    ) %>%
    arrange(desc(tasa_anual_promedio))
  
  cat("✓ Tasas calculadas para", nrow(tasas_barrio), "barrios\n\n")
  
  # Mostrar top 20
  cat("TOP 20 BARRIOS CON MAYOR TASA DE ACCIDENTALIDAD:\n")
  cat("(por cada 10,000 habitantes/año)\n\n")
  print(tasas_barrio %>% 
          select(BARRIO_LIMPIO, COMUNA, tasa_anual_promedio, total_accidentes, poblacion) %>%
          head(20), 
        n = 20)
  
  return(tasas_barrio)
}

# ============================================
# 5. TASAS POR TIPO DE VEHÍCULO
# ============================================

calcular_tasas_vehiculos <- function(accidentes, poblacion) {
  cat("\n=== CALCULANDO TASAS DE INVOLUCRAMIENTO POR VEHÍCULO ===\n")
  
  # Preparar datos de vehículos por comuna
  vehiculos_comuna <- accidentes %>%
    filter(!is.na(COMUNA)) %>%
    group_by(COMUNA) %>%
    summarise(
      motos = sum(MOTO, na.rm = TRUE),
      automoviles = sum(AUTOMOVIL, na.rm = TRUE),
      camionetas = sum(CAMIONETA, na.rm = TRUE),
      camiones = sum(CAMION, na.rm = TRUE),
      buses = sum(BUS, na.rm = TRUE),
      peatones = sum(PEATON, na.rm = TRUE),
      bicicletas = sum(BICICLETA, na.rm = TRUE),
      .groups = 'drop'
    )
  
  # Población por comuna
  pob_2021 <- poblacion$por_comuna %>%
    filter(año == 2021) %>%
    select(comuna, poblacion_total)
  
  # Calcular tasas
  tasas_vehiculos <- vehiculos_comuna %>%
    left_join(pob_2021, by = c("COMUNA" = "comuna")) %>%
    filter(!is.na(poblacion_total), poblacion_total > 0) %>%
    mutate(
      # Tasas por 1,000 habitantes (para vehículos)
      tasa_motos = (motos / poblacion_total) * 1000,
      tasa_autos = (automoviles / poblacion_total) * 1000,
      tasa_camionetas = (camionetas / poblacion_total) * 1000,
      tasa_camiones = (camiones / poblacion_total) * 1000,
      tasa_buses = (buses / poblacion_total) * 1000,
      tasa_peatones = (peatones / poblacion_total) * 1000,
      tasa_bicicletas = (bicicletas / poblacion_total) * 1000
    ) %>%
    select(COMUNA, starts_with("tasa_"), poblacion_total) %>%
    arrange(desc(tasa_motos))
  
  cat("✓ Tasas vehiculares calculadas\n\n")
  
  cat("TOP 10 COMUNAS CON MAYOR TASA DE MOTOCICLETAS INVOLUCRADAS:\n")
  print(tasas_vehiculos %>% select(COMUNA, tasa_motos, poblacion_total) %>% head(10))
  
  return(tasas_vehiculos)
}

# ============================================
# 6. COMPARACIÓN: FRECUENCIAS VS TASAS
# ============================================

comparar_frecuencias_vs_tasas <- function(accidentes, tasas_barrio) {
  cat("\n=== COMPARANDO RANKINGS: FRECUENCIAS VS TASAS ===\n\n")
  
  # Top 10 por frecuencia absoluta
  top_frecuencia <- accidentes %>%
    filter(!is.na(BARRIO)) %>%
    mutate(BARRIO_LIMPIO = str_to_upper(str_trim(BARRIO))) %>%
    group_by(BARRIO_LIMPIO) %>%
    summarise(total = n(), .groups = 'drop') %>%
    arrange(desc(total)) %>%
    head(10) %>%
    mutate(ranking_freq = row_number())
  
  # Top 10 por tasa
  top_tasa <- tasas_barrio %>%
    head(10) %>%
    mutate(ranking_tasa = row_number()) %>%
    select(BARRIO_LIMPIO, ranking_tasa, tasa_anual_promedio, poblacion)
  
  # Comparar
  comparacion <- full_join(top_frecuencia, top_tasa, by = "BARRIO_LIMPIO") %>%
    arrange(ranking_freq)
  
  cat("COMPARACIÓN DE TOP 10:\n")
  cat("(⬆ = sube en ranking por tasa, ⬇ = baja)\n\n")
  print(comparacion)
  
  # Identificar cambios dramáticos
  cambios <- comparacion %>%
    filter(!is.na(ranking_freq) & !is.na(ranking_tasa)) %>%
    mutate(cambio = ranking_freq - ranking_tasa) %>%
    arrange(desc(abs(cambio)))
  
  cat("\n\nMAYORES CAMBIOS EN RANKING:\n")
  print(cambios %>% head(5))
  
  return(comparacion)
}

# ============================================
# 7. EJECUTAR ANÁLISIS COMPLETO
# ============================================

# Ejecutar análisis
cat("\n")
strrep("=", 60)
cat("ANÁLISIS DE TASAS ESTANDARIZADAS POR POBLACIÓN\n")
strrep("=", 60)

# 1. Preparar población
poblacion_data <- preparar_poblacion()

# 2. Tasas por comuna
tasas_comuna <- calcular_tasas_accidentalidad(accidentes, poblacion_data)

# 3. Tasas promedio por comuna
tasas_promedio_comuna <- calcular_tasas_promedio_comuna(tasas_comuna)

# 4. Tasas por barrio
tasas_barrio <- calcular_tasas_por_barrio(accidentes, poblacion_data)

# 5. Tasas por vehículo
tasas_vehiculos <- calcular_tasas_vehiculos(accidentes, poblacion_data)

# 6. Comparación
comparacion <- comparar_frecuencias_vs_tasas(accidentes, tasas_barrio)


# ============================================
# VISUALIZACIONES DE TASAS ESTANDARIZADAS
# ============================================

library(ggplot2)
library(patchwork)

# 1. COMPARACIÓN: Top 10 por Frecuencia vs Top 10 por Tasa
# ============================================

#JJJJJJJJJJJJJJJJJJJJJ
if(!dir.exists("resultados")) {
  dir.create("resultados")
  cat("✓ Carpeta 'resultados/' creada\n")
}

if(!dir.exists("figuras")) {
  dir.create("figuras")
  cat("✓ Carpeta 'figuras/' creada\n")
}
# ============================================
# COMPARACIÓN COMPLETA DE RANKINGS - TODOS LOS BARRIOS
# ============================================

crear_comparacion_rankings_completa <- function(accidentes, tasas_barrio) {
  
  cat("\n=== CREANDO COMPARACIÓN COMPLETA DE RANKINGS ===\n")
  
  # Top por frecuencia absoluta (todos los barrios con accidentes)
  ranking_frecuencia <- accidentes %>%
    filter(!is.na(barrio)) %>%
    mutate(BARRIO_LIMPIO = str_to_upper(str_trim(barrio))) %>%
    group_by(BARRIO_LIMPIO) %>%
    summarise(total_accidentes = n(), .groups = 'drop') %>%
    arrange(desc(total_accidentes)) %>%
    mutate(ranking_freq = row_number())
  
  # Ranking por tasa (todos los barrios con población)
  ranking_tasa <- tasas_barrio %>%
    mutate(ranking_tasa = row_number()) %>%
    select(BARRIO_LIMPIO, ranking_tasa, tasa_anual_promedio, poblacion, total_accidentes)
  
  # Unir ambos rankings
  comparacion_completa <- full_join(ranking_frecuencia, ranking_tasa, 
                                    by = "BARRIO_LIMPIO") %>%
    mutate(
      # Coalesce para tomar el total correcto
      total = coalesce(total_accidentes.y, total_accidentes.x),
      # Calcular cambio en ranking
      cambio_ranking = ifelse(!is.na(ranking_freq) & !is.na(ranking_tasa),
                              ranking_freq - ranking_tasa, NA),
      # Clasificar tipo de barrio
      tipo = case_when(
        !is.na(ranking_freq) & !is.na(ranking_tasa) ~ "En ambos rankings",
        !is.na(ranking_freq) ~ "Solo frecuencia (sin dato población)",
        !is.na(ranking_tasa) ~ "Solo tasa"
      ),
      # Clasificar magnitud del cambio
      categoria_cambio = case_when(
        is.na(cambio_ranking) ~ "No comparable",
        cambio_ranking >= 50 ~ "Subió >50 posiciones",
        cambio_ranking >= 20 ~ "Subió 20-49 posiciones",
        cambio_ranking >= 10 ~ "Subió 10-19 posiciones",
        cambio_ranking > 0 ~ "Subió <10 posiciones",
        cambio_ranking == 0 ~ "Sin cambio",
        cambio_ranking >= -10 ~ "Bajó <10 posiciones",
        cambio_ranking >= -20 ~ "Bajó 10-19 posiciones",
        cambio_ranking >= -50 ~ "Bajó 20-49 posiciones",
        TRUE ~ "Bajó >50 posiciones"
      ),
      # Etiquetar barrios destacados
      destacado = case_when(
        BARRIO_LIMPIO == "RIO DE ORO I" ~ "Río de Oro I (↑↑)",
        BARRIO_LIMPIO == "CENTRO" ~ "Centro (↓)",
        BARRIO_LIMPIO == "PUERTA DEL SOL" ~ "Puerta del Sol (↑↑)",
        BARRIO_LIMPIO == "CABECERA DEL LLANO" ~ "Cabecera (↓↓)",
        abs(cambio_ranking) >= 30 & !is.na(cambio_ranking) ~ paste0(BARRIO_LIMPIO, " (", 
                                                                    ifelse(cambio_ranking > 0, "↑", "↓"), ")"),
        TRUE ~ NA_character_
      )
    ) %>%
    filter(tipo == "En ambos rankings")  # Solo barrios con ambos datos
  
  cat("✓ Barrios en comparación:", nrow(comparacion_completa), "\n")
  cat("✓ Rango de cambio:", 
      range(comparacion_completa$cambio_ranking, na.rm = TRUE)[1], "a",
      range(comparacion_completa$cambio_ranking, na.rm = TRUE)[2], "posiciones\n")
  
  # GRÁFICO 1: Scatter plot completo
  p1 <- ggplot(comparacion_completa, 
               aes(x = ranking_freq, y = ranking_tasa)) +
    # Línea de identidad (sin cambio)
    geom_abline(intercept = 0, slope = 1, linetype = "dashed", 
                color = "gray40", size = 1, alpha = 0.5) +
    # Puntos por categoría de cambio
    geom_point(aes(color = categoria_cambio, size = total), 
               alpha = 0.6) +
    # Etiquetas para barrios destacados
    geom_text_repel(data = filter(comparacion_completa, !is.na(destacado)),
                    aes(label = destacado),
                    size = 3,
                    box.padding = 0.5,
                    point.padding = 0.5,
                    segment.color = "gray50",
                    segment.size = 0.3,
                    max.overlaps = 20,
                    fontface = "bold") +
    # Escala de colores
    scale_color_manual(
      values = c(
        "Subió >50 posiciones" = "#006d2c",
        "Subió 20-49 posiciones" = "#31a354",
        "Subió 10-19 posiciones" = "#74c476",
        "Subió <10 posiciones" = "#bae4b3",
        "Sin cambio" = "#cccccc",
        "Bajó <10 posiciones" = "#fcbba1",
        "Bajó 10-19 posiciones" = "#fc9272",
        "Bajó 20-49 posiciones" = "#fb6a4a",
        "Bajó >50 posiciones" = "#a50f15"
      ),
      name = "Cambio en Ranking"
    ) +
    scale_size_continuous(range = c(1, 8), name = "Total\nAccidentes") +
    labs(
      title = "Comparación Completa: Rankings por Frecuencia vs Tasa",
      subtitle = paste0("Análisis de ", nrow(comparacion_completa), 
                        " barrios con datos de población\n",
                        "Puntos arriba de la línea = más peligrosos por tasa que por frecuencia"),
      x = "Ranking por Frecuencia Absoluta (1 = más accidentes)",
      y = "Ranking por Tasa Estandarizada (1 = más peligroso per cápita)",
      caption = "Nota: Solo incluye barrios con datos de población disponibles"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5),
      legend.position = "right",
      legend.text = element_text(size = 8),
      panel.grid.minor = element_blank()
    ) +
    guides(
      color = guide_legend(override.aes = list(size = 4)),
      size = guide_legend(order = 2)
    )
  
  ggsave("figuras/comparacion_rankings_completa.png", p1, 
         width = 16, height = 12, dpi = 300)
  print(p1)
  
  # GRÁFICO 2: Top cambios positivos y negativos
  top_cambios <- comparacion_completa %>%
    filter(!is.na(cambio_ranking)) %>%
    arrange(desc(abs(cambio_ranking))) %>%
    head(30) %>%
    mutate(
      BARRIO_LIMPIO = reorder(BARRIO_LIMPIO, cambio_ranking),
      direccion = ifelse(cambio_ranking > 0, "Subió", "Bajó")
    )
  
  p2 <- ggplot(top_cambios, aes(x = BARRIO_LIMPIO, y = cambio_ranking, 
                                fill = direccion)) +
    geom_col() +
    geom_hline(yintercept = 0, color = "black", size = 0.5) +
    coord_flip() +
    scale_fill_manual(
      values = c("Subió" = "#31a354", "Bajó" = "#fb6a4a"),
      name = "Dirección"
    ) +
    labs(
      title = "Top 30 Barrios con Mayor Cambio en Ranking",
      subtitle = "Diferencia entre ranking por frecuencia y ranking por tasa",
      x = "",
      y = "Cambio en Posición (positivo = subió en ranking por tasa)",
      caption = "Valores positivos: más peligrosos por tasa que por frecuencia"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5),
      axis.text.y = element_text(size = 8),
      legend.position = "bottom"
    )
  
  ggsave("figuras/top_cambios_ranking.png", p2, 
         width = 12, height = 14, dpi = 300)
  print(p2)
  
  # GRÁFICO 3: Matriz de densidad
  p3 <- ggplot(comparacion_completa, 
               aes(x = ranking_freq, y = ranking_tasa)) +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed", 
                color = "white", size = 1.5) +
    stat_density_2d(aes(fill = after_stat(level)), geom = "polygon", alpha = 0.7) +  # CORREGIDO
    geom_point(alpha = 0.3, size = 1) +
    scale_fill_viridis_c(option = "plasma", name = "Densidad") +
    labs(
      title = "Densidad de Barrios: Rankings por Frecuencia vs Tasa",
      subtitle = "Concentración de barrios en diferentes regiones del gráfico",
      x = "Ranking por Frecuencia",
      y = "Ranking por Tasa"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5)
    )
  
  # ESTADÍSTICAS DE CAMBIOS
  cat("\n=== ESTADÍSTICAS DE CAMBIOS EN RANKING ===\n")
  cat("Media de cambio:", round(mean(comparacion_completa$cambio_ranking, na.rm = TRUE), 1), "\n")
  cat("Mediana de cambio:", median(comparacion_completa$cambio_ranking, na.rm = TRUE), "\n")
  cat("Desviación estándar:", round(sd(comparacion_completa$cambio_ranking, na.rm = TRUE), 1), "\n")
  cat("Máximo cambio positivo:", max(comparacion_completa$cambio_ranking, na.rm = TRUE), 
      "posiciones\n")
  cat("Máximo cambio negativo:", min(comparacion_completa$cambio_ranking, na.rm = TRUE), 
      "posiciones\n")
  
  cat("\nDISTRIBUCIÓN DE CAMBIOS:\n")
  tabla_cambios <- comparacion_completa %>%
    count(categoria_cambio) %>%
    mutate(porcentaje = n / sum(n) * 100) %>%
    arrange(desc(n))
  print(tabla_cambios)
  
  # TOP 10 MAYORES SUBIDAS
  cat("\n\nTOP 10 BARRIOS QUE MÁS SUBIERON:\n")
  top_subidas <- comparacion_completa %>%
    filter(!is.na(cambio_ranking)) %>%
    arrange(desc(cambio_ranking)) %>%
    head(10) %>%
    select(BARRIO_LIMPIO, ranking_freq, ranking_tasa, cambio_ranking, 
           total, poblacion, tasa_anual_promedio)
  print(top_subidas)
  
  # TOP 10 MAYORES BAJADAS
  cat("\n\nTOP 10 BARRIOS QUE MÁS BAJARON:\n")
  top_bajadas <- comparacion_completa %>%
    filter(!is.na(cambio_ranking)) %>%
    arrange(cambio_ranking) %>%
    head(10) %>%
    select(BARRIO_LIMPIO, ranking_freq, ranking_tasa, cambio_ranking, 
           total, poblacion, tasa_anual_promedio)
  print(top_bajadas)
  
  # Guardar resultados
  write.csv(comparacion_completa, "resultados/comparacion_rankings_completa.csv", 
            row.names = FALSE)
  write.csv(top_subidas, "resultados/top_subidas_ranking.csv", row.names = FALSE)
  write.csv(top_bajadas, "resultados/top_bajadas_ranking.csv", row.names = FALSE)
  
  cat("\n✓ Comparación completa finalizada\n")
  cat("✓ Archivos guardados en carpeta 'resultados/'\n")
  
  return(list(
    comparacion = comparacion_completa,
    top_subidas = top_subidas,
    top_bajadas = top_bajadas,
    grafico_principal = p1,
    grafico_cambios = p2,
    grafico_densidad = p3
  ))
}



library(ggrepel)  # Para etiquetas que no se solapan

# Ejecutar
resultado_completo <- crear_comparacion_rankings_completa(accidentes, tasas_barrio)





# ============================================
# GRÁFICO DE CUADRANTES CON BARRIOS ESPECIFICADOS
# ============================================

crear_grafico_cuadrantes_detallado <- function(comparacion_completa) {
  
  cat("\n=== ANÁLISIS DETALLADO POR CUADRANTES ===\n")
  
  # Calcular medianas para dividir cuadrantes
  mediana_freq <- median(comparacion_completa$ranking_freq, na.rm = TRUE)
  mediana_tasa <- median(comparacion_completa$ranking_tasa, na.rm = TRUE)
  
  # Clasificar por cuadrante
  datos_cuadrantes <- comparacion_completa %>%
    mutate(
      cuadrante = case_when(
        ranking_freq <= mediana_freq & ranking_tasa <= mediana_tasa ~ 
          "Q1: Alta frecuencia\nAlta tasa",
        ranking_freq <= mediana_freq & ranking_tasa > mediana_tasa ~ 
          "Q2: Alta frecuencia\nBaja tasa",
        ranking_freq > mediana_freq & ranking_tasa <= mediana_tasa ~ 
          "Q3: Baja frecuencia\nAlta tasa",
        TRUE ~ 
          "Q4: Baja frecuencia\nBaja tasa"
      ),
      cuadrante_num = case_when(
        ranking_freq <= mediana_freq & ranking_tasa <= mediana_tasa ~ 1,
        ranking_freq <= mediana_freq & ranking_tasa > mediana_tasa ~ 2,
        ranking_freq > mediana_freq & ranking_tasa <= mediana_tasa ~ 3,
        TRUE ~ 4
      )
    )
  
  # Análisis por cuadrante
  cat("\n" , rep("=", 70), "\n", sep="")
  cat("CUADRANTE 1: PRIORIDAD MÁXIMA\n")
  cat("(Alta frecuencia + Alta tasa per cápita)\n")
  cat(rep("=", 70), "\n", sep="")
  
  q1 <- datos_cuadrantes %>%
    filter(cuadrante_num == 1) %>%
    arrange(ranking_tasa) %>%
    select(BARRIO_LIMPIO, ranking_freq, ranking_tasa, total, poblacion, tasa_anual_promedio)
  
  cat("\nNúmero de barrios:", nrow(q1), "\n")
  cat("Total accidentes:", sum(q1$total, na.rm = TRUE), "\n")
  cat("Población total:", format(sum(q1$poblacion, na.rm = TRUE), big.mark = ","), "\n")
  cat("\nBARRIOS EN ESTE CUADRANTE:\n")
  print(q1, n = Inf)
  
  cat("\n" , rep("=", 70), "\n", sep="")
  cat("CUADRANTE 2: ALTA FRECUENCIA - BAJA TASA\n")
  cat("(Muchos accidentes pero población grande)\n")
  cat(rep("=", 70), "\n", sep="")
  
  q2 <- datos_cuadrantes %>%
    filter(cuadrante_num == 2) %>%
    arrange(ranking_freq) %>%
    select(BARRIO_LIMPIO, ranking_freq, ranking_tasa, total, poblacion, tasa_anual_promedio)
  
  cat("\nNúmero de barrios:", nrow(q2), "\n")
  cat("Total accidentes:", sum(q2$total, na.rm = TRUE), "\n")
  cat("Población total:", format(sum(q2$poblacion, na.rm = TRUE), big.mark = ","), "\n")
  cat("\nBARRIOS EN ESTE CUADRANTE:\n")
  print(q2, n = Inf)
  
  cat("\n" , rep("=", 70), "\n", sep="")
  cat("CUADRANTE 3: BAJA FRECUENCIA - ALTA TASA\n")
  cat("(Pocos accidentes pero población pequeña - alta tasa per cápita)\n")
  cat(rep("=", 70), "\n", sep="")
  
  q3 <- datos_cuadrantes %>%
    filter(cuadrante_num == 3) %>%
    arrange(ranking_tasa) %>%
    select(BARRIO_LIMPIO, ranking_freq, ranking_tasa, total, poblacion, tasa_anual_promedio)
  
  cat("\nNúmero de barrios:", nrow(q3), "\n")
  cat("Total accidentes:", sum(q3$total, na.rm = TRUE), "\n")
  cat("Población total:", format(sum(q3$poblacion, na.rm = TRUE), big.mark = ","), "\n")
  cat("\nBARRIOS EN ESTE CUADRANTE:\n")
  print(q3, n = Inf)
  
  cat("\n" , rep("=", 70), "\n", sep="")
  cat("CUADRANTE 4: BAJO RIESGO\n")
  cat("(Baja frecuencia + Baja tasa)\n")
  cat(rep("=", 70), "\n", sep="")
  
  q4 <- datos_cuadrantes %>%
    filter(cuadrante_num == 4) %>%
    arrange(desc(poblacion)) %>%
    select(BARRIO_LIMPIO, ranking_freq, ranking_tasa, total, poblacion, tasa_anual_promedio)
  
  cat("\nNúmero de barrios:", nrow(q4), "\n")
  cat("Total accidentes:", sum(q4$total, na.rm = TRUE), "\n")
  cat("Población total:", format(sum(q4$poblacion, na.rm = TRUE), big.mark = ","), "\n")
  cat("\nBARRIOS EN ESTE CUADRANTE (top 20):\n")
  print(head(q4, 20))
  
  # Guardar listas completas
  write.csv(q1, "resultados/cuadrante_1_prioridad_maxima.csv", row.names = FALSE)
  write.csv(q2, "resultados/cuadrante_2_alta_frecuencia.csv", row.names = FALSE)
  write.csv(q3, "resultados/cuadrante_3_alta_tasa.csv", row.names = FALSE)
  write.csv(q4, "resultados/cuadrante_4_bajo_riesgo.csv", row.names = FALSE)
  
  cat("\n✓ Listas completas guardadas en carpeta 'resultados/'\n")
  
  # ============================================
  # GRÁFICO PRINCIPAL CON ETIQUETAS POR CUADRANTE
  # ============================================
  
  # Seleccionar barrios destacados de cada cuadrante
  barrios_destacados <- bind_rows(
    q1 %>% head(5) %>% mutate(grupo = "Q1 (Top 5)"),
    q2 %>% head(3) %>% mutate(grupo = "Q2 (Top 3)"),
    q3 %>% head(5) %>% mutate(grupo = "Q3 (Top 5)"),
    q4 %>% head(3) %>% mutate(grupo = "Q4 (Top 3)")
  )
  
  # Unir con datos completos
  datos_cuadrantes <- datos_cuadrantes %>%
    left_join(barrios_destacados %>% select(BARRIO_LIMPIO, grupo), 
              by = "BARRIO_LIMPIO")
  
  p1 <- ggplot(datos_cuadrantes, aes(x = ranking_freq, y = ranking_tasa)) +
    # Líneas de cuadrantes
    geom_vline(xintercept = mediana_freq, linetype = "solid", 
               color = "gray30", size = 1.2) +
    geom_hline(yintercept = mediana_tasa, linetype = "solid", 
               color = "gray30", size = 1.2) +
    # Puntos coloreados por cuadrante
    geom_point(aes(color = cuadrante, size = total), alpha = 0.6) +
    # Etiquetas para barrios destacados
    geom_text_repel(data = filter(datos_cuadrantes, !is.na(grupo)),
                    aes(label = BARRIO_LIMPIO),
                    size = 2.5,
                    box.padding = 0.5,
                    point.padding = 0.3,
                    segment.color = "gray50",
                    segment.size = 0.3,
                    max.overlaps = 30,
                    fontface = "bold",
                    force = 2) +
    # Etiquetas de cuadrantes (más grandes y claras)
    annotate("rect", 
             xmin = 0, xmax = mediana_freq, 
             ymin = 0, ymax = mediana_tasa,
             alpha = 0.05, fill = "#d73027") +
    annotate("rect", 
             xmin = 0, xmax = mediana_freq, 
             ymin = mediana_tasa, ymax = max(datos_cuadrantes$ranking_tasa),
             alpha = 0.05, fill = "#4575b4") +
    annotate("rect", 
             xmin = mediana_freq, xmax = max(datos_cuadrantes$ranking_freq), 
             ymin = 0, ymax = mediana_tasa,
             alpha = 0.05, fill = "#fdae61") +
    annotate("rect", 
             xmin = mediana_freq, xmax = max(datos_cuadrantes$ranking_freq), 
             ymin = mediana_tasa, ymax = max(datos_cuadrantes$ranking_tasa),
             alpha = 0.05, fill = "#91bfdb") +
    annotate("text", x = mediana_freq*0.25, y = mediana_tasa*0.15, 
             label = "CUADRANTE 1\nPRIORIDAD MÁXIMA\n(Alta frecuencia + Alta tasa)", 
             size = 4, fontface = "bold", color = "#d73027") +
    annotate("text", x = mediana_freq*0.25, y = mediana_tasa*1.7, 
             label = "CUADRANTE 2\nGran Población\n(Alta frecuencia + Baja tasa)", 
             size = 3.5, fontface = "bold", color = "#4575b4") +
    annotate("text", x = mediana_freq*1.6, y = mediana_tasa*0.15, 
             label = "CUADRANTE 3\nPoblación Pequeña\n(Baja frecuencia + Alta tasa)", 
             size = 3.5, fontface = "bold", color = "#f46d43") +
    annotate("text", x = mediana_freq*1.6, y = mediana_tasa*1.7, 
             label = "CUADRANTE 4\nBAJO RIESGO\n(Baja frecuencia + Baja tasa)", 
             size = 3.5, fontface = "bold", color = "#74add1") +
    scale_color_manual(
      values = c(
        "Q1: Alta frecuencia\nAlta tasa" = "#d73027",
        "Q2: Alta frecuencia\nBaja tasa" = "#4575b4",
        "Q3: Baja frecuencia\nAlta tasa" = "#fdae61",
        "Q4: Baja frecuencia\nBaja tasa" = "#91bfdb"
      ),
      name = "Cuadrante"
    ) +
    scale_size_continuous(range = c(1, 10), name = "Total\nAccidentes") +
    labs(
      title = "Análisis por Cuadrantes: Estrategia de Priorización",
      subtitle = paste0("Mediana ranking frecuencia = ", round(mediana_freq), 
                        " | Mediana ranking tasa = ", round(mediana_tasa),
                        "\nBarrios destacados etiquetados por cuadrante"),
      x = "Ranking por Frecuencia Absoluta (1 = más accidentes)",
      y = "Ranking por Tasa Estandarizada (1 = más peligroso per cápita)",
      caption = paste0("Q1: ", nrow(q1), " barrios | Q2: ", nrow(q2), 
                       " barrios | Q3: ", nrow(q3), " barrios | Q4: ", nrow(q4), " barrios")
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 9, hjust = 0.5),
      plot.caption = element_text(size = 9, hjust = 0.5),
      legend.position = "right",
      panel.grid.minor = element_blank()
    )
  
  ggsave("figuras/cuadrantes_detallado.png", p1, 
         width = 16, height = 12, dpi = 300)
  print(p1)
  
  # ============================================
  # GRÁFICO 2: BARRAS POR CUADRANTE
  # ============================================
  
  resumen_cuadrantes <- datos_cuadrantes %>%
    group_by(cuadrante) %>%
    summarise(
      n_barrios = n(),
      total_accidentes = sum(total, na.rm = TRUE),
      poblacion_total = sum(poblacion, na.rm = TRUE),
      tasa_promedio = mean(tasa_anual_promedio, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    mutate(
      cuadrante = factor(cuadrante, 
                         levels = c("Q1: Alta frecuencia\nAlta tasa",
                                    "Q2: Alta frecuencia\nBaja tasa",
                                    "Q3: Baja frecuencia\nAlta tasa",
                                    "Q4: Baja frecuencia\nBaja tasa"))
    )
  
  p2 <- ggplot(resumen_cuadrantes, aes(x = cuadrante, y = n_barrios, fill = cuadrante)) +
    geom_col(alpha = 0.8) +
    geom_text(aes(label = paste0(n_barrios, " barrios\n",
                                 format(total_accidentes, big.mark = ","), " acc.\n",
                                 format(poblacion_total, big.mark = ","), " hab.")),
              vjust = -0.5, size = 3.5, fontface = "bold") +
    scale_fill_manual(
      values = c(
        "Q1: Alta frecuencia\nAlta tasa" = "#d73027",
        "Q2: Alta frecuencia\nBaja tasa" = "#4575b4",
        "Q3: Baja frecuencia\nAlta tasa" = "#fdae61",
        "Q4: Baja frecuencia\nBaja tasa" = "#91bfdb"
      )
    ) +
    labs(
      title = "Distribución de Barrios por Cuadrante",
      subtitle = "Número de barrios, accidentes totales y población",
      x = "",
      y = "Número de Barrios"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5),
      legend.position = "none",
      axis.text.x = element_text(size = 10)
    ) +
    coord_cartesian(ylim = c(0, max(resumen_cuadrantes$n_barrios) * 1.2))
  
  ggsave("figuras/barras_cuadrantes.png", p2, 
         width = 12, height = 8, dpi = 300)
  print(p2)
  
  # ============================================
  # GRÁFICO 3: TOP 10 DE CADA CUADRANTE
  # ============================================
  
  top_por_cuadrante <- bind_rows(
    q1 %>% head(10) %>% mutate(cuadrante = "Q1: Prioridad Máxima"),
    q2 %>% head(10) %>% mutate(cuadrante = "Q2: Gran Población"),
    q3 %>% head(10) %>% mutate(cuadrante = "Q3: Población Pequeña"),
    q4 %>% head(10) %>% mutate(cuadrante = "Q4: Bajo Riesgo")
  ) %>%
    mutate(
      BARRIO_LIMPIO = reorder_within(BARRIO_LIMPIO, tasa_anual_promedio, cuadrante)
    )
  
  p3 <- ggplot(top_por_cuadrante, 
               aes(x = BARRIO_LIMPIO, y = tasa_anual_promedio, fill = cuadrante)) +
    geom_col() +
    coord_flip() +
    facet_wrap(~cuadrante, scales = "free_y", ncol = 2) +
    scale_x_reordered() +
    scale_fill_manual(
      values = c(
        "Q1: Prioridad Máxima" = "#d73027",
        "Q2: Gran Población" = "#4575b4",
        "Q3: Población Pequeña" = "#fdae61",
        "Q4: Bajo Riesgo" = "#91bfdb"
      )
    ) +
    labs(
      title = "Top 10 Barrios por Cuadrante",
      subtitle = "Ordenados por tasa de accidentalidad",
      x = "",
      y = "Tasa por 10,000 habitantes/año"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5),
      legend.position = "none",
      axis.text.y = element_text(size = 7),
      strip.text = element_text(face = "bold", size = 10)
    )
  
  ggsave("figuras/top10_por_cuadrante.png", p3, 
         width = 14, height = 12, dpi = 300)
  print(p3)
  
  cat("\n✓ Análisis por cuadrantes completado\n")
  cat("✓ 3 gráficos generados\n")
  cat("✓ 4 archivos CSV con listas completas\n")
  
  return(list(
    datos = datos_cuadrantes,
    q1 = q1,
    q2 = q2,
    q3 = q3,
    q4 = q4,
    resumen = resumen_cuadrantes,
    grafico_principal = p1,
    grafico_barras = p2,
    grafico_top10 = p3
  ))
}

# ============================================
# FUNCIÓN AUXILIAR PARA FACET_WRAP
# ============================================

# Necesitas esta función auxiliar para el gráfico 3
reorder_within <- function(x, by, within, fun = mean, sep = "___", ...) {
  new_x <- paste(x, within, sep = sep)
  stats::reorder(new_x, by, FUN = fun)
}

scale_x_reordered <- function(..., sep = "___") {
  reg <- paste0(sep, ".+$")
  ggplot2::scale_x_discrete(labels = function(x) gsub(reg, "", x), ...)
}

# ============================================
# EJECUTAR
# ============================================

resultado_cuadrantes <- crear_grafico_cuadrantes_detallado(resultado_completo$comparacion)
#JJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJJj

crear_comparacion_rankings <- function(comparacion) {
  
  # Preparar datos para gráfico
  datos_grafico <- comparacion %>%
    filter(!is.na(ranking_freq) | !is.na(ranking_tasa)) %>%
    mutate(
      en_ambos = !is.na(ranking_freq) & !is.na(ranking_tasa),
      tipo = case_when(
        en_ambos ~ "En ambos rankings",
        !is.na(ranking_freq) ~ "Solo frecuencia",
        !is.na(ranking_tasa) ~ "Solo tasa"
      )
    )
  
  # Gráfico comparativo
  p <- ggplot(datos_grafico, aes(x = ranking_freq, y = ranking_tasa)) +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed", 
                color = "gray60", size = 1) +
    geom_point(aes(color = tipo, size = total), alpha = 0.7) +
    geom_text(aes(label = BARRIO_LIMPIO), 
              vjust = -0.8, hjust = 0.5, size = 3, check_overlap = TRUE) +
    scale_color_manual(values = c("En ambos rankings" = "#d7191c",
                                  "Solo frecuencia" = "#2b83ba",
                                  "Solo tasa" = "#fdae61")) +
    scale_size_continuous(range = c(3, 10)) +
    labs(
      title = "Comparación de Rankings: Frecuencia Absoluta vs Tasa por Población",
      subtitle = "Barrios arriba de la línea son más peligrosos por tasa que por frecuencia",
      x = "Ranking por Frecuencia Absoluta (1 = más accidentes)",
      y = "Ranking por Tasa (1 = más peligroso per cápita)",
      color = "Clasificación",
      size = "Total accidentes",
      caption = "Río de Oro I: el cambio más dramático (ranking 8 → 1)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5),
      legend.position = "bottom"
    ) +
    coord_fixed(ratio = 1)
  
  ggsave("figuras/comparacion_rankings.png", p, width = 12, height = 10, dpi = 300)
  print(p)
  
  return(p)
}

# 2. GRÁFICO: Top 20 Barrios por Tasa
# ============================================

graficar_top_barrios_tasa <- function(tasas_barrio) {
  
  top_20 <- tasas_barrio %>%
    head(20) %>%
    mutate(
      BARRIO_LIMPIO = reorder(BARRIO_LIMPIO, tasa_anual_promedio),
      categoria = case_when(
        tasa_anual_promedio >= 300 ~ "Extremo (≥300)",
        tasa_anual_promedio >= 200 ~ "Muy alto (200-299)",
        tasa_anual_promedio >= 150 ~ "Alto (150-199)",
        TRUE ~ "Moderado (100-149)"
      )
    )
  
  p <- ggplot(top_20, aes(x = BARRIO_LIMPIO, y = tasa_anual_promedio, fill = categoria)) +
    geom_col() +
    geom_text(aes(label = round(tasa_anual_promedio, 1)), 
              hjust = -0.1, size = 3) +
    coord_flip(ylim = c(0, max(top_20$tasa_anual_promedio) * 1.1)) +
    scale_fill_manual(
      values = c("Extremo (≥300)" = "#a50026",
                 "Muy alto (200-299)" = "#f46d43",
                 "Alto (150-199)" = "#fdae61",
                 "Moderado (100-149)" = "#fee090")
    ) +
    labs(
      title = "Top 20 Barrios con Mayor Tasa de Accidentalidad",
      subtitle = "Accidentes por cada 10,000 habitantes por año (2012-2023)",
      x = "",
      y = "Tasa por 10,000 habitantes/año",
      fill = "Nivel de Riesgo",
      caption = "Nota: Tasas estandarizadas eliminan sesgo por tamaño poblacional"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 11),
      legend.position = "bottom",
      axis.text.y = element_text(size = 9)
    )
  
  ggsave("figuras/top_20_barrios_tasa.png", p, width = 12, height = 10, dpi = 300)
  print(p)
  
  return(p)
}

# 3. GRÁFICO: Comparación Directa de un Barrio
# ============================================

graficar_caso_rio_de_oro <- function() {
  
  datos_comparacion <- data.frame(
    barrio = c("RÍO DE ORO I", "RÍO DE ORO I", "CENTRO", "CENTRO"),
    metrica = rep(c("Ranking\npor Frecuencia", "Ranking\npor Tasa"), 2),
    valor = c(8, 1, 1, 5),
    accidentes = c(1136, 1136, 3861, 3861),
    poblacion = c(1053, 1053, 8816, 8816)
  )
  
  p <- ggplot(datos_comparacion, aes(x = metrica, y = valor, fill = barrio)) +
    geom_col(position = "dodge", width = 0.7) +
    geom_text(aes(label = paste0("#", valor)), 
              position = position_dodge(width = 0.7),
              vjust = -0.5, size = 5, fontface = "bold") +
    scale_y_reverse(breaks = 1:10) +
    scale_fill_manual(values = c("RÍO DE ORO I" = "#d7191c", 
                                 "CENTRO" = "#2b83ba")) +
    labs(
      title = "El Sesgo Poblacional: Caso Río de Oro I vs Centro",
      subtitle = "Cómo cambia el ranking al ajustar por población",
      x = "",
      y = "Posición en el Ranking (1 = peor)",
      fill = "Barrio",
      caption = paste0("Río de Oro I: 1,136 accidentes / 1,053 habitantes\n",
                       "Centro: 3,861 accidentes / 8,816 habitantes")
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5),
      legend.position = "bottom",
      axis.text.x = element_text(size = 11)
    )
  
  ggsave("figuras/caso_rio_de_oro.png", p, width = 10, height = 7, dpi = 300)
  print(p)
  
  return(p)
}

# 4. HEATMAP: Tasas por Comuna
# ============================================

graficar_heatmap_tasas_comuna <- function(tasas_promedio_comuna) {
  
  tasas_orden <- tasas_promedio_comuna %>%
    arrange(desc(tasa_anual_promedio)) %>%
    mutate(
      COMUNA = reorder(COMUNA, tasa_anual_promedio),
      categoria = cut(tasa_anual_promedio,
                      breaks = c(0, 30, 50, 70, 100, 300),
                      labels = c("Bajo", "Moderado", "Alto", "Muy Alto", "Extremo"))
    )
  
  p <- ggplot(tasas_orden, aes(x = 1, y = COMUNA, fill = tasa_anual_promedio)) +
    geom_tile(color = "white", size = 1) +
    geom_text(aes(label = round(tasa_anual_promedio, 1)), 
              color = "white", fontface = "bold", size = 4) +
    scale_fill_gradientn(
      colors = c("#ffffcc", "#ffeda0", "#fed976", "#feb24c", 
                 "#fd8d3c", "#fc4e2a", "#e31a1c", "#bd0026", "#800026"),
      name = "Tasa por\n10,000 hab/año"
    ) +
    labs(
      title = "Tasa de Accidentalidad por Comuna (Estandarizada por Población)",
      subtitle = "Bucaramanga 2012-2023",
      x = "",
      y = ""
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5),
      axis.text.x = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank()
    )
  
  ggsave("figuras/heatmap_tasas_comuna.png", p, width = 10, height = 12, dpi = 300)
  print(p)
  
  return(p)
}

# 5. GRÁFICO: Tasas de Vehículos por Comuna
# ============================================

graficar_tasas_vehiculos <- function(tasas_vehiculos) {
  
  # Preparar datos en formato largo
  tasas_long <- tasas_vehiculos %>%
    select(COMUNA, tasa_motos, tasa_autos, tasa_peatones, tasa_bicicletas) %>%
    pivot_longer(-COMUNA, names_to = "tipo", values_to = "tasa") %>%
    mutate(
      tipo = case_when(
        tipo == "tasa_motos" ~ "Motocicletas",
        tipo == "tasa_autos" ~ "Automóviles",
        tipo == "tasa_peatones" ~ "Peatones",
        tipo == "tasa_bicicletas" ~ "Bicicletas"
      )
    )
  
  # Top 10 comunas por tasa de motos
  top_comunas <- tasas_vehiculos %>%
    arrange(desc(tasa_motos)) %>%
    head(10) %>%
    pull(COMUNA)
  
  datos_grafico <- tasas_long %>%
    filter(COMUNA %in% top_comunas) %>%
    mutate(COMUNA = factor(COMUNA, levels = top_comunas))
  
  p <- ggplot(datos_grafico, aes(x = COMUNA, y = tasa, fill = tipo)) +
    geom_col(position = "dodge") +
    coord_flip() +
    scale_fill_viridis_d(option = "D") +
    labs(
      title = "Tasas de Involucramiento por Tipo de Vehículo (Top 10 Comunas)",
      subtitle = "Vehículos involucrados por 1,000 habitantes",
      x = "",
      y = "Tasa por 1,000 habitantes",
      fill = "Tipo de Vehículo"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 11),
      legend.position = "bottom"
    )
  
  ggsave("figuras/tasas_vehiculos_comuna.png", p, width = 12, height = 8, dpi = 300)
  print(p)
  
  return(p)
}

# ============================================
# EJECUTAR TODAS LAS VISUALIZACIONES
# ============================================

cat("\n=== GENERANDO VISUALIZACIONES ===\n\n")

# 1. Comparación de rankings
p1 <- crear_comparacion_rankings(comparacion)

# 2. Top 20 barrios por tasa
p2 <- graficar_top_barrios_tasa(tasas_barrio)

# 3. Caso Río de Oro
p3 <- graficar_caso_rio_de_oro()

# 4. Heatmap comunas
p4 <- graficar_heatmap_tasas_comuna(tasas_promedio_comuna)

# 5. Tasas de vehículos
p5 <- graficar_tasas_vehiculos(tasas_vehiculos)






# =============================================================================
# CÓDIGO PARA GENERAR LOS MAPAS ESPACIALES 
# =============================================================================

# Cargar librerías necesarias
library(sf)
library(tidyverse)
library(viridis)
library(patchwork)
library(RColorBrewer)
library(ggrepel)   # necesario para algunas etiquetas

# -----------------------------------------------------------------------------
# 1. PREPARACIÓN DE DATOS ESPACIALES (con manejo de NULL y columnas faltantes)
# -----------------------------------------------------------------------------
preparar_datos_espaciales <- function(barrios_sf, tasas_barrio, comparacion) {
  
  cat("\n=== PREPARANDO DATOS ESPACIALES ===\n")
  
  # Verificar que tasas_barrio no sea NULL
  if (is.null(tasas_barrio)) stop("El objeto 'tasas_barrio' es NULL. No se puede continuar.")
  
  # Limpiar nombres en shapefile
  barrios_limpio <- barrios_sf %>%
    mutate(
      NOMBRE_LIMPIO = str_to_upper(str_trim(NOMBRE)),
      NOMBRE_LIMPIO = str_replace_all(NOMBRE_LIMPIO, "[^A-Z0-9 ]", "")
    )
  
  # Unir con tasas
  barrios_tasas <- barrios_limpio %>%
    left_join(tasas_barrio, by = c("NOMBRE_LIMPIO" = "BARRIO_LIMPIO"))
  
  # Unir con comparación solo si existe y tiene columnas útiles
  if (!is.null(comparacion) && nrow(comparacion) > 0) {
    # Columnas que esperamos (algunas pueden no existir)
    cols_disponibles <- intersect(
      c("BARRIO_LIMPIO", "ranking_freq", "ranking_tasa", "cambio_ranking"),
      names(comparacion)
    )
    if (length(cols_disponibles) >= 2) {  # al menos BARRIO_LIMPIO y una más
      barrios_tasas <- barrios_tasas %>%
        left_join(comparacion %>% select(all_of(cols_disponibles)),
                  by = c("NOMBRE_LIMPIO" = "BARRIO_LIMPIO"))
      cat("  - Información de comparación añadida.\n")
    } else {
      warning("El data.frame 'comparacion' no tiene columnas útiles. Se omitirá.")
      barrios_tasas <- barrios_tasas %>%
        mutate(ranking_freq = NA, ranking_tasa = NA, cambio_ranking = NA)
    }
  } else {
    cat("  - No se proporcionó 'comparacion'. Las columnas de ranking se crearán vacías.\n")
    barrios_tasas <- barrios_tasas %>%
      mutate(ranking_freq = NA, ranking_tasa = NA, cambio_ranking = NA)
  }
  
  # Crear categorías de riesgo basadas en TASAS
  barrios_tasas <- barrios_tasas %>%
    mutate(
      tasa_anual_promedio = replace_na(tasa_anual_promedio, 0),
      total_accidentes = replace_na(total_accidentes, 0),
      
      categoria_riesgo_tasa = case_when(
        tasa_anual_promedio == 0 ~ "Sin accidentes",
        tasa_anual_promedio < 10 ~ "Muy bajo (<10)",
        tasa_anual_promedio < 30 ~ "Bajo (10-30)",
        tasa_anual_promedio < 60 ~ "Medio (30-60)",
        tasa_anual_promedio < 100 ~ "Alto (60-100)",
        TRUE ~ "Muy alto (>100)"
      ),
      
      categoria_riesgo_freq = case_when(
        total_accidentes == 0 ~ "Sin accidentes",
        total_accidentes <= 50 ~ "Bajo (1-50)",
        total_accidentes <= 150 ~ "Medio (51-150)",
        total_accidentes <= 300 ~ "Alto (151-300)",
        TRUE ~ "Muy alto (>300)"
      ),
      
      categoria_riesgo_tasa = factor(categoria_riesgo_tasa,
                                     levels = c("Sin accidentes", "Muy bajo (<10)", 
                                                "Bajo (10-30)", "Medio (30-60)",
                                                "Alto (60-100)", "Muy alto (>100)")),
      
      categoria_riesgo_freq = factor(categoria_riesgo_freq,
                                     levels = c("Sin accidentes", "Bajo (1-50)", 
                                                "Medio (51-150)", "Alto (151-300)",
                                                "Muy alto (>300)"))
    )
  
  cat("✓ Datos espaciales preparados\n")
  cat("  - Barrios totales:", nrow(barrios_tasas), "\n")
  cat("  - Barrios con datos:", sum(!is.na(barrios_tasas$tasa_anual_promedio)), "\n")
  
  return(barrios_tasas)
}


# -----------------------------------------------------------------------------
# 2. MAPA 1: TASAS POR BARRIO (COROPLÉTICO)
# -----------------------------------------------------------------------------
crear_mapa_tasas <- function(barrios_tasas) {
  
  cat("\n=== GENERANDO MAPA 1: TASAS POR BARRIO ===\n")
  
  p <- ggplot(barrios_tasas) +
    geom_sf(aes(fill = tasa_anual_promedio), color = "white", size = 0.1) +
    scale_fill_viridis(
      option = "plasma",
      name = "Tasa por\n10,000 hab/año",
      na.value = "grey90",
      limits = c(0, NA),
      breaks = c(0, 25, 50, 100, 200, 400, 800),
      labels = c("0", "25", "50", "100", "200", "400", "800+")
    ) +
    labs(
      title = "Tasa de Accidentalidad por Barrio",
      subtitle = "Accidentes por 10,000 habitantes/año (2012-2023)",
      caption = "Fuente: Secretaría de Tránsito de Bucaramanga | DANE 2021"
    ) +
    theme_void() +
    theme(
      plot.title = element_text(face = "bold", size = 16, hjust = 0.5, margin = margin(b = 5)),
      plot.subtitle = element_text(size = 12, hjust = 0.5, margin = margin(b = 15)),
      plot.caption = element_text(size = 9, hjust = 0.5, margin = margin(t = 10)),
      legend.position = "right",
      legend.title = element_text(face = "bold", size = 11),
      legend.text = element_text(size = 9),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )
  
  # Crear carpeta si no existe
  if (!dir.exists("figuras")) dir.create("figuras", recursive = TRUE)
  ggsave("figuras/mapa_tasas_coropletico.png", p, 
         width = 12, height = 10, dpi = 300, bg = "white")
  
  cat("✓ Mapa 1 generado: mapa_tasas_coropletico.png\n")
  return(p)
}

# -----------------------------------------------------------------------------
# 3. MAPA 2: CATEGORÍAS DE RIESGO
# -----------------------------------------------------------------------------
crear_mapa_categorias_riesgo <- function(barrios_tasas) {
  
  cat("\n=== GENERANDO MAPA 2: CATEGORÍAS DE RIESGO ===\n")
  
  colores_riesgo <- c(
    "Sin accidentes" = "#f7f7f7",
    "Muy bajo (<10)" = "#d4f1f4",
    "Bajo (10-30)" = "#75E6DA",
    "Medio (30-60)" = "#189AB4",
    "Alto (60-100)" = "#F46036",
    "Muy alto (>100)" = "#8B0000"
  )
  
  p <- ggplot(barrios_tasas) +
    geom_sf(aes(fill = categoria_riesgo_tasa), color = "white", size = 0.2) +
    scale_fill_manual(
      values = colores_riesgo,
      name = "Categoría de Riesgo\n(basada en tasa)",
      drop = FALSE
    ) +
    labs(
      title = "Categorización de Riesgo por Tasa de Accidentalidad",
      subtitle = "Clasificación basada en tasa estandarizada por población",
      caption = "Fuente: Secretaría de Tránsito de Bucaramanga | DANE 2021"
    ) +
    theme_void() +
    theme(
      plot.title = element_text(face = "bold", size = 16, hjust = 0.5, margin = margin(b = 5)),
      plot.subtitle = element_text(size = 12, hjust = 0.5, margin = margin(b = 15)),
      plot.caption = element_text(size = 9, hjust = 0.5, margin = margin(t = 10)),
      legend.position = "right",
      legend.title = element_text(face = "bold", size = 11),
      legend.text = element_text(size = 9),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )
  
  if (!dir.exists("figuras")) dir.create("figuras", recursive = TRUE)
  ggsave("figuras/mapa_categorias_riesgo_tasas.png", p, 
         width = 12, height = 10, dpi = 300, bg = "white")
  
  # Tabla resumen
  resumen <- barrios_tasas %>%
    st_drop_geometry() %>%
    group_by(categoria_riesgo_tasa) %>%
    summarise(
      n_barrios = n(),
      total_accidentes = sum(total_accidentes, na.rm = TRUE),
      poblacion_total = sum(poblacion, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    mutate(
      porcentaje_barrios = n_barrios / sum(n_barrios) * 100,
      porcentaje_accidentes = total_accidentes / sum(total_accidentes) * 100
    )
  
  cat("\nDISTRIBUCIÓN POR CATEGORÍA DE RIESGO:\n")
  print(resumen)
  
  if (!dir.exists("resultados")) dir.create("resultados", recursive = TRUE)
  write.csv(resumen, "resultados/resumen_categorias_riesgo_tasas.csv", row.names = FALSE)
  
  cat("✓ Mapa 2 generado: mapa_categorias_riesgo_tasas.png\n")
  return(list(mapa = p, resumen = resumen))
}

# -----------------------------------------------------------------------------
# 4. MAPA 3: CUADRANTES DE PRIORIZACIÓN
# -----------------------------------------------------------------------------
crear_mapa_cuadrantes <- function(barrios_tasas) {
  
  cat("\n=== GENERANDO MAPA 3: CUADRANTES DE PRIORIZACIÓN ===\n")
  
  # Verificar que existan las columnas necesarias
  if (!all(c("ranking_freq", "ranking_tasa") %in% names(barrios_tasas))) {
    cat("  ⚠️  Las columnas 'ranking_freq' y/o 'ranking_tasa' no existen. No se puede generar el mapa de cuadrantes.\n")
    return(NULL)
  }
  
  # Calcular medianas
  mediana_freq <- median(barrios_tasas$ranking_freq, na.rm = TRUE)
  mediana_tasa <- median(barrios_tasas$ranking_tasa, na.rm = TRUE)
  
  # Asignar cuadrantes
  barrios_tasas <- barrios_tasas %>%
    mutate(
      cuadrante_num = case_when(
        ranking_freq <= mediana_freq & ranking_tasa <= mediana_tasa ~ 1,
        ranking_freq <= mediana_freq & ranking_tasa > mediana_tasa ~ 2,
        ranking_freq > mediana_freq & ranking_tasa <= mediana_tasa ~ 3,
        TRUE ~ 4
      ),
      cuadrante_label = case_when(
        cuadrante_num == 1 ~ "Q1: Prioridad Máxima\n(Alta frec. + Alta tasa)",
        cuadrante_num == 2 ~ "Q2: Gran Población\n(Alta frec. + Baja tasa)",
        cuadrante_num == 3 ~ "Q3: Población Pequeña\n(Baja frec. + Alta tasa)",
        cuadrante_num == 4 ~ "Q4: Bajo Riesgo\n(Baja frec. + Baja tasa)",
        TRUE ~ "Sin datos"
      ),
      cuadrante_label = factor(cuadrante_label,
                               levels = c("Q1: Prioridad Máxima\n(Alta frec. + Alta tasa)",
                                          "Q2: Gran Población\n(Alta frec. + Baja tasa)",
                                          "Q3: Población Pequeña\n(Baja frec. + Alta tasa)",
                                          "Q4: Bajo Riesgo\n(Baja frec. + Baja tasa)",
                                          "Sin datos"))
    )
  
  colores_cuadrantes <- c(
    "Q1: Prioridad Máxima\n(Alta frec. + Alta tasa)" = "#d73027",
    "Q2: Gran Población\n(Alta frec. + Baja tasa)" = "#4575b4",
    "Q3: Población Pequeña\n(Baja frec. + Alta tasa)" = "#fdae61",
    "Q4: Bajo Riesgo\n(Baja frec. + Baja tasa)" = "#91bfdb",
    "Sin datos" = "#f0f0f0"
  )
  
  p <- ggplot(barrios_tasas) +
    geom_sf(aes(fill = cuadrante_label), color = "white", size = 0.2) +
    scale_fill_manual(
      values = colores_cuadrantes,
      name = "Cuadrante",
      drop = FALSE
    ) +
    labs(
      title = "Estrategia de Priorización por Cuadrantes",
      subtitle = "Clasificación basada en ranking de frecuencia vs. ranking de tasa",
      caption = paste0("Mediana ranking frecuencia = ", round(mediana_freq), 
                       " | Mediana ranking tasa = ", round(mediana_tasa))
    ) +
    theme_void() +
    theme(
      plot.title = element_text(face = "bold", size = 16, hjust = 0.5, margin = margin(b = 5)),
      plot.subtitle = element_text(size = 12, hjust = 0.5, margin = margin(b = 15)),
      plot.caption = element_text(size = 9, hjust = 0.5, margin = margin(t = 10)),
      legend.position = "right",
      legend.title = element_text(face = "bold", size = 11),
      legend.text = element_text(size = 8),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )
  
  if (!dir.exists("figuras")) dir.create("figuras", recursive = TRUE)
  ggsave("figuras/mapa_cuadrantes_priorizacion.png", p, 
         width = 12, height = 10, dpi = 300, bg = "white")
  
  # Tabla resumen
  resumen <- barrios_tasas %>%
    st_drop_geometry() %>%
    group_by(cuadrante_label) %>%
    summarise(
      n_barrios = n(),
      total_accidentes = sum(total_accidentes, na.rm = TRUE),
      poblacion_total = sum(poblacion, na.rm = TRUE),
      tasa_promedio = mean(tasa_anual_promedio, na.rm = TRUE),
      .groups = 'drop'
    )
  
  cat("\nDISTRIBUCIÓN POR CUADRANTE:\n")
  print(resumen)
  
  if (!dir.exists("resultados")) dir.create("resultados", recursive = TRUE)
  write.csv(resumen, "resultados/resumen_cuadrantes_espacial.csv", row.names = FALSE)
  
  cat("✓ Mapa 3 generado: mapa_cuadrantes_priorizacion.png\n")
  return(list(mapa = p, resumen = resumen, datos = barrios_tasas))
}

# -----------------------------------------------------------------------------
# MAPAS DE VEHICULOS POR TASAS
# -----------------------------------------------------------------------------

crear_mapas_vehiculos <- function(barrios_tasas) {
  
  cat("\n=== GENERANDO MAPAS DE TASAS POR TIPO DE VEHÍCULO ===\n")
  
  # Verificar que hay datos
  if (is.null(barrios_tasas) || nrow(barrios_tasas) == 0) {
    cat("  ⚠️  El objeto 'barrios_tasas' es NULL o vacío.\n")
    return(NULL)
  }
  
  # Crear carpeta figuras si no existe
  if (!dir.exists("figuras")) dir.create("figuras")
  
  # Función auxiliar para mapa individual
  crear_mapa_vehiculo <- function(datos, columna_tasa, titulo, nombre_archivo) {
    if (!columna_tasa %in% names(datos)) {
      cat("    ⚠️  Columna", columna_tasa, "no encontrada. Se omite este mapa.\n")
      return(NULL)
    }
    
    # Filtrar geometrías sin NA en la columna (opcional)
    p <- ggplot(datos) +
      geom_sf(aes(fill = .data[[columna_tasa]]), color = "white", size = 0.1) +
      scale_fill_viridis(
        option = "magma",
        name = "Tasa por\n1,000 hab/año",
        na.value = "grey90",
        limits = c(0, NA),
        trans = "sqrt"
      ) +
      labs(
        title = titulo,
        subtitle = "Tasa de involucramiento por 1,000 habitantes/año"
      ) +
      theme_void() +
      theme(
        plot.title = element_text(face = "bold", size = 13, hjust = 0.5),
        plot.subtitle = element_text(size = 10, hjust = 0.5, margin = margin(b = 10)),
        legend.position = "right",
        legend.title = element_text(face = "bold", size = 10),
        legend.text = element_text(size = 8),
        panel.background = element_rect(fill = "white", color = NA),
        plot.background = element_rect(fill = "white", color = NA)
      )
    
    # Mostrar en la ventana de Plots
    print(p)
    
    # Guardar
    ggsave(paste0("figuras/", nombre_archivo), p, 
           width = 10, height = 8, dpi = 300, bg = "white")
    
    return(p)
  }
  
  # Generar mapas individuales
  p_motos <- crear_mapa_vehiculo(barrios_tasas, "tasa_MOTO", 
                                 "Motocicletas", "mapa_tasa_motos.png")
  p_autos <- crear_mapa_vehiculo(barrios_tasas, "tasa_AUTOMOVIL", 
                                 "Automóviles", "mapa_tasa_autos.png")
  p_peatones <- crear_mapa_vehiculo(barrios_tasas, "tasa_PEATON", 
                                    "Peatones", "mapa_tasa_peatones.png")
  p_bicis <- crear_mapa_vehiculo(barrios_tasas, "tasa_BICICLETA", 
                                 "Bicicletas", "mapa_tasa_bicicletas.png")
  
  # Panel combinado (solo si hay al menos dos)
  plot_list <- list(p_motos, p_autos, p_peatones, p_bicis)
  plot_list <- plot_list[!sapply(plot_list, is.null)]
  
  if (length(plot_list) >= 2) {
    if (length(plot_list) == 2) {
      p_comb <- plot_list[[1]] | plot_list[[2]]
    } else if (length(plot_list) == 3) {
      p_comb <- (plot_list[[1]] | plot_list[[2]]) / plot_list[[3]]
    } else {
      p_comb <- (plot_list[[1]] | plot_list[[2]]) / (plot_list[[3]] | plot_list[[4]])
    }
    
    p_comb <- p_comb +
      plot_annotation(
        title = "Tasas de Involucramiento por Tipo de Actor Vial",
        subtitle = "Distribución espacial de tasas estandarizadas por población (2012-2023)",
        theme = theme(
          plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
          plot.subtitle = element_text(size = 12, hjust = 0.5)
        )
      )
    
    # Mostrar panel combinado
    print(p_comb)
    
    ggsave("figuras/mapa_tasas_vehiculos_combinado.png", p_comb, 
           width = 16, height = 14, dpi = 300, bg = "white")
    cat("  ✓ Mapa combinado generado y guardado.\n")
  } else {
    cat("  ⚠️  No hay suficientes mapas de vehículos para el panel combinado.\n")
    p_comb <- NULL
  }
  
  invisible(list(individuales = plot_list, combinado = p_comb))
}


mapas_vehiculos <- crear_mapas_vehiculos(barrios_tasas)



# -----------------------------------------------------------------------------
# 7. FUNCIÓN PRINCIPAL: GENERAR TODOS LOS MAPAS
# -----------------------------------------------------------------------------
generar_todos_los_mapas_espaciales <- function(shapefile_path, 
                                               tasas_barrio, 
                                               tasas_vehiculos,
                                               comparacion) {
  
  cat("\n")
  cat("════════════════════════════════════════════════════════\n")
  cat("   GENERACIÓN DE MAPAS ESPACIALES CON TASAS\n")
  cat("════════════════════════════════════════════════════════\n")
  
  # Verificar que el shapefile existe
  if (!file.exists(shapefile_path)) stop("El shapefile no existe: ", shapefile_path)
  
  # Cargar shapefile
  cat("\n1. Cargando shapefile...\n")
  barrios_sf <- st_read(shapefile_path, quiet = TRUE)
  cat("✓ Shapefile cargado:", nrow(barrios_sf), "polígonos\n")
  
  # Preparar datos
  cat("\n2. Preparando datos espaciales...\n")
  barrios_tasas <- preparar_datos_espaciales(barrios_sf, tasas_barrio, comparacion)
  
  # Generar mapas
  cat("\n3. Generando mapas...\n")
  
  mapa1 <- crear_mapa_tasas(barrios_tasas)
  mapa2 <- crear_mapa_categorias_riesgo(barrios_tasas)
  mapa3 <- crear_mapa_cuadrantes(barrios_tasas)

  
  # Para mapa5 usamos los datos de mapa3 si existe, si no, los datos originales
  datos_mapa5 <- if (!is.null(mapa3) && !is.null(mapa3$datos)) mapa3$datos else barrios_tasas
  mapa5 <- crear_mapa_comparativo(datos_mapa5)
  
  cat("\n")
  cat("════════════════════════════════════════════════════════\n")
  cat("   PROCESO FINALIZADO\n")
  cat("════════════════════════════════════════════════════════\n")
  
  return(list(
    datos_espaciales = barrios_tasas,
    mapa_tasas = mapa1,
    mapa_categorias = mapa2,
    mapa_cuadrantes = mapa3,
    mapas_vehiculos = mapa4,
    mapa_comparativo = mapa5
  ))
}

# =============================================================================
# EJEMPLO DE LLAMADA (asumiendo que resultado_completo ya existe)
# =============================================================================

# Asegúrate de que las carpetas existen (ya se crean automáticamente)
if (!dir.exists("figuras")) dir.create("figuras")
if (!dir.exists("resultados")) dir.create("resultados")

# Ruta al shapefile (ajústala si es necesario)
shapefile_path <- "C:/Users/Ronal/OneDrive - UNIVERSIDAD INDUSTRIAL DE SANTANDER/Math/Trabajo de grado/accidentes_colombia_2025/Barrios/Barrios.shp"

# Verificar que los objetos necesarios existen
if (!exists("tasas_barrio")) stop("No se encontró 'tasas_barrio'. Ejecuta primero el cálculo de tasas por barrio.")
if (!exists("resultado_completo") || is.null(resultado_completo$comparacion)) {
  warning("'resultado_completo$comparacion' no está disponible. Los mapas de cuadrantes y cambio de ranking se omitirán.")
  comparacion <- NULL
} else {
  comparacion <- resultado_completo$comparacion
}

# Llamar a la función principal
mapas_completos <- generar_todos_los_mapas_espaciales(
  shapefile_path = shapefile_path,
  tasas_barrio = tasas_barrio,                # variable correcta
  tasas_vehiculos = NULL,              # aún no tenemos datos por barrio
  comparacion = comparacion
)

# Ver resúmenes si se generaron
if (!is.null(mapas_completos$mapa_categorias)) {
  print(mapas_completos$mapa_categorias$resumen)
}
if (!is.null(mapas_completos$mapa_cuadrantes)) {
  print(mapas_completos$mapa_cuadrantes$resumen)
}

# Mostrar los mapas en el panel de plots
print(mapas_completos$mapa_tasas)
print(mapas_completos$mapa_categorias$mapa)
print(mapas_completos$mapa_cuadrantes)

if (!is.null(mapas_completos$mapa_cuadrantes)) print(mapas_completos$mapa_cuadrantes$mapa)
# Los mapas de vehículos son una lista; puedes imprimir el combinado o cada uno
if (!is.null(mapas_completos$mapas_vehiculos$combinado)) print(mapas_completos$mapas_vehiculos$combinado)
print(mapas_completos$mapa_comparativo$combinado)