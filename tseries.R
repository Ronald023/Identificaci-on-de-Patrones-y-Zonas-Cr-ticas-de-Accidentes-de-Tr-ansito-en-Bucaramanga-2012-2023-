install.packages("forecast")
install.packages("ggfortify")
install.packages("changepoint")
library(tidyverse)
library(lubridate)
library(forecast)
library(tseries)
library(zoo)

# ============================================
# 1. PREPARAR DATOS PARA SERIE TEMPORAL
# ============================================

preparar_serie_mensual <- function(accidentes) {
  serie_mensual <- accidentes %>%
    mutate(
      año = year(FECHA),
      mes = month(FECHA),
      año_mes = floor_date(FECHA, "month")
    ) %>%
    group_by(año_mes) %>%
    summarise(
      total_accidentes = n(),
      con_heridos = sum(GRAVEDAD == "Con heridos"),
      con_muertos = sum(GRAVEDAD == "Con muertos"),
      solo_daños = sum(GRAVEDAD == "Solo daños"),
      .groups = 'drop'
    ) %>%
    arrange(año_mes)
  
  return(serie_mensual)
}

# ============================================
# 2. CREAR OBJETO TS (TIME SERIES)
# ============================================

crear_ts <- function(serie_mensual) {
  # Convertir a objeto ts
  ts_accidentes <- ts(
    serie_mensual$total_accidentes,
    start = c(2012, 1),
    frequency = 12  # 12 meses por año
  )
  
  return(ts_accidentes)
}

# ============================================
# 3. DESCOMPOSICIÓN DE LA SERIE (CORREGIDA)
# ============================================

descomponer_serie <- function(ts_accidentes) {
  # Descomposición STL (Seasonal-Trend decomposition using Loess)
  descomposicion <- stl(ts_accidentes, s.window = "periodic")
  
  # Graficar con configuración corregida
  # Opción 1: Usar autoplot (más moderno y sin conflictos)
  library(ggfortify)
  p <- autoplot(descomposicion) +
    labs(title = "Descomposición de Serie Temporal de Accidentes en Bucaramanga",
         x = "Año") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))
  
  print(p)
  ggsave("figuras/descomposicion_serie.png", p, width = 12, height = 10, dpi = 300)
  
  # Opción 2: Si prefieres plot base, sin argumentos conflictivos
  png("figuras/descomposicion_serie_base.png", width = 12, height = 10, units = "in", res = 300)
  plot(descomposicion, main = "Descomposición de Serie Temporal de Accidentes")
  dev.off()
  
  # Extraer componentes
  tendencia <- descomposicion$time.series[, "trend"]
  estacional <- descomposicion$time.series[, "seasonal"]
  residuos <- descomposicion$time.series[, "remainder"]
  
  # Resumen de la descomposición
  cat("\n========================================\n")
  cat("RESUMEN DE DESCOMPOSICIÓN STL\n")
  cat("========================================\n\n")
  
  cat("VARIANZA DE COMPONENTES:\n")
  cat("  • Tendencia:", round(var(tendencia, na.rm = TRUE), 2), "\n")
  cat("  • Estacional:", round(var(estacional, na.rm = TRUE), 2), "\n")
  cat("  • Residuos:", round(var(residuos, na.rm = TRUE), 2), "\n\n")
  
  cat("FUERZA DE LA ESTACIONALIDAD:\n")
  fuerza_estacional <- 1 - (var(residuos, na.rm = TRUE) / 
                              var(estacional + residuos, na.rm = TRUE))
  cat("  • F_s =", round(fuerza_estacional, 4), "\n")
  cat("  • Interpretación:", 
      ifelse(fuerza_estacional > 0.6, "FUERTE", 
             ifelse(fuerza_estacional > 0.4, "MODERADA", "DÉBIL")), "\n\n")
  
  cat("FUERZA DE LA TENDENCIA:\n")
  fuerza_tendencia <- 1 - (var(residuos, na.rm = TRUE) / 
                             var(tendencia + residuos, na.rm = TRUE))
  cat("  • F_t =", round(fuerza_tendencia, 4), "\n")
  cat("  • Interpretación:", 
      ifelse(fuerza_tendencia > 0.6, "FUERTE", 
             ifelse(fuerza_tendencia > 0.4, "MODERADA", "DÉBIL")), "\n\n")
  
  return(descomposicion)
}

# ============================================
# 4. ANÁLISIS DE TENDENCIA
# ============================================

analizar_tendencia <- function(serie_mensual) {
  # Regresión lineal simple
  modelo_tendencia <- lm(total_accidentes ~ as.numeric(año_mes), 
                         data = serie_mensual)
  
  # Resumen
  resumen <- summary(modelo_tendencia)
  
  # Gráfico
  ggplot(serie_mensual, aes(x = año_mes, y = total_accidentes)) +
    geom_line(color = "steelblue", size = 1) +
    geom_smooth(method = "lm", se = TRUE, color = "red", linetype = "dashed") +
    labs(
      title = "Tendencia Temporal de Accidentes en Bucaramanga (2012-2023)",
      x = "Año",
      y = "Número de Accidentes por Mes",
      subtitle = paste0("Pendiente: ", 
                        round(coef(modelo_tendencia)[2], 3), 
                        " accidentes/mes (p = ", 
                        round(resumen$coefficients[2, 4], 4), ")")
    ) +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 14))
  
  ggsave("figuras/tendencia_temporal.png", width = 12, height = 6, dpi = 300)
  
  return(modelo_tendencia)
}

# ============================================
# 5. ANÁLISIS DE ESTACIONALIDAD (CORREGIDA)
# ============================================

analizar_estacionalidad <- function(ts_accidentes) {
  
  library(forecast)
  library(ggplot2)
  
  # === GRÁFICO 1: Patrón Estacional por Año ===
  p1 <- ggseasonplot(ts_accidentes, 
                     year.labels = TRUE, 
                     continuous = TRUE,
                     col = rainbow(12)) +
    labs(title = "Patrón Estacional de Accidentes por Año",
         subtitle = "Bucaramanga 2012-2023",
         x = "Mes",
         y = "Número de Accidentes") +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5),
      legend.position = "right"
    )
  
  print(p1)
  ggsave("figuras/patron_estacional.png", p1, width = 12, height = 7, dpi = 300)
  
  # === GRÁFICO 2: Subseries Mensuales ===
  p2 <- ggsubseriesplot(ts_accidentes) +
    labs(title = "Subseries Mensuales de Accidentes",
         subtitle = "Línea azul = media mensual",
         y = "Número de Accidentes",
         x = "Mes") +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5, color = "blue"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  print(p2)
  ggsave("figuras/subseries_mensuales.png", p2, width = 14, height = 9, dpi = 300)
  
  # === GRÁFICO 3: Boxplot por Mes ===
  # Convertir a data frame para análisis detallado
  df_mensual <- data.frame(
    mes = factor(cycle(ts_accidentes), 
                 levels = 1:12,
                 labels = c("Ene", "Feb", "Mar", "Abr", "May", "Jun",
                            "Jul", "Ago", "Sep", "Oct", "Nov", "Dic")),
    accidentes = as.numeric(ts_accidentes),
    año = floor(time(ts_accidentes))
  )
  
  p3 <- ggplot(df_mensual, aes(x = mes, y = accidentes, fill = mes)) +
    geom_boxplot(alpha = 0.7, outlier.color = "red", outlier.size = 2) +
    stat_summary(fun = mean, geom = "point", shape = 23, 
                 size = 3, fill = "white", color = "black") +
    labs(
      title = "Distribución de Accidentes por Mes (2012-2023)",
      subtitle = "Rombo blanco = media, línea = mediana",
      x = "Mes",
      y = "Número de Accidentes"
    ) +
    scale_fill_viridis_d() +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5),
      legend.position = "none",
      axis.text.x = element_text(angle = 0)
    )
  
  print(p3)
  ggsave("figuras/boxplot_mensual.png", p3, width = 12, height = 7, dpi = 300)
  
  # === ANÁLISIS ESTADÍSTICO DE ESTACIONALIDAD ===
  
  cat("\n========================================\n")
  cat("ANÁLISIS DE ESTACIONALIDAD\n")
  cat("========================================\n\n")
  
  # Calcular estadísticas por mes
  stats_mes <- df_mensual %>%
    group_by(mes) %>%
    summarise(
      media = mean(accidentes),
      mediana = median(accidentes),
      sd = sd(accidentes),
      min = min(accidentes),
      max = max(accidentes),
      cv = sd / media * 100,
      .groups = 'drop'
    ) %>%
    arrange(desc(media))
  
  cat("ESTADÍSTICAS POR MES (ordenado por media):\n\n")
  print(as.data.frame(stats_mes), row.names = FALSE)
  
  cat("\n\nMESES CON MAYOR ACCIDENTALIDAD:\n")
  top3 <- head(stats_mes, 3)
  for(i in 1:3) {
    cat(sprintf("  %d. %s: %.1f ± %.1f accidentes (CV: %.1f%%)\n",
                i, top3$mes[i], top3$media[i], top3$sd[i], top3$cv[i]))
  }
  
  cat("\nMESES CON MENOR ACCIDENTALIDAD:\n")
  bottom3 <- tail(stats_mes, 3)
  for(i in 1:3) {
    cat(sprintf("  %d. %s: %.1f ± %.1f accidentes (CV: %.1f%%)\n",
                i, bottom3$mes[i], bottom3$media[i], bottom3$sd[i], bottom3$cv[i]))
  }
  
  # Diferencia entre mes más alto y más bajo
  diferencia <- max(stats_mes$media) - min(stats_mes$media)
  diferencia_pct <- (diferencia / min(stats_mes$media)) * 100
  
  cat("\nVARIACIÓN ESTACIONAL:\n")
  cat(sprintf("  • Diferencia máx-mín: %.1f accidentes (%.1f%%)\n", 
              diferencia, diferencia_pct))
  cat(sprintf("  • Rango: %.1f - %.1f accidentes/mes\n", 
              min(stats_mes$media), max(stats_mes$media)))
  
  # Test de Kruskal-Wallis para diferencias significativas entre meses
  kruskal_test <- kruskal.test(accidentes ~ mes, data = df_mensual)
  
  cat("\nTEST DE KRUSKAL-WALLIS:\n")
  cat(sprintf("  • Estadístico: %.3f\n", kruskal_test$statistic))
  cat(sprintf("  • p-valor: %.4f\n", kruskal_test$p.value))
  cat("  • Conclusión:", 
      ifelse(kruskal_test$p.value < 0.05, 
             "HAY diferencias significativas entre meses ✓", 
             "NO hay diferencias significativas entre meses"), "\n")
  
  # === GRÁFICO 4: Heatmap Año-Mes ===
  p4 <- ggplot(df_mensual, aes(x = mes, y = factor(año), fill = accidentes)) +
    geom_tile(color = "white", size = 0.5) +
    scale_fill_gradientn(
      colors = c("#2c7bb6", "#abd9e9", "#ffffbf", "#fdae61", "#d7191c"),
      name = "Accidentes"
    ) +
    labs(
      title = "Heatmap de Accidentalidad Mensual por Año",
      x = "Mes",
      y = "Año"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      axis.text.x = element_text(angle = 0),
      panel.grid = element_blank()
    )
  
  print(p4)
  ggsave("figuras/heatmap_año_mes.png", p4, width = 12, height = 8, dpi = 300)
  
  # === GRÁFICO 5: Polar/Radial por mes ===
  stats_mes_ordenado <- stats_mes %>%
    mutate(mes_num = match(mes, c("Ene", "Feb", "Mar", "Abr", "May", "Jun",
                                  "Jul", "Ago", "Sep", "Oct", "Nov", "Dic")))
  
  p5 <- ggplot(stats_mes_ordenado, aes(x = mes, y = media, fill = media)) +
    geom_bar(stat = "identity", width = 0.9) +
    coord_polar(start = 0) +
    scale_fill_gradientn(
      colors = c("#4575b4", "#91bfdb", "#e0f3f8", "#fee090", "#fc8d59", "#d73027"),
      name = "Accidentes\nPromedio"
    ) +
    labs(
      title = "Patrón Estacional Circular de Accidentes",
      subtitle = "Promedio mensual 2012-2023"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5),
      axis.title = element_blank(),
      axis.text.y = element_blank(),
      panel.grid.major = element_line(color = "grey80", linetype = "dashed")
    )
  
  print(p5)
  ggsave("figuras/patron_circular_mensual.png", p5, width = 10, height = 10, dpi = 300)
  
  # Retornar resultados
  return(list(
    estadisticas = stats_mes,
    test_kruskal = kruskal_test,
    datos = df_mensual
  ))
}

# ============================================
# 6. SERIES POR TIPO DE VEHÍCULO
# ============================================

analizar_series_vehiculos <- function(accidentes) {
  # Preparar datos por tipo de vehículo
  series_vehiculos <- accidentes %>%
    mutate(año_mes = floor_date(FECHA, "month")) %>%
    select(año_mes, PEATON:OTRO) %>%
    pivot_longer(cols = PEATON:OTRO, 
                 names_to = "TIPO_VEHICULO", 
                 values_to = "INVOLUCRADO") %>%
    filter(INVOLUCRADO > 0) %>%
    group_by(año_mes, TIPO_VEHICULO) %>%
    summarise(total = n(), .groups = 'drop')
  
  # Gráfico de evolución por tipo
  ggplot(series_vehiculos %>% 
           filter(TIPO_VEHICULO %in% c("MOTO", "AUTOMOVIL", "PEATON", "BICICLETA")),
         aes(x = año_mes, y = total, color = TIPO_VEHICULO)) +
    geom_line(size = 1) +
    geom_smooth(se = FALSE, linetype = "dashed", size = 0.5) +
    labs(
      title = "Evolución Temporal del Involucramiento por Tipo de Vehículo",
      subtitle = "Bucaramanga 2012-2023",
      x = "Año",
      y = "Número de Vehículos Involucrados por Mes",
      color = "Tipo de Vehículo"
    ) +
    scale_color_viridis_d() +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      legend.position = "bottom"
    )
  
  ggsave("figuras/series_por_vehiculo.png", width = 14, height = 8, dpi = 300)
  
  return(series_vehiculos)
}

# ============================================
# 7. DETECCIÓN DE CAMBIOS (VERSIÓN CORREGIDA FINAL)
# ============================================

detectar_cambios_final <- function(ts_accidentes, serie_mensual) {
  library(changepoint)
  
  cat("\n========================================\n")
  cat("DETECCIÓN DE PUNTOS DE CAMBIO ESTRUCTURAL\n")
  cat("========================================\n\n")
  
  # Método 1: Binary Segmentation con más cambios permitidos
  cambios_binseg <- cpt.mean(ts_accidentes, 
                             method = "BinSeg",
                             Q = 30)  # Permitir hasta 10 cambios
  
  # Método 2: At Most One Change (el más conservador)
  cambios_amoc <- cpt.mean(ts_accidentes, method = "AMOC")
  
  # Método 3: Segmentación manual por ventana deslizante
  # Detectar el cambio más dramático (para identificar COVID-19)
  n <- length(ts_accidentes)
  max_diff <- 0
  punto_max_cambio <- NULL
  
  for(i in 25:(n-25)) {  # Ventana de al menos 2 años antes y después
    media_antes <- mean(window(ts_accidentes, end = time(ts_accidentes)[i]))
    media_despues <- mean(window(ts_accidentes, start = time(ts_accidentes)[i+1]))
    diff <- abs(media_despues - media_antes)
    if(diff > max_diff) {
      max_diff <- diff
      punto_max_cambio <- i
    }
  }
  
  # Graficar resultados
  png("figuras/deteccion_cambios.png", width = 14, height = 10, units = "in", res = 300)
  par(mfrow = c(2, 2))
  
  # Gráfico 1: Serie Original
  plot(ts_accidentes, 
       main = "Serie Original de Accidentes",
       ylab = "Accidentes mensuales", xlab = "Año",
       type = "l", col = "steelblue", lwd = 2)
  grid()
  
  # Gráfico 2: Binary Segmentation
  plot(cambios_binseg,
       main = "Binary Segmentation (Q=10)",
       ylab = "Accidentes", xlab = "Año",
       cpt.col = "red", cpt.width = 3)
  
  # Gráfico 3: AMOC (un solo cambio)
  plot(cambios_amoc,
       main = "Cambio Más Significativo (AMOC)",
       ylab = "Accidentes", xlab = "Año",
       cpt.col = "darkgreen", cpt.width = 4)
  
  # Gráfico 4: Cambio más dramático identificado
  plot(ts_accidentes, 
       main = "Cambio Más Dramático Detectado",
       ylab = "Accidentes", xlab = "Año",
       type = "l", col = "steelblue", lwd = 2)
  if(!is.null(punto_max_cambio)) {
    abline(v = time(ts_accidentes)[punto_max_cambio], 
           col = "purple", lwd = 3, lty = 2)
    # Agregar medias antes y después
    media_antes <- mean(window(ts_accidentes, end = time(ts_accidentes)[punto_max_cambio]))
    media_despues <- mean(window(ts_accidentes, start = time(ts_accidentes)[punto_max_cambio+1]))
    abline(h = media_antes, col = "blue", lwd = 1.5, lty = 3)
    abline(h = media_despues, col = "red", lwd = 1.5, lty = 3)
  }
  grid()
  
  dev.off()
  par(mfrow = c(1, 1))
  
  # Extraer puntos de cambio
  puntos_binseg <- cpts(cambios_binseg)
  puntos_amoc <- cpts(cambios_amoc)
  
  # Imprimir resultados
  cat("MÉTODO 1: BINARY SEGMENTATION (Q=10)\n")
  cat("  • Número de cambios detectados:", length(puntos_binseg), "\n")
  if(length(puntos_binseg) > 0) {
    cat("  • Puntos de cambio:\n")
    for(i in 1:length(puntos_binseg)) {
      punto <- puntos_binseg[i]
      fecha <- serie_mensual$año_mes[punto]
      cat(sprintf("    %d. %s (observación %d)\n", 
                  i, 
                  format(fecha, "%B %Y"),
                  punto))
    }
  }
  
  cat("\nMÉTODO 2: AT MOST ONE CHANGE (AMOC)\n")
  cat("  • Cambio más significativo detectado en:\n")
  if(length(puntos_amoc) > 0) {
    punto_amoc <- puntos_amoc[1]
    fecha_amoc <- serie_mensual$año_mes[punto_amoc]
    cat(sprintf("    - %s (observación %d)\n", 
                format(fecha_amoc, "%B %Y"),
                punto_amoc))
    
    # Análisis del cambio AMOC
    valores_antes <- as.numeric(window(ts_accidentes, end = time(ts_accidentes)[punto_amoc]))
    valores_despues <- as.numeric(window(ts_accidentes, start = time(ts_accidentes)[punto_amoc + 1]))
    
    media_antes <- mean(valores_antes)
    media_despues <- mean(valores_despues)
    cambio_abs <- media_despues - media_antes
    cambio_pct <- (cambio_abs / media_antes) * 100
    
    cat("\n  • Análisis del cambio (AMOC):\n")
    cat(sprintf("    - Período antes: %s a %s\n",
                format(serie_mensual$año_mes[1], "%b %Y"),
                format(fecha_amoc, "%b %Y")))
    cat(sprintf("    - Período después: %s a %s\n",
                format(serie_mensual$año_mes[punto_amoc + 1], "%b %Y"),
                format(tail(serie_mensual$año_mes, 1), "%b %Y")))
    cat(sprintf("    - Media antes: %.1f accidentes/mes\n", media_antes))
    cat(sprintf("    - Media después: %.1f accidentes/mes\n", media_despues))
    cat(sprintf("    - Cambio absoluto: %.1f accidentes\n", cambio_abs))
    cat(sprintf("    - Cambio relativo: %.1f%%\n", cambio_pct))
  }
  
  cat("\nMÉTODO 3: CAMBIO MÁS DRAMÁTICO (VENTANA DESLIZANTE)\n")
  if(!is.null(punto_max_cambio)) {
    fecha_max <- serie_mensual$año_mes[punto_max_cambio]
    cat(sprintf("  • Cambio más dramático detectado en: %s\n", 
                format(fecha_max, "%B %Y")))
    
    media_antes_max <- mean(window(ts_accidentes, end = time(ts_accidentes)[punto_max_cambio]))
    media_despues_max <- mean(window(ts_accidentes, start = time(ts_accidentes)[punto_max_cambio+1]))
    cambio_abs_max <- media_despues_max - media_antes_max
    cambio_pct_max <- (cambio_abs_max / media_antes_max) * 100
    
    cat(sprintf("    - Media antes: %.1f accidentes/mes\n", media_antes_max))
    cat(sprintf("    - Media después: %.1f accidentes/mes\n", media_despues_max))
    cat(sprintf("    - Cambio: %.1f accidentes (%.1f%%)\n", 
                cambio_abs_max, cambio_pct_max))
    cat(sprintf("    - Magnitud del cambio: %.1f accidentes\n", max_diff))
  }
  
  # Resumen de cambios detectados
  cat("\n========================================\n")
  cat("INTERPRETACIÓN:\n")
  cat("========================================\n")
  
  # Identificar si el cambio principal es en 2020 (COVID)
  if(length(puntos_amoc) > 0) {
    año_cambio <- as.numeric(format(serie_mensual$año_mes[puntos_amoc[1]], "%Y"))
    mes_cambio <- as.numeric(format(serie_mensual$año_mes[puntos_amoc[1]], "%m"))
    
    if(año_cambio == 2020 && mes_cambio >= 3 && mes_cambio <= 5) {
      cat("\n✓ El cambio estructural más significativo coincide con\n")
      cat("  el inicio de la pandemia COVID-19 (marzo-mayo 2020)\n")
      cat("  Interpretación: Impacto directo de medidas de confinamiento\n")
    } else if(año_cambio >= 2019 && año_cambio <= 2021) {
      cat("\n✓ El cambio estructural ocurre cerca del período de pandemia\n")
      cat(sprintf("  Fecha: %s\n", format(serie_mensual$año_mes[puntos_amoc[1]], "%B %Y")))
      cat("  Posible relación con COVID-19 y cambios en movilidad\n")
    }
  }
  
  cat("\n========================================\n")
  
  return(list(
    binseg = cambios_binseg,
    amoc = cambios_amoc,
    punto_mas_dramatico = if(!is.null(punto_max_cambio)) {
      list(indice = punto_max_cambio,
           fecha = serie_mensual$año_mes[punto_max_cambio],
           magnitud = max_diff)
    } else NULL,
    punto_amoc = if(length(puntos_amoc) > 0) {
      list(indice = puntos_amoc[1],
           fecha = serie_mensual$año_mes[puntos_amoc[1]])
    } else NULL
  ))
}

# EJECUTAR CON AMBOS ARGUMENTOS
cambios_final <- detectar_cambios_final(ts_accidentes, serie_mensual)

# ============================================
# 8. PRUEBAS ESTADÍSTICAS
# ============================================

pruebas_estadisticas <- function(ts_accidentes) {
  # Test de estacionariedad (ADF)
  adf_test <- adf.test(ts_accidentes)
  
  # Test de autocorrelación
  ljung_box <- Box.test(ts_accidentes, lag = 12, type = "Ljung-Box")
  
  # ACF y PACF
  par(mfrow = c(1, 2))
  acf(ts_accidentes, main = "Autocorrelación (ACF)")
  pacf(ts_accidentes, main = "Autocorrelación Parcial (PACF)")
  
  resultados <- list(
    adf = adf_test,
    ljung_box = ljung_box
  )
  
  return(resultados)
}

# ============================================
# 9. EJECUTAR ANÁLISIS COMPLETO
# ============================================

# Cargar datos
accidentes <- read.csv("accidentes_bmanga.csv", stringsAsFactors = FALSE) %>%
  mutate(FECHA = as.Date(FECHA, format = "%d/%m/%Y"))

# 1. Preparar serie
serie_mensual <- preparar_serie_mensual(accidentes)

# 2. Crear objeto TS
ts_accidentes <- crear_ts(serie_mensual)

# 3. Descomponer
descomposicion <- descomponer_serie(ts_accidentes)

# 4. Analizar tendencia
modelo_tendencia <- analizar_tendencia(serie_mensual)

# 5. Analizar estacionalidad
analizar_estacionalidad(ts_accidentes)
resultado_estacional <- analizar_estacionalidad(ts_accidentes)
View(resultado_estacional$estadisticas)

print(resultado_estacional$test_kruskal)


# 6. Series por vehículo
series_vehiculos <- analizar_series_vehiculos(accidentes)

cambios_final <- detectar_cambios_final(ts_accidentes, serie_mensual)

# 8. Pruebas estadísticas
pruebas <- pruebas_estadisticas(ts_accidentes)

# ============================================
# 10. RESUMEN EJECUTIVO
# ============================================

cat("\n========================================\n")
cat("RESUMEN DEL ANÁLISIS DE SERIES TEMPORALES\n")
cat("========================================\n\n")

cat("TENDENCIA GENERAL:\n")
cat("  • Pendiente:", round(coef(modelo_tendencia)[2], 3), "accidentes/mes\n")
cat("  • Significancia: p =", round(summary(modelo_tendencia)$coefficients[2, 4], 4), "\n\n")

cat("ESTACIONARIEDAD:\n")
cat("  • Test ADF: p =", round(pruebas$adf$p.value, 4), "\n")
cat("  • Conclusión:", ifelse(pruebas$adf$p.value < 0.05, 
                              "Serie ES estacionaria", 
                              "Serie NO es estacionaria"), "\n\n")

cat("AUTOCORRELACIÓN:\n")
cat("  • Ljung-Box: p =", round(pruebas$ljung_box$p.value, 4), "\n")
cat("  • Conclusión:", ifelse(pruebas$ljung_box$p.value < 0.05, 
                              "HAY autocorrelación significativa", 
                              "NO hay autocorrelación"), "\n\n")

cat("PUNTOS DE CAMBIO DETECTADOS:\n")
if (length(cambios$puntos) > 0) {
  for (i in 1:length(cambios$puntos)) {
    fecha_cambio <- serie_mensual$año_mes[cambios$puntos[i]]
    cat("  •", format(fecha_cambio, "%B %Y"), "\n")
  }
} else {
  cat("  • No se detectaron cambios estructurales significativos\n")
}

cat("\n========================================\n")

