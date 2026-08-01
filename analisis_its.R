# ==============================================================================
# ANÁLISIS DE SERIES DE TIEMPO INTERRUMPIDAS (ITS)
# CASO: Impacto del COVID-19 en Accidentalidad Bucaramanga
# ==============================================================================

library(tidyverse)
library(lubridate)
library(lmtest)  # Para pruebas de autocorrelación
library(nlme)    # Para modelos con corrección de autocorrelación (GLS)

# 1. PREPARACIÓN DE DATOS ------------------------------------------------------
# Asumimos que ya cargaste 'accidentes' con el script anterior.
# Si no, descomenta la siguiente línea:
accidentes <- read.csv("accidentes_bmanga.csv") %>% mutate(FECHA = as.Date(FECHA, format="%d/%m/%Y"))

# Agregamos por mes (mismo paso que en series de tiempo)
datos_its <- accidentes %>%
  mutate(año_mes = floor_date(FECHA, "month")) %>%
  group_by(año_mes) %>%
  summarise(total_accidentes = n(), .groups = 'drop') %>%
  arrange(año_mes)

# 2. DEFINICIÓN DE VARIABLES ITS -----------------------------------------------
# Fecha de corte: Inicio del aislamiento en Colombia (Marzo 2020)
fecha_intervencion <- as.Date("2020-03-01")

datos_its <- datos_its %>%
  mutate(
    # Variable de Tiempo (T): 1, 2, 3... hasta el final
    tiempo = 1:n(),
    
    # Variable de Intervención (X): 0 antes de marzo 2020, 1 después
    intervencion = ifelse(año_mes >= fecha_intervencion, 1, 0),
    
    # Variable de Tiempo Post-Intervención (TX): 0 antes, 1, 2, 3... después
    tiempo_despues = ifelse(año_mes >= fecha_intervencion, 
                            tiempo - (which(año_mes == fecha_intervencion) - 1), 
                            0)
  )

# 3. AJUSTE DEL MODELO DE REGRESIÓN SEGMENTADA ---------------------------------

# Modelo lineal básico: Y = b0 + b1*T + b2*Intervencion + b3*Tiempo_Despues
modelo_its_basico <- lm(total_accidentes ~ tiempo + intervencion + tiempo_despues, 
                        data = datos_its)

# Diagnóstico rápido: ¿Hay autocorrelación en los residuos?
# (En series de tiempo casi siempre la hay, lo que invalida el p-valor del lm simple)
dw_test <- dwtest(modelo_its_basico)
print(dw_test) 

# Si el p-valor < 0.05, usamos Mínimos Cuadrados Generalizados (GLS) para corregir.
# Modelo Robusto (Recomendado para la Tesis):
modelo_its_robusto <- gls(total_accidentes ~ tiempo + intervencion + tiempo_despues,
                          data = datos_its,
                          correlation = corAR1(form = ~tiempo), # Corrige autocorrelación AR(1)
                          method = "ML")

# Ver resultados estadísticos
summary(modelo_its_robusto)

# 4. CREACIÓN DEL ESCENARIO CONTRAFACTUAL --------------------------------------
# Predecimos qué habría pasado si 'intervencion' fuera siempre 0

datos_prediccion <- datos_its %>%
  mutate(
    # Predicción del modelo real (Fitted values)
    prediccion_real = predict(modelo_its_robusto),
    
    # Predicción contrafactual (Hacemos de cuenta que no hubo pandemia)
    # Ponemos intervencion en 0 y tiempo_despues en 0 para todo el periodo
    intervencion_cf = 0,
    tiempo_despues_cf = 0
  )

# Calculamos el contrafactual usando los coeficientes del modelo
coefs <- coef(modelo_its_robusto)
datos_prediccion$contrafactual <- coefs[1] + (coefs[2] * datos_prediccion$tiempo)

# 5. GRAFICAR RESULTADOS (ESTILO ACADÉMICO) ------------------------------------

ggplot(datos_prediccion, aes(x = año_mes)) +
  # 1. Datos reales (Puntos grises)
  geom_point(aes(y = total_accidentes), color = "gray50", alpha = 0.6) +
  
  # 2. Línea de tendencia ajustada (Modelo)
  geom_line(aes(y = prediccion_real, color = "Modelo Ajustado"), size = 1) +
  
  # 3. Línea Contrafactual (Lo que habría pasado)
  geom_line(data = filter(datos_prediccion, año_mes >= fecha_intervencion),
            aes(y = contrafactual, color = "Contrafactual (Sin COVID)"), 
            linetype = "dashed", size = 0.8) +
  
  # 4. Línea vertical de intervención
  geom_vline(xintercept = fecha_intervencion, linetype = "dotted", color = "black") +
  annotate("text", x = fecha_intervencion, y = max(datos_its$total_accidentes), 
           label = " Inicio Pandemia\n (Mar 2020)", hjust = -0.1, vjust = 1, size = 3) +
  
  # Estética
  labs(
    title = "Análisis de Series de Tiempo Interrumpidas (ITS)",
    subtitle = "Impacto del COVID-19 en la siniestralidad vial de Bucaramanga",
    x = "Año",
    y = "Número de Accidentes Mensuales",
    color = "Leyenda"
  ) +
  scale_color_manual(values = c("Modelo Ajustado" = "#2c7bb6", 
                                "Contrafactual (Sin COVID)" = "#d7191c")) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("figuras/analisis_its_covid.png", width = 10, height = 6, dpi = 300)

