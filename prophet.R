# ==============================================================================
# MODELADO PREDICTIVO Y DE COMPONENTES CON FACEBOOK PROPHET
# Objetivo: Identificar estacionalidad semanal, anual y efecto de festivos
# ==============================================================================

install.packages("prophet")
library(tidyverse)
library(lubridate)
library(prophet)

# 1. PREPARACIÓN DE DATOS (NIVEL DIARIO) ---------------------------------------
# A diferencia del STL (mensual), Prophet brilla con datos DIARIOS.
# Esto nos permitirá ver si los viernes o sábados son más peligrosos.

accidentes <- read.csv("accidentes_bmanga.csv") %>% 
  mutate(FECHA = as.Date(FECHA, format="%d/%m/%Y"))

# Agregamos conteo por DÍA
datos_prophet <- accidentes %>%
  group_by(FECHA) %>%
  summarise(y = n(), .groups = 'drop') %>%
  rename(ds = FECHA) %>% # Prophet EXIGE que la columna fecha se llame 'ds'
  arrange(ds)

# 2. CONFIGURACIÓN DEL MODELO PROPHET ------------------------------------------

# Inicializamos el modelo activando las estacionalidades que nos interesan
m <- prophet(
  daily.seasonality = FALSE,   # No tenemos datos por minuto/hora aquí
  weekly.seasonality = TRUE,   # ¡CLAVE! Para ver efecto fin de semana
  yearly.seasonality = TRUE,   # Para ver efecto vacaciones/diciembre
  changepoint.prior.scale = 0.05 # Sensibilidad a cambios de tendencia (default)
)

# 3. AGREGAR FESTIVOS DE COLOMBIA (CRÍTICO) ------------------------------------
# Prophet tiene una base de datos interna de festivos. 
# Esto calculará si el accidente sube o baja por ser festivo.
m <- add_country_holidays(m, country_name = 'CO')

# Ver qué festivos detectó (opcional)
head(m$holidays)

# 4. ENTRENAMIENTO DEL MODELO --------------------------------------------------
cat("Entrenando modelo (esto puede tardar unos segundos)...\n")
modelo_ajustado <- fit.prophet(m, datos_prophet)

# 5. GENERACIÓN DE PREDICCIONES (FUTURO) ---------------------------------------
# Creamos un dataframe con las fechas futuras (ej. 365 días adelante)
futuro <- make_future_dataframe(modelo_ajustado, periods = 365)

# Predecir
pronostico <- predict(modelo_ajustado, futuro)

# 6. VISUALIZACIÓN DE COMPONENTES (RESULTADO CLAVE PARA TESIS) -----------------

# Gráfico 1: Descomposición de Componentes
# Muestra: Tendencia, Festivos, Semanal, Anual
png("figuras/prophet_componentes.png", width = 10, height = 8, units = "in", res = 300)
prophet_plot_components(modelo_ajustado, pronostico)
dev.off()

# Gráfico 2: Ajuste General y Predicción
p_general <- plot(modelo_ajustado, pronostico) +
  labs(title = "Pronóstico de Accidentalidad Diaria (Prophet)",
       subtitle = "Puntos negros = Datos reales | Línea azul = Modelo | Sombra = Intervalo de Confianza",
       x = "Fecha", y = "Accidentes por Día") +
  theme_minimal()

ggsave("figuras/prophet_forecast.png", p_general, width = 12, height = 6)

# 7. ANÁLISIS DE IMPACTO DE FESTIVOS -------------------------------------------
# Extraemos el efecto de los festivos para ver cuáles son los más peligrosos

impacto_festivos <- pronostico %>%
  select(ds, holidays) %>%
  filter(abs(holidays) > 0) %>%
  distinct() %>%
  top_n(10, wt = abs(holidays)) %>% # Top 10 festivos con mayor impacto
  arrange(desc(holidays))

print("Impacto promedio de festivos (Top 10):")
print(impacto_festivos)

# 8. ANÁLISIS DEL DÍA DE LA SEMANA ---------------------------------------------
# Extraemos el componente semanal numéricamente para reporte
componente_semanal <- pronostico %>%
  mutate(dia_semana = wday(ds, label = TRUE, abbr = FALSE, week_start = 1)) %>%
  select(dia_semana, weekly) %>%
  group_by(dia_semana) %>%
  summarise(efecto = mean(weekly)) %>%
  distinct() %>%
  arrange(desc(efecto))

print("Efecto del día de la semana (cero es el promedio):")
print(componente_semanal)
