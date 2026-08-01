setwd("C:/Users/Ronal/OneDrive - UNIVERSIDAD INDUSTRIAL DE SANTANDER/Math/Trabajo de grado/accidentes_colombia_2025")

# install.packages("tidyverse")
# install.packages("reshape2")
# install.packages("ggplot2")
# install.packages("viridis")

library(tidyverse)
library(reshape2)
library(ggplot2)
library(viridis)
library(dplyr)
library(tidyr)

# Definir carpeta para guardar las figuras
fig_dir <- "C:/Users/Ronal/OneDrive - UNIVERSIDAD INDUSTRIAL DE SANTANDER/Math/Trabajo de grado/figuras final/codigo nuevo"
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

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

colSums(is.na(accidentes))

# Reemplazar "NO DISPONIBLE" por NA
accidentes <- accidentes %>%
  mutate(
    BARRIO = ifelse(BARRIO == "NO DISPONIBLE", NA, as.character(BARRIO)),
    COMUNA = ifelse(COMUNA == "NO DISPONIBLE", NA, as.character(COMUNA))
  ) %>%
  mutate(
    BARRIO = as.factor(BARRIO),
    COMUNA = as.factor(COMUNA)
  )

# Involucramiento por Tipo de Vehículo y Año
vehiculos_long <- accidentes %>%
  select(ORDEN, AÑO, PEATON:OTRO) %>%
  pivot_longer(cols = PEATON:OTRO, 
               names_to = "TIPO_VEHICULO", 
               values_to = "INVOLUCRADO") %>%
  filter(INVOLUCRADO > 0)

# Matriz de frecuencia absoluta
matriz_vehiculo_año <- table(vehiculos_long$TIPO_VEHICULO, vehiculos_long$AÑO)
print("Matriz Vehículo-Año (Frecuencia Absoluta):")
print(matriz_vehiculo_año)

# Matriz de frecuencia relativa (proporciones por año)
matriz_vehiculo_año_rel <- prop.table(matriz_vehiculo_año, margin = 2)
print("Matriz Vehículo-Año (Frecuencia Relativa por Año):")
print(round(matriz_vehiculo_año_rel, 3))

heatmap_data <- as.data.frame(matriz_vehiculo_año) %>%
  rename(Tipo_Vehiculo = Var1, Año = Var2, Frecuencia = Freq)

p1 <- ggplot(heatmap_data, aes(x = Año, y = Tipo_Vehiculo, fill = Frecuencia)) +
  geom_tile() +
  scale_fill_viridis() +
  labs(title = "Involucramiento de Vehículos por Año",
       x = "Año", y = "Tipo de Vehículo") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p1)
ggsave(filename = file.path(fig_dir, "heatmap_vehiculos_año.png"), plot = p1, width = 8, height = 6, dpi = 300)

# Involucramiento por Tipo de Vehículo y Zona Geográfica (COMUNA)
vehiculos_comuna <- accidentes %>%
  select(ORDEN, COMUNA, PEATON:OTRO) %>%
  filter(!is.na(COMUNA)) %>%
  pivot_longer(cols = PEATON:OTRO, 
               names_to = "TIPO_VEHICULO", 
               values_to = "INVOLUCRADO") %>%
  filter(INVOLUCRADO > 0)

matriz_vehiculo_comuna <- table(vehiculos_comuna$TIPO_VEHICULO, vehiculos_comuna$COMUNA)
print("Matriz Vehículo-Comuna (Frecuencia Absoluta):")
print(matriz_vehiculo_comuna)

# Guardar mosaicplot como PNG
png(filename = file.path(fig_dir, "mosaic_vehiculos_comuna.png"), width = 800, height = 600)
mosaicplot(t(matriz_vehiculo_comuna), 
           main = "Distribución de Vehículos por Comuna",
           las = 2,
           cex.axis = 0.7)
dev.off()

# Crear matriz de co-ocurrencia
co_ocurrencia <- accidentes %>%
  select(PEATON:OTRO) %>%
  as.matrix()

co_ocurrencia_bin <- ifelse(co_ocurrencia > 0, 1, 0)

# Calcular matriz de co-ocurrencia
matriz_co_ocurrencia <- t(co_ocurrencia_bin) %*% co_ocurrencia_bin
diag(matriz_co_ocurrencia) <- 0  # Eliminar diagonal principal

print("Matriz de Co-Ocurrencia entre Tipos de Vehículos:")
print(matriz_co_ocurrencia)

co_ocurrencia_melted <- melt(matriz_co_ocurrencia)

p2 <- ggplot(co_ocurrencia_melted, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  scale_fill_viridis() +
  labs(title = "Co-Ocurrencia entre Tipos de Vehículos en Accidentes",
       x = "Tipo de Vehículo", y = "Tipo de Vehículo") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p2)
ggsave(filename = file.path(fig_dir, "heatmap_co_ocurrencia.png"), plot = p2, width = 8, height = 6, dpi = 300)

# Frecuencia por gravedad del accidente
gravedad_vehiculo <- accidentes %>%
  select(GRAVEDAD, PEATON:OTRO) %>%
  pivot_longer(cols = PEATON:OTRO, 
               names_to = "TIPO_VEHICULO", 
               values_to = "INVOLUCRADO") %>%
  filter(INVOLUCRADO > 0) %>%
  group_by(GRAVEDAD, TIPO_VEHICULO) %>%
  summarise(Total = n(), .groups = 'drop')

p3 <- ggplot(gravedad_vehiculo, aes(x = TIPO_VEHICULO, y = Total, fill = GRAVEDAD)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Involucramiento de Vehículos por Gravedad del Accidente",
       x = "Tipo de Vehículo", y = "Frecuencia") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p3)
ggsave(filename = file.path(fig_dir, "bar_vehiculos_gravedad.png"), plot = p3, width = 10, height = 6, dpi = 300)

# Resumen
summary_stats <- accidentes %>%
  summarise(
    Total_Accidentes = n(),
    Accidentes_Con_Heridos = sum(GRAVEDAD == "Con heridos"),
    Accidentes_Con_Muertos = sum(GRAVEDAD == "Con muertos"),
    Proporcion_Nocturnos = mean(DIURNIO.NOCTURNO == "Nocturno", na.rm = TRUE)
  )

print("Resumen Estadístico:")
print(summary_stats)

#==============================================================================
#==============================================================================

poblacion <- read.csv("poblacionbga.csv", stringsAsFactors = FALSE)

# Agrupar accidentes por comuna y sumar vehículos involucrados
vehiculos_accidentes <- accidentes %>%
  group_by(COMUNA) %>%
  summarise(across(c(AUTOMOVIL, CAMPERO, CAMIONETA, VOLQUETA, MOTO, BICICLETA, OTRO),
                   sum, na.rm = TRUE))

# Preparar población por comuna
poblacion_comuna <- poblacion %>%
  group_by(Comunas_poligonos) %>%
  summarise(poblacion = sum(as.numeric(gsub(",", "", personas)), na.rm = TRUE))

# Unir datos de accidentes y población
tasa_involucramiento <- vehiculos_accidentes %>%
  left_join(poblacion_comuna, by = c("COMUNA" = "Comunas_poligonos")) %>%
  mutate(across(c(AUTOMOVIL, CAMPERO, CAMIONETA, VOLQUETA, MOTO, BICICLETA, OTRO),
                ~ (.x / poblacion) * 1000, .names = "tasa_{col}"))

matriz_tasa <- tasa_involucramiento %>%
  select(COMUNA, starts_with("tasa_")) %>%
  pivot_longer(-COMUNA, names_to = "Vehiculo", values_to = "Tasa_por_1000hab")

print(matriz_tasa)
p4 <- ggplot(matriz_tasa, aes(x = Vehiculo, y = COMUNA, fill = Tasa_por_1000hab)) +
  geom_tile(color = "white") +
  scale_fill_viridis(option = "C", name = "Tasa\npor 1000 hab") +
  theme_minimal(base_size = 12) +
  labs(
    title = "Matriz de Tasa de Involucramiento por Tipo de Vehículo y Comuna",
    x = "Tipo de Vehículo",
    y = "Comuna"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )
print(p4)
ggsave(filename = file.path(fig_dir, "heatmap_tasa_vehiculos_comuna.png"), plot = p4, width = 10, height = 8, dpi = 300)

# Nota: top_vehiculos_tasa usa tasa_vehiculos_comuna que no está definido en el código compartido; se omite.

#=====================================================
#=====================================================

# ANÁLISIS TEMPORAL - HORA Y DÍA DE LA SEMANA

# Convertir fecha y hora
accidentes <- accidentes %>%
  mutate(
    FECHA = as.Date(FECHA, format = "%d/%m/%Y"),
    HORA = as.POSIXct(HORA, format = "%H:%M:%S"),
    HORA_NUM = hour(HORA) + minute(HORA)/60,
    DIA_SEMANA = wday(FECHA, week_start = 1),  # 1 = lunes, ..., 7 = domingo
    DIA_SEMANA = factor(DIA_SEMANA,
                        levels = 1:7,
                        labels = c("01. Lunes", "02. Martes", "03. Miércoles",
                                   "04. Jueves", "05. Viernes", "06. Sábado", "07. Domingo")),
    HORA_CATEGORIA = cut(HORA_NUM, 
                         breaks = c(0, 6, 9, 12, 15, 18, 21, 24),
                         labels = c("Madrugada (0-6h)", "Mañana temprano (6-9h)", "Mañana (9-12h)",
                                    "Tarde temprano (12-15h)", "Tarde (15-18h)", "Noche temprano (18-21h)",
                                    "Noche (21-24h)"),
                         include.lowest = TRUE)
  )

# POR HORA DEL DÍA

# Distribución general por hora
hora_analysis <- accidentes %>%
  group_by(HORA_CATEGORIA) %>%
  summarise(
    Total_Accidentes = n(),
    Con_Heridos = sum(GRAVEDAD == "Con heridos"),
    Con_Muertos = sum(GRAVEDAD == "Con muertos"),
    Solo_Daños = sum(GRAVEDAD == "Solo daños")
  ) %>%
  mutate(
    Porcentaje = Total_Accidentes / sum(Total_Accidentes) * 100
  )

print("Distribución de Accidentes por Hora del Día:")
print(hora_analysis)

# Gráfico de distribución por hora
p5 <- ggplot(hora_analysis, aes(x = HORA_CATEGORIA, y = Total_Accidentes, fill = HORA_CATEGORIA)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = Total_Accidentes), vjust = -0.5, size = 3) +
  labs(title = "Distribución de Accidentes por Franja Horaria",
       x = "Franja Horaria", y = "Número de Accidentes",
       fill = "Franja Horaria") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none") +
  scale_fill_viridis(discrete = TRUE)
print(p5)
ggsave(filename = file.path(fig_dir, "bar_accidentes_franja_horaria.png"), plot = p5, width = 8, height = 6, dpi = 300)

# Heatmap por hora y tipo de gravedad
hora_gravedad <- accidentes %>%
  group_by(HORA_CATEGORIA, GRAVEDAD) %>%
  summarise(Count = n(), .groups = 'drop') %>%
  complete(HORA_CATEGORIA, GRAVEDAD, fill = list(Count = 0))

p6 <- ggplot(hora_gravedad, aes(x = HORA_CATEGORIA, y = GRAVEDAD, fill = Count)) +
  geom_tile() +
  geom_text(aes(label = Count), color = "white", size = 3) +
  scale_fill_viridis() +
  labs(title = "Heatmap: Accidentes por Franja Horaria y Gravedad",
       x = "Franja Horaria", y = "Gravedad del Accidente") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p6)
ggsave(filename = file.path(fig_dir, "heatmap_hora_gravedad.png"), plot = p6, width = 8, height = 5, dpi = 300)

# DÍA DE LA SEMANA

# Distribución por día de la semana
dia_semana_analysis <- accidentes %>%
  group_by(DIA_SEMANA) %>%
  summarise(
    Total_Accidentes = n(),
    Con_Heridos = sum(GRAVEDAD == "Con heridos"),
    Con_Muertos = sum(GRAVEDAD == "Con muertos"),
    Solo_Daños = sum(GRAVEDAD == "Solo daños"),
    Promedio_Hora = mean(HORA_NUM, na.rm = TRUE)
  ) %>%
  mutate(
    Porcentaje = Total_Accidentes / sum(Total_Accidentes) * 100
  )

print("Distribución de Accidentes por Día de la Semana:")
print(dia_semana_analysis)

# Gráfico de accidentes por día de la semana
p7 <- ggplot(dia_semana_analysis, aes(x = DIA_SEMANA, y = Total_Accidentes, fill = DIA_SEMANA)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = Total_Accidentes), vjust = -0.5, size = 3) +
  labs(title = "Distribución de Accidentes por Día de la Semana",
       x = "Día de la Semana", y = "Número de Accidentes") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none") +
  scale_fill_viridis(discrete = TRUE)
print(p7)
ggsave(filename = file.path(fig_dir, "bar_accidentes_dia_semana.png"), plot = p7, width = 8, height = 6, dpi = 300)

# ANÁLISIS COMBINADO HORA Y DÍA DE LA SEMANA

# Heatmap: Hora vs Día de la semana
hora_dia_heatmap <- accidentes %>%
  group_by(DIA_SEMANA, HORA_CATEGORIA) %>%
  summarise(Accidentes = n(), .groups = 'drop') %>%
  complete(DIA_SEMANA, HORA_CATEGORIA, fill = list(Accidentes = 0))

p8 <- ggplot(hora_dia_heatmap, aes(x = HORA_CATEGORIA, y = DIA_SEMANA, fill = Accidentes)) +
  geom_tile() +
  geom_text(aes(label = Accidentes), color = "white", size = 3) +
  scale_fill_viridis() +
  labs(title = "Heatmap: Accidentes por Día de la Semana y Franja Horaria",
       x = "Franja Horaria", y = "Día de la Semana") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p8)
ggsave(filename = file.path(fig_dir, "heatmap_dia_hora.png"), plot = p8, width = 10, height = 6, dpi = 300)

# ANÁLISIS DE VEHÍCULOS POR HORA Y DÍA

# Vehículos más involucrados por franja horaria
vehiculos_hora <- accidentes %>%
  select(ORDEN, HORA_CATEGORIA, PEATON:OTRO) %>%
  pivot_longer(cols = PEATON:OTRO, 
               names_to = "TIPO_VEHICULO", 
               values_to = "INVOLUCRADO") %>%
  filter(INVOLUCRADO > 0) %>%
  group_by(HORA_CATEGORIA, TIPO_VEHICULO) %>%
  summarise(Total = n(), .groups = 'drop') %>%
  group_by(HORA_CATEGORIA) %>%
  mutate(Porcentaje = Total / sum(Total) * 100) %>%
  arrange(HORA_CATEGORIA, desc(Total))

print("Vehículos más Involucrados por Franja Horaria:")
print(vehiculos_hora)

# Gráfico de vehículos por franja horaria
p9 <- ggplot(vehiculos_hora, aes(x = HORA_CATEGORIA, y = Total, fill = TIPO_VEHICULO)) +
  geom_bar(stat = "identity", position = "stack") +
  labs(title = "Involucramiento de Vehículos por Franja Horaria",
       x = "Franja Horaria", y = "Número de Vehículos Involucrados",
       fill = "Tipo de Vehículo") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p9)
ggsave(filename = file.path(fig_dir, "bar_vehiculos_franja_horaria.png"), plot = p9, width = 10, height = 6, dpi = 300)

# Vehículos por día de la semana
vehiculos_dia <- accidentes %>%
  select(ORDEN, DIA_SEMANA, PEATON:OTRO) %>%
  pivot_longer(cols = PEATON:OTRO, 
               names_to = "TIPO_VEHICULO", 
               values_to = "INVOLUCRADO") %>%
  filter(INVOLUCRADO > 0) %>%
  group_by(DIA_SEMANA, TIPO_VEHICULO) %>%
  summarise(Total = n(), .groups = 'drop') %>%
  group_by(DIA_SEMANA) %>%
  mutate(Porcentaje = Total / sum(Total) * 100) %>%
  arrange(DIA_SEMANA, desc(Total))

print("Vehículos más Involucrados por Día de la Semana:")
print(vehiculos_dia)

# ANÁLISIS ESTADÍSTICO TEMPORAL

# Horas pico de accidentes
horas_pico <- accidentes %>%
  mutate(HORA_REDONDEADA = floor(HORA_NUM)) %>%
  group_by(HORA_REDONDEADA) %>%
  summarise(Accidentes = n()) %>%
  arrange(desc(Accidentes))

print("Top Horas con Más Accidentes:")
print(head(horas_pico, 24))

# Distribución horaria detallada
p10 <- ggplot(accidentes, aes(x = HORA_NUM)) +
  geom_density(fill = "steelblue", alpha = 0.7) +
  geom_vline(xintercept = c(6, 9, 12, 15, 18, 21), linetype = "dashed", color = "red") +
  labs(title = "Distribución Densidad de Accidentes por Hora del Día",
       x = "Hora del Día", y = "Densidad") +
  theme_minimal() +
  scale_x_continuous(breaks = seq(0, 24, 3))
print(p10)
ggsave(filename = file.path(fig_dir, "densidad_hora_dia.png"), plot = p10, width = 8, height = 5, dpi = 300)

# MATRICES TEMPORALES

# Matriz: Día de la semana vs Franja horaria (frecuencia absoluta)
matriz_dia_hora <- table(accidentes$DIA_SEMANA, accidentes$HORA_CATEGORIA)
print("Matriz Día de la Semana vs Franja Horaria:")
print(matriz_dia_hora)

# Matriz: Día de la semana vs Tipo de vehículo
vehiculos_dia_matriz <- accidentes %>%
  select(ORDEN, DIA_SEMANA, PEATON:OTRO) %>%
  pivot_longer(cols = PEATON:OTRO, 
               names_to = "TIPO_VEHICULO", 
               values_to = "INVOLUCRADO") %>%
  filter(INVOLUCRADO > 0) %>%
  group_by(DIA_SEMANA, TIPO_VEHICULO) %>%
  summarise(Total = n(), .groups = 'drop') %>%
  pivot_wider(names_from = TIPO_VEHICULO, values_from = Total, values_fill = 0)

print("Matriz Día de la Semana vs Tipo de Vehículo:")
print(vehiculos_dia_matriz)

# FALTA ANALISIS POR MES DEL AÑO, ANALISIS COMBINADO CON MES Y DEMAS VARIABLES  // AGREGAR ANALISIS POR AÑO

resumen_temporal <- accidentes %>%
  summarise(
    Total_Accidentes = n(),
    Rango_Fechas = paste(min(FECHA), "-", max(FECHA)),
    Hora_Promedio = mean(HORA_NUM, na.rm = TRUE),
    Hora_Mediana = median(HORA_NUM, na.rm = TRUE),
    Desviacion_Hora = sd(HORA_NUM, na.rm = TRUE),
    Dia_Mas_Accidentes = names(which.max(table(DIA_SEMANA))),
    Franja_Mas_Accidentes = names(which.max(table(HORA_CATEGORIA)))
  )

print("Resumen Estadístico Temporal:")
print(resumen_temporal)

