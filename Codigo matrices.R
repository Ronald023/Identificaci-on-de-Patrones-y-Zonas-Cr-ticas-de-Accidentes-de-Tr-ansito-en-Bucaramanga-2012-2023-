# Instalar el paquete tidyverse (incluye dplyr, tidyr, ggplot2, etc.)
install.packages("tidyverse")

# Instalar reshape2 para manipulación de datos
install.packages("reshape2")

# Instalar vcd para gráficos de mosaico
install.packages("vcd")

# Instalar readr para mejor importación de CSV (opcional pero recomendado)
install.packages("readr")

install.packages("readr")

# Cargar librerías necesarias
library(tidyverse)
library(ggplot2)
library(reshape2)
library(vcd)
library(readr)

# 1. Importar el archivo CSV
accidentes <- read_csv("accidentes_bmanga.csv")

# Ver estructura inicial
str(accidentes)
head(accidentes)

# 2. Transformaciones necesarias

# Limpiar nombres de columnas
names(accidentes) <- tolower(names(accidentes))

# Convertir variables categóricas a factores
accidentes <- accidentes 
  mutate(
    año = as.factor(año),
    mes = as.factor(mes),
    día = as.factor(día),
    gravedad = as.factor(gravedad),
    barrio = as.factor(barrio),
    comuna = as.factor(comuna),
    propietario.de.vehículo = as.factor(propietario.de.vehículo),
    diurnio.nocturno = as.factor(diurnio.nocturno)
  )

# Verificar valores missing
colSums(is.na(accidentes))

# 3. Creación de matrices de frecuencia

# Función auxiliar para calcular frecuencias de vehículos involucrados
calcular_frecuencia_vehiculos <- function(df) {
  vehiculos <- df %>%
    select(automovil, campero, camioneta, micro, buseta, bus, camion, 
           volqueta, moto, bicicleta, otro) %>%
    summarise_all(sum) %>%
    t() %>%
    as.data.frame() %>%
    rename(Frecuencia = V1) %>%
    mutate(Vehiculo = rownames(.)) %>%
    select(Vehiculo, Frecuencia)
  
  return(vehiculos)
}

## 3.1 Matriz de Frecuencia de Involucramiento por Tipo de Vehículo y Año
matriz_año_vehiculo <- accidentes %>%
  group_by(año) %>%
  do(calcular_frecuencia_vehiculos(.)) %>%
  spread(key = año, value = Frecuencia, fill = 0)

# Convertir a matriz
mat_año_veh <- as.matrix(matriz_año_vehiculo[, -1])
rownames(mat_año_veh) <- matriz_año_vehiculo$Vehiculo

print("Matriz de Frecuencia por Año y Vehículo:")
print(mat_año_veh)

# Visualización: Heatmap
ggplot(melt(mat_año_veh), aes(x = Var2, y = Var1, fill = value)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "red") +
  labs(title = "Involucramiento de Vehículos por Año",
       x = "Año", y = "Tipo de Vehículo") +
  theme_minimal()

## 3.2 Matriz de Frecuencia de Involucramiento por Tipo de Vehículo y Zona Geográfica
# Usaremos comuna como zona geográfica

matriz_comuna_vehiculo <- accidentes %>%
  filter(comuna != "NO DISPONIBLE") %>%
  group_by(comuna) %>%
  do(calcular_frecuencia_vehiculos(.)) %>%
  spread(key = comuna, value = Frecuencia, fill = 0)

# Convertir a matriz
mat_comuna_veh <- as.matrix(matriz_comuna_vehiculo[, -1])
rownames(mat_comuna_veh) <- matriz_comuna_vehiculo$Vehiculo

print("Matriz de Frecuencia por Comuna y Vehículo:")
print(mat_comuna_veh)

# Visualización: Mosaic plot
mosaicplot(t(mat_comuna_veh), main = "Involucramiento por Comuna y Vehículo",
           color = TRUE, las = 1, cex.axis = 0.7)

## 3.3 Matriz de Tasa de Involucramiento por Tipo de Vehículo y Población/Zona
# (Nota: Necesitaríamos datos de población por comuna para tasas reales)
# En su lugar, calcularemos proporciones relativas por comuna

matriz_proporcion_comuna <- prop.table(mat_comuna_veh, margin = 2) * 100

print("Matriz de Proporción por Comuna y Vehículo (%):")
print(round(matriz_proporcion_comuna, 2))

# Visualización: Heatmap de proporciones
ggplot(melt(matriz_proporcion_comuna), aes(x = Var2, y = Var1, fill = value)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "blue") +
  labs(title = "Proporción de Involucramiento por Comuna y Vehículo (%)",
       x = "Comuna", y = "Tipo de Vehículo") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

## 3.4 Matriz de Co-Ocurrencia entre Tipos de Vehículos en un Accidente
# Crear matriz de co-ocurrencia (qué vehículos aparecen juntos en accidentes)

# Seleccionar columnas de vehículos
vehiculos <- accidentes %>%
  select(automovil, campero, camioneta, micro, buseta, bus, camion, volqueta, moto, bicicleta, otro)

# Convertir a binario (1 = involucrado, 0 = no involucrado)
vehiculos_bin <- ifelse(vehiculos > 0, 1, 0)

# Calcular matriz de co-ocurrencia
matriz_coocurrencia <- crossprod(as.matrix(vehiculos_bin))

print("Matriz de Co-Ocurrencia entre Vehículos:")
print(matriz_coocurrencia)

# Visualización: Heatmap de co-ocurrencia
ggplot(melt(matriz_coocurrencia), aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "darkgreen") +
  labs(title = "Co-Ocurrencia de Vehículos en Accidentes",
       x = "Vehículo", y = "Vehículo") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# 4. Análisis adicional: Gravedad por tipo de vehículo

gravedad_vehiculo <- accidentes %>%
  select(gravedad, automovil:otro) %>%
  pivot_longer(-gravedad, names_to = "vehiculo", values_to = "involucrado") %>%
  filter(involucrado > 0) %>%
  group_by(gravedad, vehiculo) %>%
  summarise(total = sum(involucrado), .groups = "drop") %>%
  spread(key = gravedad, value = total, fill = 0)

print("Gravedad de accidentes por tipo de vehículo:")
print(gravedad_vehiculo)

# Visualización
ggplot(gravedad_vehiculo, aes(x = vehiculo, y = `Con heridos`, fill = vehiculo)) +
  geom_bar(stat = "identity") +
  labs(title = "Accidentes con heridos por tipo de vehículo",
       x = "Tipo de vehículo", y = "Número de accidentes") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")