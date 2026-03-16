# ==============================================================================
# PROYECTO: ANÁLISIS DE COMPORTAMIENTO DE USUARIOS DE NETFLIX
# ==============================================================================

# 1. Cargar la base de datos
# Asegúrate de que el archivo CSV esté en tu directorio de trabajo (Working Directory)
netflix <- read.csv("../Desktop/Development/Python/Análisis_Netflix/Data/netflix_user_behavior_dataset.csv")

# Exploración inicial
names(netflix)
# str(netflix) # Descomentar para ver la estructura de los datos

# ==============================================================================
# PARTE 1: ANÁLISIS DE VARIABLES CUALITATIVAS Y SU RELACIÓN
# Variables seleccionadas: gender (Género) y subscription_type (Tipo de suscripción)
# ==============================================================================

# Extraer las variables
Sexo <- netflix$gender
Suscripcion <- netflix$subscription_type

# --- Tablas de frecuencias para Género ---
frec_abs <- table(Sexo) # Frecuencias absolutas
frec_rel <- prop.table(table(Sexo)) # Frecuencias relativas
frec_porcen <- prop.table(table(Sexo))*100 # Frecuencias relativas porcentuales

tabla_frecuencias_sexo <- data.frame(
  Sexo = names(frec_abs),
  Frecuencia_Absoluta = as.vector(frec_abs),
  Frecuencia_Relativa = as.vector(frec_rel),
  Frecuencia_Porcentual = as.vector(frec_porcen) 
)
print("Tabla de Frecuencias: Género")
print(tabla_frecuencias_sexo)

# --- Gráficos de barras para Género ---
# Desactivar notación científica
options(scipen = 999) 

par(mfrow=c(1,3)) # Mostrar 3 gráficos en una fila

# Frecuencia absoluta
barplot(frec_abs, col = c("darkgreen", "red", "blue"), main = "Frecuencia Absoluta: Género", ylab = "Frecuencia", las = 1)
# Frecuencia relativa
barplot(frec_rel, col = c("darkgreen", "red", "blue"), main = "Frecuencia Relativa: Género", ylab = "Proporción", ylim = c(0, max(frec_rel)+0.1))
# Frecuencia porcentual
barplot(frec_porcen, col = c("pink", "lightblue", "lightgreen"), main = "Frecuencia Porcentual: Género", ylab = "Porcentaje (%)")

par(mfrow=c(1,1)) # Volver a 1 gráfico por ventana


# --- Tablas de contingencia (Relacionar las dos cualitativas) ---
tabla_abs <- table(Sexo, Suscripcion)
print("Tabla de Contingencia Absoluta (Género vs Suscripción)")
print(tabla_abs)

# Proporciones por fila (100% dentro de cada Sexo)
tabla_fila <- prop.table(tabla_abs, 1)*100

# Proporciones por columna (100% dentro de cada tipo de Suscripción)
tabla_col <- prop.table(tabla_abs, 2)*100

# --- Gráfico de contingencia por fila ---
par(mar = c(7, 4, 4, 7)) # Ajustar márgenes para que quepa la leyenda

bp_fila <- barplot(tabla_fila, 
                   ylim = c(0, max(tabla_fila) + 20),
                   col = rainbow(nrow(tabla_fila)), 
                   beside = TRUE, 
                   main = "Porcentaje por fila (Género por Suscripción)", 
                   las = 1, 
                   cex.names = 0.8)

# Agregar valores encima de las barras
text(x = bp_fila, y = tabla_fila + 2, labels = round(tabla_fila, 1), cex = 0.7)

# Agregar leyenda fuera del gráfico
legend("topright", inset=c(-0.2,0), legend = rownames(tabla_fila), col = rainbow(nrow(tabla_fila)), pch = 15, title = "Género", cex = 0.8, xpd=TRUE)


# ==============================================================================
# PARTE 2: ANÁLISIS DE VARIABLES CUANTITATIVAS
# Variables seleccionadas: avg_watch_time_minutes (y puedes repetir con age)
# ==============================================================================

# Instalar librerías si no las tienes (Quita el '#' la primera vez que lo corras)
# install.packages("DescTools")
# install.packages("FinCal")
# install.packages("fdth")

library(DescTools)
library(FinCal)
library(fdth)

# Analizaremos el tiempo de visualización promedio
datos_cuant <- netflix$avg_watch_time_minutes

# --- 1. Medidas de localización ---
media <- mean(datos_cuant)
mediana <- median(datos_cuant)
moda <- Mode(datos_cuant)

cat("Media:", media, "\nMediana:", mediana, "\nModa:", moda[1], "\n")

# Cuartiles y percentiles
cuartiles <- quantile(datos_cuant, probs = c(0.25, 0.50, 0.75), type = 6)
percentiles <- quantile(datos_cuant, probs = seq(0.1, 0.9, by=0.1), type = 6)
resumen <- summary(datos_cuant, quantile.type = 6)

print("Cuartiles:")
print(cuartiles)
print("Resumen de los datos:")
print(resumen)

# --- 2. Medidas de dispersión ---
varianza <- var(datos_cuant)
desv_estandar <- sd(datos_cuant)
rango <- max(datos_cuant) - min(datos_cuant)
RIQ <- cuartiles[3] - cuartiles[1] # Rango Intercuartil

cat("Varianza:", varianza, "\nDesviación Estándar:", desv_estandar, "\nRango:", rango, "\nRango Intercuartil (RIQ):", as.vector(RIQ), "\n")

# Coeficiente de variación
cv_manual <- (desv_estandar / media) * 100
cat("Coeficiente de Variación (%):", cv_manual, "\n")


# --- 3. Tablas de Frecuencia para datos agrupados ---
# Usando la regla de Sturges de la librería fdth (como en el script de la profesora)
Tabla_frec_cuant <- fdt(datos_cuant, breaks = "Sturges")
print("Tabla de frecuencias para variable cuantitativa:")
print(Tabla_frec_cuant)

# --- 4. Histograma ---
par(mar = c(5, 4, 4, 2))

# 1. Calculamos el histograma (sin dibujarlo aún) para obtener la altura máxima
datos_hist <- hist(datos_cuant, plot = FALSE)
altura_maxima <- max(datos_hist$counts)

# 2. Dibujamos el histograma con el límite Y (ylim) dinámico y correcto
hist(datos_cuant, 
     main = "Tiempo Promedio de Visualización", 
     xlab="Minutos", 
     ylab = "Frecuencia absoluta", 
     col = "skyblue2", 
     right = FALSE,
     labels = TRUE, # Muestra los números encima de las barras
     ylim = c(0, altura_maxima * 1.2)) # Damos un 20% extra de espacio arriba

# --- 5. Boxplot ---
caja <- boxplot(datos_cuant, 
                col = "aquamarine2", 
                main = "Boxplot: Tiempo de Visualización", 
                ylab = "Minutos")

# Agregamos los valores de los estadísticos encima de cada línea
# Usamos un pequeño ajuste en 'x' para que no tapen la caja
text(x = 1.25, 
     y = c(caja$stats, caja$out), 
     labels = round(c(caja$stats, caja$out), 2), 
     adj = 0, col = "darkblue", font = 2, cex = 0.8)

# Imprimir información sobre outliers si los hay
cat("Valores de los bigotes (stats):\n", caja$stats, "\n")
cat("Valores atípicos (outliers):\n", caja$out, "\n")

# NOTA: Para realizar el análisis con la otra variable cuantitativa (Edad - 'age'), 
# simplemente cambia 'netflix$avg_watch_time_minutes' por 'netflix$age' en la línea 66.