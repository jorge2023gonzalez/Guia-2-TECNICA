#Análisis Exploratorio con airquality
# Preparación inicial: cargar datos y crear variable Mes como factor con nombres
datos <- airquality
datos$Mes <- factor(datos$Month,
                    levels = 5:9,
                    labels = c("May", "Jun", "Jul", "Ago", "Sep"))
# FASE 1. CONOCER LOS DATOS
# 1(a) Inspección inicial
head(datos)       # Primeras 6 filas
tail(datos)       # Últimas 6 filas
dim(datos)        # Dimensiones: 153 filas y 7 columnas (incluyendo Mes)
str(datos)        # Estructura y tipos de datos
summary(datos)    # Resumen estadístico inicial
# INTERPRETACIÓN FASE 1(a):
# - El dataset tiene 153 observaciones diarias (de mayo a septiembre de 1973 en NY)
#   y 6 variables originales más la nueva variable 'Mes'.
# - Tipos de variables:
# Ozone (int): concentración de ozono en ppb (variable numérica discreta/continua).
# Solar.R (int): radiación solar en Langleys (numérica).
# Wind (num): velocidad promedio del viento en mph (numérica continua).
# Temp (int): temperatura máxima diaria en grados Fahrenheit (numérica).
# Month (int) y Day (int): mes y día del mes (enteros temporales).
# Mes (Factor): variable categórica ordinal con 5 niveles (May a Sep).
# - Columnas con valores faltantes (NA): únicamente 'Ozone' (37 NAs) y 'Solar.R' (7 NAs).

# FASE 2. CALIDAD Y LIMPIEZA DE LOS DATOS
#Conteo y porcentaje de NAs por columna, filas con NAs y duplicados
na_conteo <- colSums(is.na(datos))
na_porcentaje <- round((na_conteo / nrow(datos)) * 100, 2)
tabla_na <- data.frame(Faltantes = na_conteo, Porcentaje = na_porcentaje)
print(tabla_na)

filas_con_na <- sum(!complete.cases(datos))
filas_duplicadas <- sum(duplicated(datos))

cat("Filas con al menos un NA:", filas_con_na, "\n")
cat("Filas duplicadas:", filas_duplicadas, "\n")

#Copia limpia y porcentaje de filas perdidas
datos_limpios <- na.omit(datos)
filas_perdidas <- nrow(datos) - nrow(datos_limpios)
pct_perdido <- round((filas_perdidas / nrow(datos)) * 100, 2)

cat("Filas en base limpia:", nrow(datos_limpios), "\n")
cat("Porcentaje de filas perdidas:", pct_perdido, "%\n")
# - 'Ozone' presenta 37 faltantes (24.18%) y 'Solar.R' presenta 7 faltantes (4.58%).
# - Hay 42 filas con al menos un NA (en 2 días faltan ambas variables simultáneamente)
#   y 0 filas duplicadas.
# - Al aplicar eliminación por lista (na.omit) se pierde el 27.45% de los registros
#   (quedando 111 filas). Para análisis multivariados o PCA es razonable crear una
#   copia limpia porque requieren matrices completas, pero perder casi un tercio de
#   los datos puede introducir sesgo si los NAs se concentran en ciertos meses; por
#   ello, en análisis univariados/bivariados conviene usar todos los datos disponibles
#   de cada variable y evaluar el impacto.

# FASE 3. RESUMEN ESTADÍSTICO NUMÉRICO
# Tabla resumen para Ozone, Solar.R, Wind y Temp
vars_num <- datos[, c("Ozone", "Solar.R", "Wind", "Temp")]

resumen_global <- data.frame(
  Variable = names(vars_num),
  n        = sapply(vars_num, function(x) sum(!is.na(x))),
  Media    = round(sapply(vars_num, mean, na.rm = TRUE), 2),
  Mediana  = round(sapply(vars_num, median, na.rm = TRUE), 2),
  DE       = round(sapply(vars_num, sd, na.rm = TRUE), 2),
  CV_pct   = round(sapply(vars_num, function(x) sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE) * 100), 2),
  Min      = sapply(vars_num, min, na.rm = TRUE),
  Q1       = sapply(vars_num, quantile, probs = 0.25, na.rm = TRUE),
  Q3       = sapply(vars_num, quantile, probs = 0.75, na.rm = TRUE),
  Max      = sapply(vars_num, max, na.rm = TRUE),
  IQR      = sapply(vars_num, IQR, na.rm = TRUE)
)
rownames(resumen_global) <- NULL
print(resumen_global)

# Media, moda y mediana de Ozone, Temp y Wind por mes
calc_moda <- function(x) {
  x <- na.omit(x)
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

resumen_mes <- do.call(rbind, lapply(levels(datos$Mes), function(m) {
  sub <- datos[datos$Mes == m, ]
  data.frame(
    Mes = m,
    Ozone_Media = round(mean(sub$Ozone, na.rm = TRUE), 2),
    Ozone_Mediana = median(sub$Ozone, na.rm = TRUE),
    Ozone_Moda = calc_moda(sub$Ozone),
    Temp_Media = round(mean(sub$Temp, na.rm = TRUE), 2),
    Temp_Mediana = median(sub$Temp, na.rm = TRUE),
    Temp_Moda = calc_moda(sub$Temp),
    Wind_Media = round(mean(sub$Wind, na.rm = TRUE), 2),
    Wind_Mediana = median(sub$Wind, na.rm = TRUE),
    Wind_Moda = calc_moda(sub$Wind)
  )
}))
print(resumen_mes)

# FASE 4. ANÁLISIS UNIVARIADO
# Histograma de Ozone con curva de densidad, media y mediana
ozone_val <- na.omit(datos$Ozone)
hist(ozone_val, probability = TRUE, breaks = 15, col = "lightblue", border = "white",
     main = "Distribución Global de Ozono (Ozone)",
     xlab = "Ozono (ppb)", ylab = "Densidad")
lines(density(ozone_val), col = "darkblue", lwd = 2)
abline(v = mean(ozone_val), col = "red", lwd = 2, lty = 2)
abline(v = median(ozone_val), col = "darkgreen", lwd = 2, lty = 1)
legend("topright",
       legend = c(paste("Media =", round(mean(ozone_val), 2)),
                  paste("Mediana =", median(ozone_val)),
                  "Densidad"),
       col = c("red", "darkgreen", "darkblue"),
       lty = c(2, 1, 1), lwd = 2)

# Histogramas de Ozone por mes con mismas escalas en los ejes
par(mfrow = c(2, 3))
for (m in levels(datos$Mes)) {
  sub_oz <- na.omit(datos$Ozone[datos$Mes == m])
  hist(sub_oz, breaks = seq(0, 180, by = 20), xlim = c(0, 180), ylim = c(0, 15),
       col = "steelblue", border = "white",
       main = paste("Ozono -", m), xlab = "Ozono (ppb)", ylab = "Frecuencia")
}
par(mfrow = c(1, 1))

# Gráficos de barras: válidos y faltantes (NA) de Ozone por mes
validos_mes <- tapply(!is.na(datos$Ozone), datos$Mes, sum)
na_mes <- tapply(is.na(datos$Ozone), datos$Mes, sum)

par(mfrow = c(1, 2))
bp1 <- barplot(validos_mes, col = "seagreen3", ylim = c(0, 35),
               main = "Registros Válidos de Ozone por Mes",
               xlab = "Mes", ylab = "Cantidad de días")
text(bp1, validos_mes + 1.5, labels = validos_mes, font = 2)

bp2 <- barplot(na_mes, col = "tomato", ylim = c(0, 25),
               main = "Registros Faltantes (NA) de Ozone por Mes",
               xlab = "Mes", ylab = "Cantidad de días faltantes")
text(bp2, na_mes + 1.2, labels = na_mes, font = 2)

# Tres diagramas de caja
# Ozone global horizontal con fivenum() e IQR
fn <- fivenum(datos$Ozone)
iqr_oz <- IQR(datos$Ozone, na.rm = TRUE)
boxplot(datos$Ozone, horizontal = TRUE, col = "gold",
        main = "Diagrama de Caja Global de Ozone", xlab = "Ozono (ppb)")
mtext(paste0("fivenum: Min=", fn[1], ", Q1=", fn[2], ", Med=", fn[3],
             ", Q3=", fn[4], ", Max=", fn[5], " | IQR=", iqr_oz),
      side = 3, line = 0.3, cex = 0.85)
# Ozone por mes en orden cronológico con color distinto
colores_mes <- c("#66c2a5", "#fc8d62", "#8da0cb", "#e78ac3", "#a6d854")
boxplot(Ozone ~ Mes, data = datos, col = colores_mes,
        main = "Distribución de Ozone por Mes",
        xlab = "Mes", ylab = "Ozono (ppb)")
# Cuatro variables numéricas estandarizadas con scale()
vars_estandar <- scale(datos[, c("Ozone", "Solar.R", "Wind", "Temp")])
boxplot(vars_estandar, col = c("skyblue", "orange", "lightgreen", "pink"),
        main = "Variables Numéricas Estandarizadas (Z-scores)",
        ylab = "Desviaciones estándar (Z)")
abline(h = 0, lty = 2, col = "gray40")

# FASE 5. VALORES ATÍPICOS (REGLA DE TUKEY: 1.5 * IQR)
# Función de Tukey ignorando NAs
detectar_tukey <- function(x) {
  x_limpio <- na.omit(x)
  q1 <- quantile(x_limpio, 0.25)
  q3 <- quantile(x_limpio, 0.75)
  iqr <- q3 - q1
  lim_inf <- q1 - 1.5 * iqr
  lim_sup <- q3 + 1.5 * iqr
  atipicos <- x_limpio[x_limpio < lim_inf | x_limpio > lim_sup]
  return(list(n_atipicos = length(atipicos), valores = as.numeric(atipicos)))
}
par(mfrow = c(1, 1))
# Aplicar a nivel global
cat("--- Atípicos globales (Tukey) ---\n")
for (v in c("Ozone", "Solar.R", "Wind", "Temp")) {
  res <- detectar_tukey(datos[[v]])
  cat(v, ":", res$n_atipicos, "atípicos ->", res$valores, "\n")
}
# Aplicar a Ozone por mes
cat("--- Atípicos de Ozone por mes (Tukey) ---\n")
for (m in levels(datos$Mes)) {
  res_m <- detectar_tukey(datos$Ozone[datos$Mes == m])
  cat(m, ":", res_m$n_atipicos, "atípicos ->", res_m$valores, "\n")
}

# Visualización y análisis de fecha del máximo de Ozone
boxplot(Ozone ~ Mes, data = datos, col = colores_mes,
        main = "Detección de Atípicos de Ozone por Mes (Tukey)",
        xlab = "Mes", ylab = "Ozono (ppb)")
idx_max <- which.max(datos$Ozone)
print(datos[idx_max, ])


# FASE 6. ANÁLISIS BIVARIADO
# Diagrama de dispersión Temp vs Ozone coloreado por mes + recta + r
plot(datos$Temp, datos$Ozone,
     col = colores_mes[datos$Mes], pch = 19, cex = 1.2,
     main = "Relación entre Temperatura y Ozono por Mes",
     xlab = "Temperatura Máxima (°F)", ylab = "Ozono (ppb)")
modelo_lin <- lm(Ozone ~ Temp, data = datos)
abline(modelo_lin, col = "black", lwd = 2, lty = 2)
legend("topleft", legend = levels(datos$Mes), col = colores_mes, pch = 19, title = "Mes")
r_temp_oz <- cor(datos$Temp, datos$Ozone, use = "complete.obs")
cat("Correlación r (Temp vs Ozone):", round(r_temp_oz, 4), "\n")
# Matriz de dispersión y mapa de calor de correlaciones
vars_4 <- datos[, c("Ozone", "Solar.R", "Wind", "Temp")]
pairs(vars_4, col = colores_mes[datos$Mes], pch = 19,
      main = "Matriz de Dispersión de Variables Climáticas")
# Matriz de correlación con pairwise.complete.obs
mat_cor <- cor(vars_4, use = "pairwise.complete.obs")
print(round(mat_cor, 3))
# Mapa de calor en R base con valores escritos en cada celda
paleta_calor <- colorRampPalette(c("steelblue", "white", "firebrick"))(100)
image(1:4, 1:4, t(mat_cor[4:1, ]), col = paleta_calor, zlim = c(-1, 1),
      axes = FALSE, xlab = "", ylab = "",
      main = "Mapa de Calor de Correlaciones (r)")
axis(1, at = 1:4, labels = colnames(mat_cor))
axis(2, at = 1:4, labels = rev(colnames(mat_cor)))
for (i in 1:4) {
  for (j in 1:4) {
    text(j, 5 - i, labels = round(mat_cor[i, j], 2), font = 2, cex = 1.1)
  }
}


# FASE 7. ANÁLISIS MULTIVARIADO
# Gráfico multivariado: Temp (X), Ozone (Y), Wind (tamaño), Mes (color)
tam_viento <- (datos$Wind / max(datos$Wind, na.rm = TRUE)) * 3 + 0.5
plot(datos$Temp, datos$Ozone,
     col = colores_mes[datos$Mes], pch = 19, cex = tam_viento,
     main = "Ozono vs Temperatura, Viento (tamaño) y Mes (color)",
     xlab = "Temperatura (°F)", ylab = "Ozono (ppb)")
legend("topleft", legend = levels(datos$Mes), col = colores_mes, pch = 19, title = "Mes")
# Correlación Temp vs Ozone dentro de cada mes
cor_por_mes <- sapply(levels(datos$Mes), function(m) {
  sub <- datos[datos$Mes == m, ]
  round(cor(sub$Temp, sub$Ozone, use = "complete.obs"), 3)
})
print(cor_por_mes)
# Análisis de Componentes Principales (PCA) estandarizado
pca_res <- prcomp(datos_limpios[, c("Ozone", "Solar.R", "Wind", "Temp")],
                  center = TRUE, scale. = TRUE)
summary(pca_res)
print(round(pca_res$rotation, 3))
# Gráfico PC1 vs PC2 coloreado por mes
var_exp <- round(summary(pca_res)$importance[2, 1:2] * 100, 1)
plot(pca_res$x[, 1], pca_res$x[, 2],
     col = colores_mes[datos_limpios$Mes], pch = 19, cex = 1.2,
     main = "PCA: PC1 vs PC2 Coloreado por Mes",
     xlab = paste0("PC1 (", var_exp[1], "% varianza)"),
     ylab = paste0("PC2 (", var_exp[2], "% varianza)"))
abline(h = 0, v = 0, lty = 2, col = "gray")
legend("topright", legend = levels(datos_limpios$Mes), col = colores_mes, pch = 19)


# FASE 8. ANÁLISIS DE SENSIBILIDAD (EFECTO DE LOS VALORES FALTANTES)
# Comparación de promedios: base original vs base limpia
vars_nombres <- c("Ozone", "Solar.R", "Wind", "Temp")
prom_orig <- sapply(datos[, vars_nombres], mean, na.rm = TRUE)
prom_limp <- sapply(datos_limpios[, vars_nombres], mean)
dif_pct <- round(((prom_limp - prom_orig) / prom_orig) * 100, 2)
tabla_sensibilidad <- data.frame(
  Variable = vars_nombres,
  Media_Original = round(prom_orig, 2),
  Media_Limpia = round(prom_limp, 2),
  Diferencia_Pct = dif_pct
)
print(tabla_sensibilidad)
# Tabla cruzada de presencia de Ozone por mes
tabla_na_mes <- table(Mes = datos$Mes, Tiene_Ozone = !is.na(datos$Ozone))
print(tabla_na_mes)
print(round(prop.table(tabla_na_mes, margin = 1) * 100, 1))