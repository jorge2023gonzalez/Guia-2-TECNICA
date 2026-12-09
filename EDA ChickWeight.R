# Análisis Exploratorio con ChickWeight
# Carga del conjunto de datos base
pollitos <- ChickWeight
# FASE 1. CONOCER LOS DATOS
# 1(a) Inspección inicial
head(pollitos)       # Primeras 6 filas
tail(pollitos)       # Últimas 6 filas
dim(pollitos)        # Dimensiones
str(pollitos)        # Estructura y tipos de variables
summary(pollitos)    # Resumen estadístico general

# Conteo de pollitos por dieta al inicio (Time == 0)
inicio_dieta <- table(pollitos$Diet[pollitos$Time == 0])
print(inicio_dieta)

# FASE 2. CALIDAD Y LIMPIEZA (REGISTROS INCOMPLETOS O DESERCIÓN)
# Valores faltantes (NA) y registros duplicados
cat("Total de valores NA:", sum(is.na(pollitos)), "\n")
cat("Total de filas duplicadas:", sum(duplicated(pollitos)), "\n")
# Conteo de mediciones por pollito, creación de pl, d21 y por_pollito
conteo_med <- table(pollitos$Chick)
incompletos <- names(conteo_med[conteo_med < 12])
completos <- names(conteo_med[conteo_med == 12])
cat("Pollitos con menos de 12 mediciones:", length(incompletos), "->", incompletos, "\n")
# Objeto pl: solo pollitos completos (12 mediciones)
pl <- droplevels(subset(pollitos, Chick %in% completos))
# Objeto d21: corte transversal del día 21
d21 <- droplevels(subset(pollitos, Time == 21))
# Verificar si los pollitos de d21 son exactamente los mismos que los de pl
mismos_pollitos <- identical(sort(unique(as.character(pl$Chick))),
                             sort(unique(as.character(d21$Chick))))
cat("¿Los pollitos de d21 son idénticos a los de pl?:", mismos_pollitos, "\n")

# Objeto por_pollito: una fila por pollito completo (días 0, 10, 21 y ganancia)
p0  <- subset(pl, Time == 0,  select = c(Chick, Diet, weight))
p10 <- subset(pl, Time == 10, select = c(Chick, weight))
p21 <- subset(pl, Time == 21, select = c(Chick, weight))

names(p0)[3]  <- "peso_d0"
names(p10)[2] <- "peso_d10"
names(p21)[2] <- "peso_d21"

por_pollito <- merge(merge(p0, p10, by = "Chick"), p21, by = "Chick")
por_pollito$ganancia_total <- por_pollito$peso_d21 - por_pollito$peso_d0
head(por_pollito)


# Porcentaje excluido (filas y pollitos) y análisis de deserción por dieta
pct_filas_excl <- round(((nrow(pollitos) - nrow(pl)) / nrow(pollitos)) * 100, 2)
pct_pollitos_excl <- round((length(incompletos) / length(conteo_med)) * 100, 2)

cat("Porcentaje de filas excluidas:", pct_filas_excl, "% (de 578 a", nrow(pl), "filas)\n")
cat("Porcentaje de pollitos excluidos:", pct_pollitos_excl, "% (5 de 50 pollitos)\n")
# Dietas de los pollitos excluidos
excluidos_df <- unique(subset(pollitos, Chick %in% incompletos, select = c(Chick, Diet)))
print(excluidos_df)
print(table(excluidos_df$Diet))


# FASE 3. RESUMEN ESTADÍSTICO NUMÉRICO
# Tabla de resumen para weight y valores de Time (usando pl)
w <- pl$weight
resumen_pl <- data.frame(
  Variable = "weight (pl)",
  n        = length(w),
  Media    = round(mean(w), 2),
  Mediana  = round(median(w), 2),
  DE       = round(sd(w), 2),
  CV_pct   = round((sd(w) / mean(w)) * 100, 2),
  Min      = min(w),
  Q1       = quantile(w, 0.25),
  Q3       = quantile(w, 0.75),
  Max      = max(w),
  IQR      = IQR(w)
)
rownames(resumen_pl) <- NULL
print(resumen_pl)

cat("Valores distintos de Time:", sort(unique(pl$Time)), "\n")
# Resumen de weight por dieta al día 21 (usando d21) y comparación vs Dieta 1
resumen_d21 <- do.call(rbind, lapply(levels(d21$Diet), function(d) {
  sub_w <- d21$weight[d21$Diet == d]
  data.frame(
    Dieta   = d,
    n       = length(sub_w),
    Media   = round(mean(sub_w), 2),
    Mediana = round(median(sub_w), 2),
    DE      = round(sd(sub_w), 2),
    CV_pct  = round((sd(sub_w) / mean(sub_w)) * 100, 2)
  )
}))

media_d1 <- resumen_d21$Media[resumen_d21$Dieta == "1"]
resumen_d21$Dif_Gramos <- round(resumen_d21$Media - media_d1, 2)
resumen_d21$Dif_Pct    <- round(((resumen_d21$Media - media_d1) / media_d1) * 100, 2)
print(resumen_d21)


# FASE 4. ANÁLISIS UNIVARIADO
# Histograma de weight (usando pl) con densidad, media y mediana
hist(pl$weight, probability = TRUE, breaks = 18, col = "lightblue", border = "white",
     main = "Distribución Global del Peso en Pollitos Completos (pl)",
     xlab = "Peso (g)", ylab = "Densidad")
lines(density(pl$weight), col = "darkblue", lwd = 2)
abline(v = mean(pl$weight), col = "red", lwd = 2, lty = 2)
abline(v = median(pl$weight), col = "darkgreen", lwd = 2, lty = 1)
legend("topright",
       legend = c(paste("Media =", round(mean(pl$weight), 2), "g"),
                  paste("Mediana =", median(pl$weight), "g"),
                  "Densidad"),
       col = c("red", "darkgreen", "darkblue"), lty = c(2, 1, 1), lwd = 2)
# Histogramas de peso por dieta al día 21 (d21) + gráfico de barras inicio vs fin
colores_dieta <- c("#66c2a5", "#fc8d62", "#8da0cb", "#e78ac3")

par(mfrow = c(2, 2))
for (i in 1:4) {
  d <- as.character(i)
  sub_d <- d21$weight[d21$Diet == d]
  hist(sub_d, breaks = seq(50, 400, by = 50), xlim = c(50, 400), ylim = c(0, 6),
       col = colores_dieta[i], border = "white",
       main = paste("Peso Día 21 - Dieta", d), xlab = "Peso (g)", ylab = "Frecuencia")
}
par(mfrow = c(1, 1))
# Gráfico de barras agrupadas: inicio vs completaron por dieta
fin_dieta <- table(d21$Diet)
matriz_conteo <- rbind(Inicio = inicio_dieta, Completaron = fin_dieta)

bp <- barplot(matriz_conteo, beside = TRUE, col = c("gray70", "steelblue"),
              ylim = c(0, 24), main = "Pollitos al Inicio vs Completaron por Dieta",
              xlab = "Dieta", ylab = "Cantidad de pollitos")
text(bp, matriz_conteo + 0.8, labels = matriz_conteo, font = 2)
legend("topright", legend = c("Inicio (Día 0)", "Completaron (Día 21)"),
       fill = c("gray70", "steelblue"))

# Gráfico Q-Q (d21), CV por día y diagramas de caja por día (pl)
qqnorm(d21$weight, main = "Gráfico Q-Q Normal del Peso al Día 21 (d21)",
       pch = 19, col = "darkblue")
qqline(d21$weight, col = "red", lwd = 2)
# CV% en días 0, 10 y 21 (usando pl)
dias_eval <- c(0, 10, 21)
cv_dias <- sapply(dias_eval, function(t) {
  sub_t <- pl$weight[pl$Time == t]
  round((sd(sub_t) / mean(sub_t)) * 100, 2)
})
names(cv_dias) <- paste0("Dia_", dias_eval)
print(cv_dias)
# Diagramas de caja del peso por día (usando pl)
boxplot(weight ~ Time, data = pl, col = "lightcyan",
        main = "Evolución de la Distribución del Peso por Día (pl)",
        xlab = "Día del experimento (Time)", ylab = "Peso (g)")


# FASE 5. VALORES ATÍPICOS (REGLA DE TUKEY: 1.5 * IQR)
# Función de Tukey aplicada a d21 (global y por dieta)
tukey_df <- function(df_sub) {
  w_sub <- df_sub$weight
  q1 <- quantile(w_sub, 0.25)
  q3 <- quantile(w_sub, 0.75)
  iqr <- q3 - q1
  lim_inf <- q1 - 1.5 * iqr
  lim_sup <- q3 + 1.5 * iqr
  df_sub[w_sub < lim_inf | w_sub > lim_sup, ]
}
cat("--- Atípicos en d21 Global ---\n")
print(tukey_df(d21))
cat("--- Atípicos en d21 por Dieta ---\n")
for (d in levels(d21$Diet)) {
  atip_d <- tukey_df(subset(d21, Diet == d))
  cat("Dieta", d, ":", nrow(atip_d), "atípicos\n")
  if (nrow(atip_d) > 0) print(atip_d)
}
# Diagrama de caja del peso por dieta en d21
boxplot(weight ~ Diet, data = d21, col = colores_dieta,
        main = "Peso al Día 21 por Dieta - Regla de Tukey (d21)",
        xlab = "Dieta", ylab = "Peso al día 21 (g)")


# FASE 6. ANÁLISIS BIVARIADO
# Dispersión Time vs weight (usando pl)
plot(pl$Time, pl$weight, col = colores_dieta[pl$Diet], pch = 19,
     main = "Trayectoria de Peso vs Día por Dieta (pl)",
     xlab = "Día (Time)", ylab = "Peso (g)")
abline(lm(weight ~ Time, data = pl), col = "black", lwd = 2, lty = 2)
legend("topleft", legend = paste("Dieta", 1:4), col = colores_dieta, pch = 19)
r_time_w <- cor(pl$Time, pl$weight)
cat("Correlación lineal r (Time vs weight en pl):", round(r_time_w, 4), "\n")
# Matriz de dispersión y mapa de calor (usando por_pollito)
vars_pp <- por_pollito[, c("peso_d0", "peso_d10", "peso_d21", "ganancia_total")]
pairs(vars_pp, col = colores_dieta[por_pollito$Diet], pch = 19,
      main = "Matriz de Dispersión por Pollito (Días 0, 10, 21 y Ganancia)")
mat_cor_pp <- cor(vars_pp)
print(round(mat_cor_pp, 3))
paleta_calor <- colorRampPalette(c("steelblue", "white", "firebrick"))(100)
image(1:4, 1:4, t(mat_cor_pp[4:1, ]), col = paleta_calor, zlim = c(-1, 1),
      axes = FALSE, xlab = "", ylab = "",
      main = "Mapa de Calor de Correlaciones por Pollito")
axis(1, at = 1:4, labels = colnames(mat_cor_pp))
axis(2, at = 1:4, labels = rev(colnames(mat_cor_pp)))
for (i in 1:4) {
  for (j in 1:4) {
    text(j, 5 - i, labels = round(mat_cor_pp[i, j], 3), font = 2, cex = 1.1)
  }
}


# FASE 7. ANÁLISIS MULTIVARIADO
# Curvas de crecimiento promedio por dieta (usando pl)
medias_dia_dieta <- tapply(pl$weight, list(pl$Time, pl$Diet), mean)
print(round(medias_dia_dieta, 2))
dias_num <- as.numeric(rownames(medias_dia_dieta))
matplot(dias_num, medias_dia_dieta, type = "b", pch = 19, lwd = 2, lty = 1,
        col = colores_dieta, xaxt = "n",
        main = "Curvas de Crecimiento Promedio por Dieta (pl)",
        xlab = "Día del experimento (escala real)", ylab = "Peso promedio (g)")
axis(1, at = dias_num, labels = dias_num)
legend("topleft", legend = paste("Dieta", 1:4), col = colores_dieta, pch = 19, lwd = 2)
# Diferencia porcentual respecto a Dieta 1 por día
dif_pct_dieta <- sweep(medias_dia_dieta, 1, medias_dia_dieta[, "1"],
                       function(x, ref) round(((x - ref) / ref) * 100, 2))
print(dif_pct_dieta)

# PCA sobre pesos en días 0, 8, 14 y 21 (pollitos completos)
p8  <- subset(pl, Time == 8,  select = c(Chick, weight)); names(p8)[2]  <- "peso_d8"
p14 <- subset(pl, Time == 14, select = c(Chick, weight)); names(p14)[2] <- "peso_d14"
tabla_pca <- merge(merge(p0, p8, by = "Chick"), merge(p14, p21, by = "Chick"), by = "Chick")
pca_chick <- prcomp(tabla_pca[, c("peso_d0", "peso_d8", "peso_d14", "peso_d21")],
                    center = TRUE, scale. = TRUE)
summary(pca_chick)
print(round(pca_chick$rotation, 3))
var_exp_c <- round(summary(pca_chick)$importance[2, 1:2] * 100, 1)
plot(pca_chick$x[, 1], pca_chick$x[, 2],
     col = colores_dieta[tabla_pca$Diet], pch = 19, cex = 1.3,
     main = "PCA de Trayectorias de Peso (Días 0, 8, 14 y 21)",
     xlab = paste0("PC1 (", var_exp_c[1], "% varianza)"),
     ylab = paste0("PC2 (", var_exp_c[2], "% varianza)"))
abline(h = 0, v = 0, lty = 2, col = "gray")
legend("topright", legend = paste("Dieta", 1:4), col = colores_dieta, pch = 19)



# FASE 8. ANÁLISIS DE SENSIBILIDAD (EFECTO DE EXCLUIR POLLITOS INCOMPLETOS)
# Comparación de promedios por dieta: pollitos (todos) vs pl (completos)
# Promedio de todas las mediciones
prom_todos_all <- tapply(pollitos$weight, pollitos$Diet, mean)
prom_pl_all    <- tapply(pl$weight, pl$Diet, mean)
dif_all        <- round(((prom_pl_all - prom_todos_all) / prom_todos_all) * 100, 2)
# Promedio en dos días intermedios: Día 10 y Día 20
prom_todos_d10 <- tapply(pollitos$weight[pollitos$Time == 10], pollitos$Diet[pollitos$Time == 10], mean)
prom_pl_d10    <- tapply(pl$weight[pl$Time == 10], pl$Diet[pl$Time == 10], mean)
dif_d10        <- round(((prom_pl_d10 - prom_todos_d10) / prom_todos_d10) * 100, 2)
prom_todos_d20 <- tapply(pollitos$weight[pollitos$Time == 20], pollitos$Diet[pollitos$Time == 20], mean)
prom_pl_d20    <- tapply(pl$weight[pl$Time == 20], pl$Diet[pl$Time == 20], mean)
dif_d20        <- round(((prom_pl_d20 - prom_todos_d20) / prom_todos_d20) * 100, 2)
tabla_sens_chick <- data.frame(
  Dieta = 1:4,
  Todos_Global = round(prom_todos_all, 2),
  PL_Global    = round(prom_pl_all, 2),
  Dif_Global_Pct = dif_all,
  Todos_D10 = round(prom_todos_d10, 2),
  PL_D10    = round(prom_pl_d10, 2),
  Dif_D10_Pct = dif_d10,
  Todos_D20 = round(prom_todos_d20, 2),
  PL_D20    = round(prom_pl_d20, 2),
  Dif_D20_Pct = dif_d20
)
print(tabla_sens_chick)

# Último peso observado de cada pollito excluido vs promedio de su dieta a esa edad
sub_excl <- subset(pollitos, Chick %in% incompletos)
ultimo_obs <- do.call(rbind, lapply(split(sub_excl, sub_excl$Chick, drop = TRUE), function(df) {
  fila <- df[which.max(df$Time), ]
  prom_grupo <- mean(pl$weight[pl$Diet == fila$Diet & pl$Time == fila$Time])
  data.frame(
    Chick = fila$Chick,
    Diet = fila$Diet,
    Ultimo_Dia = fila$Time,
    Ultimo_Peso = fila$weight,
    Promedio_Dieta_Mismo_Dia = round(prom_grupo, 2),
    Diferencia_g = round(fila$weight - prom_grupo, 2)
  )
}))
print(ultimo_obs)
