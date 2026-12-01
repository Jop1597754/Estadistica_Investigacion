# Jop Rubén Escobedo Cruz
# Matrícula 1597754
# 27/10/2026

# Examen estadistica ----
#Construcion de los datos 

datos <- data.frame(
  Parcela = sprintf("P%02d", 1:30),
  Tratamiento = factor(
    rep(c("Testigo", "Ligero", "Moderado"), each = 10),
    levels = c("Testigo", "Ligero", "Moderado")
  ),
  Area_basal_inicial = c(
    32, 26, 39, 29, 43, 35, 28, 41, 34, 37,
    31, 42, 27, 38, 33, 45, 29, 40, 36, 44,
    30, 37, 46, 28, 41, 34, 43, 32, 39, 35
  ),
  Incremento = c(
    1.32, 1.16, 1.61, 1.42, 1.59,
    1.27, 1.35, 1.54, 1.43, 1.62,
    1.48, 1.72, 1.39, 1.82, 1.61,
    1.53, 1.88, 1.67, 1.59, 1.76,
    1.57, 1.93, 1.81, 2.08, 1.69,
    1.84, 2.16, 1.73, 1.98, 1.88
  )
)

testigo <- subset(datos, Tratamiento == "Testigo")
dos_grupos <- droplevels(
  subset(datos, Tratamiento %in% c("Testigo", "Moderado"))
)

str(datos) # Estructura y tipo de cada variable

table(datos$Tratamiento) # Número de parcelas por tratamiento

# 4.3 Actividad A. Estadística descriptiva ----
# Función tapply aplica cada estadístico por tratamiento
tabla <- data.frame(
  n = tapply(datos$Incremento, datos$Tratamiento, length),
  Media = tapply(datos$Incremento, datos$Tratamiento, mean),
  Mediana = tapply(datos$Incremento, datos$Tratamiento, median),
  DE = tapply(datos$Incremento, datos$Tratamiento, sd),
  Varianza = tapply(datos$Incremento, datos$Tratamiento, var),
  Minimo = tapply(datos$Incremento, datos$Tratamiento, min),
  Maximo = tapply(datos$Incremento, datos$Tratamiento, max)
)
tabla$CV_pct <- 100 * tabla$DE / tabla$Media # CV (%)
round(tabla, 3)

# Respuestas:
# Mayor media: Moderado (1.867 m2 ha-1 año-1).
# Mayor dispersión absoluta: Moderado (DE = 0.180; varianza = 0.032;
#     intervalo de 1.57 a 2.16).
# Mayor dispersión relativa: Testigo (CV = 11.01 %). Su DE es similar a la
#     de los otros tratamientos, pero su media es la menor.
# La descripción no demuestra diferencias entre medias poblacionales porque
#     solo resume las 10 parcelas observadas en cada tratamiento. Las
#     diferencias entre medias muestrales pueden deberse a la variación
#     aleatoria del muestreo, y los intervalos de valores se superponen entre
#     tratamientos. Para inferir sobre las medias poblacionales se requiere
#     una prueba de hipótesis (t o ANOVA) que considere la variabilidad
#     dentro de los grupos y el tamaño de muestra.

# 4.4 Actividad B. Representación gráfica ----
# Figura 1. Cajas y puntos individuales por tratamiento

op <- par(no.readonly = TRUE)

# Márgenes: inferior, izquierdo, superior y derecho
par(mar = c(5, 7, 3, 2))

boxplot(
  Incremento ~ Tratamiento,
  data = datos,
  col = c("#D9D9D9", "#A6CEE3", "#B2DF8A"),
  xlab = "Tratamiento",
  ylab = expression(
    "Incremento de área basal (" *
      plain(m)^2 ~ plain(ha)^{-1} ~ "año"^{-1} * ")"
  ),
  outline = FALSE
)

set.seed(123)

stripchart(
  Incremento ~ Tratamiento,
  data = datos,
  vertical = TRUE,
  method = "jitter",
  jitter = 0.10,
  pch = 16,
  col = "#333333",
  add = TRUE
)

# Restaurar la configuración
par(op)

# Figura 2. Dispersión en el testigo con recta ajustada
testigo <- subset(datos, Tratamiento == "Testigo")

modelo_reg <- lm(Incremento ~ Area_basal_inicial, data = testigo)

plot(
  testigo$Area_basal_inicial, testigo$Incremento,
  pch = 16, col = "#2166AC",
  xlab = "Área basal inicial (m² ha⁻¹)",
  ylab = "Incremento de área basal (m² ha⁻¹ año⁻¹)"
)
abline(modelo_reg, col = "#B2182B", lwd = 2)

# Descripción de la Figura 1:
# Medianas: aumentan del testigo (1.425) al aclareo ligero (1.64) y al
#     moderado (1.86).
# Dispersión: el moderado presenta la mayor dispersión absoluta (intervalo
#     de 1.57 a 2.16; DE = 0.180); las cajas tienen amplitudes similares
#     (0.27, 0.23 y 0.25).
# Superposición: los intervalos de valores se superponen entre tratamientos
#     adyacentes (testigo y ligero de 1.39 a 1.62; ligero y moderado de
#     1.57 a 1.88), e incluso entre testigo y moderado (1.57 a 1.62).
# Valores extremos: no se observan; todas las parcelas quedan dentro de los
#     bigotes, cuyos extremos coinciden con el mínimo y el máximo de cada
#     tratamiento.
# Estas observaciones son descriptivas y no demuestran diferencias entre
#     medias poblacionales.

# Descripción de la Figura 2:
# Dirección: positiva; a mayor área basal inicial, mayor incremento anual.
# Forma: aproximadamente lineal, sin curvatura evidente en el intervalo
#     observado (26 a 43 m2 ha-1).
# Dispersión: los puntos se distribuyen a ambos lados de la recta, con
#     desviaciones de hasta 0.17 m2 ha-1 año-1. La parcela P06 (35; 1.27)
#     es la más alejada, por debajo de la recta.

# 4.5 Actividad C. Correlación de Pearson ----
# Se utiliza solamente el testigo para estudiar la relación dentro de una
# condición de manejo. Combinar tratamientos respondería a una pregunta
# distinta y podría mezclar asociación con diferencias de manejo.

# Hipótesis:
# H0: rho = 0 - No existe una correlación lineal estadísticamente significativa
#     entre el área basal inicial y el incremento en las parcelas testigo.
# H1: rho != 0 - Existe una correlación lineal estadísticamente significativa
#     entre el área basal inicial y el incremento en las parcelas testigo.

resultado_cor <- cor.test(
  testigo$Area_basal_inicial, testigo$Incremento,
  method = "pearson", alternative = "two.sided"
)
resultado_cor

# Resultados: r = 0.795; IC 95 % = [0.332, 0.949]; t = 3.710; gl = 8;
#     p = 0.0060.
# Decisión: p < 0.05, se rechaza H0. Se encontró una correlación lineal
#     estadísticamente significativa entre el área basal inicial y el
#     incremento en las parcelas testigo.
# Dirección: positiva; las parcelas con mayor área basal inicial tienden a
#     presentar mayor incremento anual.
# Intensidad: fuerte (r = 0.795). El intervalo de confianza es amplio
#     (0.332 a 0.949) por el tamaño de muestra (n = 10); la intensidad
#     poblacional podría ir de moderada a muy fuerte, aunque el intervalo
#     no incluye el cero.
# La asociación no demuestra causalidad porque el área basal inicial no se
#     manipuló experimentalmente; solo se observó. Ambas variables podrían
#     depender de un tercer factor no medido, como la calidad de sitio, la
#     edad del rodal o la densidad. La correlación solo mide la intensidad
#     y dirección de una asociación lineal, no la existencia ni el sentido
#     de un efecto.

# 4.6 Actividad D. Regresión lineal simple ----
# Modelo: Incremento_i = B0 + B1 * AreaBasalInicial_i + E_i (testigo)
# Respuesta: Incremento (m2 ha-1 año-1); predictor: Area_basal_inicial (m2 ha-1)
modelo_reg <- lm(Incremento ~ Area_basal_inicial, data = testigo)
summary(modelo_reg)

confint(modelo_reg)

# Estimación del incremento medio para 36 m2 ha-1
predict(
  modelo_reg,
  newdata = data.frame(Area_basal_inicial = 36),
  interval = "confidence", level = 0.95
)

# Respuesta: Incremento; predictor: Area_basal_inicial.
# Ecuación estimada: Incremento = 0.675 + 0.02198 * AreaBasalInicial
# Pendiente: por cada 1 m2 ha-1 adicional de área basal inicial, el
#     incremento medio estimado aumenta 0.022 m2 ha-1 año-1 (t = 3.710;
#     gl = 8; p = 0.0060; IC 95 % = [0.008, 0.036]). Como p < 0.05,
#     se rechaza H0: B1 = 0.
# R2 = 0.6325: el modelo explica aproximadamente 63.2 % de la variabilidad
#     muestral del incremento en el testigo; 36.8 % queda sin explicar.
#     El R2, por sí solo, no garantiza un ajuste adecuado.
# Estimación para 36 m2 ha-1: 1.466 m2 ha-1 año-1 (IC 95 % = [1.389, 1.543]).
#     El intervalo corresponde a la respuesta media, no a una parcela
#     individual. El valor 36 está dentro del intervalo observado (26 a 43).
# Intercepto (0.675): es la respuesta del modelo cuando el área basal
#     inicial vale cero. Esa condición queda fuera del intervalo observado
#     (26 a 43 m2 ha-1) y carece de sentido forestal, porque una parcela sin
#     área basal no puede generar incremento de área basal. El intercepto
#     solo fija la posición de la recta; no describe una condición observada.
# Extrapolación: la relación lineal solo se verificó entre 26 y 43 m2 ha-1.
#     Fuera de ese intervalo no hay datos que respalden que la relación siga
#     siendo lineal; podría cambiar de forma (saturación, competencia) y la
#     incertidumbre de la estimación aumenta al alejarse de la media del
#     predictor (34.4 m2 ha-1).

# 4.7 Actividad E. Comparación de dos muestras ----
# Comparación especificada antes de examinar los datos; se presenta con
# fines didácticos junto con el ANOVA.
# Hipótesis:
# H0:  - No existe una diferencia estadísticamente significativa en el
#     incremento medio entre el testigo y el aclareo moderado.
# H1: - Existe una diferencia estadísticamente significativa en el
#     incremento medio entre el testigo y el aclareo moderado.

dos_grupos <- droplevels(
  subset(datos, Tratamiento %in% c("Testigo", "Moderado"))
)

resultado_t <- t.test(
  Incremento ~ Tratamiento, data = dos_grupos,
  alternative = "two.sided", var.equal = TRUE,
  conf.level = 0.95
)
resultado_t

# Medias: testigo = 1.431; moderado = 1.867 m2 ha-1 año-1.
# Orden de la resta: testigo - moderado. R resta en el orden de los niveles
#     del factor, y Testigo es el primer nivel.
# Diferencia (testigo - moderado) = -0.436 m2 ha-1 año-1;
#     IC 95 % = [-0.595, -0.277]. El signo negativo indica que el testigo
#     presenta menor incremento medio que el aclareo moderado.
# Estadístico: t = -5.771; gl = 18; p = 1.807e-05 (p < 0.001).
# Decisión: p < 0.05, se rechaza H0. Se encontraron diferencias
#     estadísticamente significativas en el incremento medio entre el
#     testigo y el aclareo moderado. El intervalo de confianza no incluye
#     el cero, lo que coincide con la decisión.

# 4.8 Actividad F. Comparación de tres muestras ----
# Hipótesis:
# H0: No existe una diferencia estadísticamente significativa
#     en el incremento medio entre tratamientos.
# H1: No todas las medias poblacionales son iguales.

modelo_anova <- aov(Incremento ~ Tratamiento, data = datos)
summary(modelo_anova)

# Resultados: F = 17.61; gl = 2 (tratamiento) y 27 (residuales);
#     p = 1.27e-05 (p < 0.001).
# Decisión: p < 0.05, se rechaza H0. Se encontraron diferencias
#     estadísticamente significativas en el incremento medio entre
#     tratamientos.
# Alcance de la prueba global: el ANOVA indica que al menos una media
#     poblacional difiere de las demás. No identifica qué pares de
#     tratamientos difieren ni demuestra que los tres sean distintos entre
#     sí. El orden de las medias muestrales (1.431 < 1.645 < 1.867) tampoco
#     establece diferencias significativas entre todos los pares. Para
#     identificarlos se requerirían comparaciones adicionales, que no se
#     solicitan en esta actividad.

# 4.9 Actividad G. Evaluación de supuestos y entrega ----
# Diagnóstico de la regresión
par(mfrow = c(1, 2))
plot(modelo_reg, which = 1)
plot(modelo_reg, which = 2)
par(mfrow = c(1, 1))

# Diagnóstico del ANOVA
par(mfrow = c(1, 2))
plot(modelo_anova, which = 1)
plot(modelo_anova, which = 2)
par(mfrow = c(1, 1))

# Evaluación de supuestos:
# Independencia: se sustenta en el diseño. Las 30 parcelas se asignaron
#     aleatoriamente a los tratamientos y cada fila es una unidad
#     experimental distinta; no se demuestra con un gráfico.
# Pearson: pares independientes (una parcela por par). La Figura 2 muestra
#     una relación aproximadamente lineal y sin valores extremos, compatible
#     con la normalidad bivariada que justifica la inferencia exacta.
# Regresión: los residuos frente a ajustados se distribuyen a ambos lados
#     de cero, sin curvatura ni forma de embudo; esto es compatible con
#     linealidad y varianza constante. En el gráfico Q-Q los puntos siguen
#     la recta, compatible con errores aproximadamente normales. La parcela
#     P06 presenta el mayor residuo estandarizado (-1.81), dentro de +/-2.
# Prueba t con varianza combinada y ANOVA: los tres agrupamientos de valores
#     ajustados corresponden a las medias de los grupos y no constituyen por
#     sí mismos una violación. Las columnas tienen dispersión similar
#     (DE = 0.158, 0.155 y 0.180), compatible con homogeneidad de varianzas.
#     En el gráfico Q-Q los puntos siguen la recta, compatible con
#     normalidad aproximada de los errores. Los mayores residuos
#     estandarizados (P21 = -1.91; P27 = 1.88) quedan dentro de +/-2.
# Con n = 10 por grupo, los gráficos tienen poca capacidad para detectar
#     desviaciones moderadas; la evaluación es aproximada.

