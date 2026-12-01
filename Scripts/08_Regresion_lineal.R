# Jop Rubén Escobedo Cruz
# Matrícula 1597754
# Regresión lineal simple

datos <- data.frame(
  Produccion_trigo = c(30, 28, 32, 25, 25, 25, 22, 24, 35, 40),
  Precio_harina    = c(25, 30, 27, 40, 42, 40, 50, 45, 30, 25)
)

cor.test(datos$Produccion_trigo, datos$Precio_harina)

plot(datos$Produccion_trigo, datos$Precio_harina)
# sumatoria de xi*yi
sum_xi_yi <- sum(datos$Produccion_trigo*datos$Precio_harina)
n <- length(datos$Produccion_trigo)
mean_x <- mean(datos$Produccion_trigo)
mean_y <- mean(datos$Precio_harina)
# sum de xi al cuadrado
sumxi2 <- sum(datos$Produccion_trigo^2)

b1 <- (sum_xi_yi - n * mean_x*mean_y)/ (sumxi2-n*mean_x^2)
b1


fit.lm <- lm(datos$Produccion_trigo ~ datos$Precio_harina)
summary(fit.lm)


anova(fit.lm)
# Residuales en el modelo lineal fit.lm
fit.lm$residuals
# Valores ajustados (y prima) en el modelo lineal
fit.lm$fitted.values

# Graficade y-prima vs residuales
plot(fit.lm$fitted.values, fit.lm$residuals)


library("lmtest")
# Datos
x <- c(30,28,32,25,25,25,22,24,35,40)
y <- c(25,30,27,40,42,40,50,45,30,25)

# Modelo
m <- lm(y ~ x)

# Breusch–Pagan (varianza ~ x)
bptest(fit.lm)



# Agregar una columa con la recta usando bo y b1
datos$recta <- 74.116 - 1.3537*datos$Produccion_trigo
datos$residuales <- datos$Precio_harina - datos$recta
datos



plot(datos$Produccion_trigo, datos$Precio_harina, 
     col = "indianred",
     xlab = "Producción trigo( Ton /ha)",
     ylab = "Precio harina (Euros)",
     pch = 19,
     cex = 1.2)
abline(fit.lm, col = "blue")

