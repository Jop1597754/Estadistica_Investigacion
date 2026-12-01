# Jop Rubén Escobedo Cruz
# Matrícula 1597754
# 08/09/2026

# Importar datos

datos <- read.csv("bosque.csv", header = T)

plot(datos$diametro, datos$altura,
     pch = 19, col = "red",
     xlab = "Variable independiente (dbh)",
     ylab = "Variable dependiente (h)")
# Prueba de normalidad y boxplot de las variables
shapiro.test(datos$diametro)
boxplot(datos$diametro)
hist(datos$diametro)

shapiro.test(datos$altura)
boxplot(datos$altura)
hist(datos$altura)

datos$dbh_log <- log10(datos$diametro)
datos$dbh_sqr <- sqrt(datos$diametro)

hist(datos$dbh_log)
shapiro.test(datos$dbh_log)
shapiro.test(datos$dbh_sqr)
hist(datos$dbh_sqr)


# Prueba de correlación paramétrica (Pearson)

cor.test(datos$diametro, datos$altura, method = "pearson")


# Regresión lineal simple: datos de géiser (22/09/2026) ----

geyser <- faithful

fivenum(geyser$eruptions)
fivenum(geyser$waiting)
mean(geyser$eruptions)
mean(geyser$waiting)

plot(geyser$waiting , geyser$eruptions,
     pch =19, col = "red",
     xlab = "Tiempo de espera (min)",
     ylab = "Erupcion (min)")

cor.test(geyser$eruptions, geyser$waiting)

lm(geyser$eruptions~ geyser$waiting)

g.lm <- lm(geyser$eruptions~geyser$waiting)
summary(g.lm)

plot(geyser$waiting , geyser$eruptions,
     pch =19, col = "orange",
     xlab = "Tiempo de espera (min)",
     ylab = "Erupcion (min)")
abline(g.lm,
       col ="red",
       lwd =2)
g.lm$coefficients
g.lm$residuals

anova(g.lm)

geyser$yp <- g.lm$fitted.values
geyser$res <- g.lm$residuals
sum(geyser$res)

geyser$modelo <- -1.874016 + 0.07563*geyser$waiting

tiem <- c(45, 55, 68)
-1.874016 + 0.07563*tiem

