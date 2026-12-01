# Jop Rubén Escobedo Cruz
# Matrícula 1597754
# 18/08/2026

# Importar datos----
# Función read.csv importa datos de excel a R

IE <- read.csv("Datos/Crudos/vivero.csv", header = T)
IE$Tratamiento <- as.factor(IE$Tratamiento)

# Revisar ----
# Revisar solo una porción de datos
head(IE) # Primeras filas de la BD IE
tail(IE) # Últimas filas de la BD IE

# Graficar ----

hist(IE$IE,
     main = "",
     xlab = "Índice",
     ylab = "Frecuencia",
     ylim = c(0,12),
     col = "lightblue")

# Normalidad datos ----

shapiro.test(IE$IE)

mean(IE$IE)
sd(IE$IE)
var(IE$IE)
fivenum(IE$IE)

boxplot(IE$IE ~ IE$Tratamiento,
        col = "red",
        xlab = "Tratamientos",
        ylab = "Índice")

# Revisar homogeneidad de varianzas----
bartlett.test(IE$IE ~ IE$Tratamiento)


df_ctrl <- subset(IE, Tratamiento == "Ctrl")
df_fert <- subset(IE, Tratamiento == "Fert")

shapiro.test(df_ctrl$IE)
shapiro.test(df_fert$IE)

# qqplot para cada grupo de observaciones

qqnorm(df_ctrl$IE); qqline(df_ctrl$IE)
qqnorm(df_fert$IE); qqline(df_fert$IE)

# Se corrigió el texto de "Tramamientos" a "Tratamientos"
boxplot(IE$IE ~ IE$Tratamiento,
        col = c("tomato", "cornflowerblue"), # Colores distintos por grupo
        xlab = "Tratamientos",
        ylab = "Índice",
        main = "Índice por Tipo de Tratamiento")

# Grupo Control
qqnorm(df_ctrl$IE, main = "Q-Q Plot - Control")
qqline(df_ctrl$IE, col = "red")
# Grupo Fertilizante
qqnorm(df_fert$IE, main = "Q-Q Plot - Fertilizante")
qqline(df_fert$IE, col = "red")

t.test(IE$IE ~ IE$Tratamiento, var.equal = TRUE)
t.test(IE$IE ~ IE$Tratamiento, var.equal = TRUE, alternative = "less")
t.test(df_ctrl$IE , df_fert$IE)

# Ctrl vamos a asumir que es antes de fertilizar
# Fert asumimos un mes despues de fertilizar las mismas plantas

t.test(df_ctrl$IE, df_fert$IE, paired = TRUE)

# Prueba de una sola muestra

boxplot(IE$IE)
t.test(IE$IE, mu = 0.95)
t.test(IE$IE, mu = 0.85, alternative = "two.sided")

