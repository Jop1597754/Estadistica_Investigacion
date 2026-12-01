# Estadística en la investigación científica 2026

Repositorio del curso impartido por el Dr. Marco Aurelio González Tagle en el Doctorado en Ciencias con Orientación en Manejo de Recursos Naturales, Facultad de Ciencias Forestales de la Universidad Autónoma de Nuevo León (FCF-UANL). Semestre agosto–diciembre de 2026.

**Estudiante:** Jop Rubén Escobedo Cruz · Matrícula 1597754

## Objetivo y utilidad

Este repositorio reúne los scripts de R, la tarea y el laboratorio elaborados durante el curso. Documenta cada análisis para que otras personas revisen los procedimientos y reproduzcan los resultados con los datos incluidos. El historial de commits registra el avance del trabajo, y el repositorio sirve además como portafolio académico de programación y análisis estadístico.

## Estructura

- `Scripts/`: scripts de R numerados en orden cronológico.
- `Tareas/`: tarea en PDF.
- `Laboratorios/`: laboratorio en PDF.
- `Datos/` y archivos `.csv` de la raíz: datos que leen los scripts.

## Actividades del curso

1. **11/08/2026 · Clase: primer script en RStudio.** Creación del repositorio y del proyecto; objetos, vectores y operaciones básicas. Script: [`01_Primer_Script.R`](Scripts/01_Primer_Script.R).
2. **18/08/2026 · Clase: importación y revisión de datos.** Importación de `vivero.csv`, revisión con `head` y `tail`, histograma del índice (IE), estadística descriptiva, prueba de normalidad de Shapiro-Wilk, diagrama de caja por tratamiento y prueba de Bartlett. Script: [`02_Revisar_conjunto_datos.R`](Scripts/02_Revisar_conjunto_datos.R).
3. **01/09/2026 · Clase: prueba t.** Normalidad por grupo (Shapiro-Wilk y gráfico cuantil-cuantil) y prueba t para muestras independientes (bilateral y unilateral), muestras pareadas y una muestra. Continúa en el script 02.
4. **08/09/2026 · Clase: correlación.** Correlación de Pearson entre diámetro y altura (`bosque.csv`), con revisión de normalidad y transformaciones logarítmica y raíz cuadrada; correlación por rangos de Spearman y de Kendall. Scripts: [`03_Script_correlacion.R`](Scripts/03_Script_correlacion.R) y [`04_Correlacion.R`](Scripts/04_Correlacion.R).
5. **09/09/2026 · Tarea 1: Asignación 3, inferencias sobre una población.** Prueba t de una muestra: diámetro medio de un rodal contra 16.5 cm (ejercicio 3.1) y peso medio de costales contra 80 kg (ejercicio 3.2). PDF: [`Tarea_01.pdf`](Tareas/Tarea_01.pdf). Scripts: [`05_Tarea_01_ejercicio_3_1.R`](Scripts/05_Tarea_01_ejercicio_3_1.R) y [`05_Tarea_01_ejercicio_3_2.R`](Scripts/05_Tarea_01_ejercicio_3_2.R).
6. **17/09/2026 · Laboratorio 2: importar datos en RStudio.** Importación desde CSV, consola, URL, Dropbox y GitHub; selección por restricciones y submuestras; histogramas y gráficos de barras. PDF: [`Lab_02.pdf`](Laboratorios/Lab_02.pdf). Script: [`06_Lab_02.R`](Scripts/06_Lab_02.R).
7. **22/09/2026 · Clase: regresión lineal y ANOVA.** Regresión lineal simple con los datos del géiser (`faithful`) y predicción; análisis de varianza (ANOVA) de un factor del diámetro a la altura del pecho (DAP) por paraje, con comparaciones múltiples de Tukey. Scripts: [`03_Script_correlacion.R`](Scripts/03_Script_correlacion.R) (continuación) y [`07_Pruebas_Tukey.R`](Scripts/07_Pruebas_Tukey.R).
8. **Clase: regresión lineal simple (trigo y harina).** Cálculo manual de la pendiente, ajuste con `lm`, ANOVA de la regresión, residuales, valores ajustados y prueba de Breusch-Pagan. Script: [`08_Regresion_lineal.R`](Scripts/08_Regresion_lineal.R).
9. **Octubre de 2026 · Práctica de examen.** Guía de estudio de estadística paramétrica: correlación de Pearson, regresión lineal simple, prueba t para dos muestras y ANOVA de un factor. Script: [`09_Practica_examen.R`](Scripts/09_Practica_examen.R).
10. **27/10/2026 · Examen.** Estadística descriptiva, representación gráfica, correlación de Pearson, regresión lineal simple, comparación de dos y tres muestras (prueba t y ANOVA) y evaluación de supuestos. Script: [`10_Examen.R`](Scripts/10_Examen.R).

## Historial de contribuciones

![Gráfica de Insights → Contributors](contributors.png)