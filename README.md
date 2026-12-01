# Articulo_regresion

Trabajo de aplicación — Análisis de Regresión, UNAL Medellín (2026-2S).

**Artículo base:** Delahoz-Dominguez, E., Zuluaga-Ortiz, R. y García-Yerena, C. (2025). *Evaluación predictiva de las habilidades en razonamiento cuantitativo en ingeniería*. magis, Revista Internacional de Investigación en Educación, 18, 1-16. https://doi.org/10.11144/Javeriana.m18.ehrc

**Datos:** Delahoz-Dominguez, E., Zuluaga, R. y Fontalvo-Herrera, T. (2020). *Dataset of academic performance evolution for engineering students*. Data in Brief, 30, 105537. Mendeley Data, https://doi.org/10.17632/83tcx8psxv.1 (licencia CC BY 4.0).

## Archivos

| Archivo | Contenido |
|---|---|
| `datos.xlsx` | Base completa: 12 411 estudiantes de ingeniería, 44 variables (se quitó una columna vacía del archivo original). |
| `anal_descrip.R` | Análisis descriptivo de la base. |
| `mod_lin.R` | Réplica del modelo del artículo (random forest, 400 árboles, profundidad 5): importancia de variables (Tabla 6), validación cruzada de 10 pliegues (Tabla 7) y efectos parciales (Figura 1). Incluye el modelo lineal con los mismos predictores como comparación. |

Los scripts leen `datos.xlsx` directamente desde este repositorio.

## Variables del modelo

| Variable | Descripción |
|---|---|
| `QR_PRO` | Razonamiento cuantitativo, Saber Pro (respuesta, 1–100) |
| `MAT_S11` | Matemáticas, Saber 11 |
| `CR_S11` | Lectura crítica, Saber 11 ("LC" en el artículo) |
| `CC_S11` | Sociales y ciudadanas, Saber 11 ("CS" en el artículo) |
| `BIO_S11` | Biología, Saber 11 |
| `ENG_S11` | Inglés, Saber 11 ("ING" en el artículo) |
