# Desigualdades de género en el mercado laboral: Gran Córdoba y total del país

Trabajo práctico final del **Curso ASET 2026 – Programación y visualización de estadísticas laborales**.

Autora: Micaela de Hernández

## Ver el trabajo

- 📄 **Informe:** https://micadehernandez.github.io/TP-final-ASET/informe.html
- 📊 **Dashboard:** https://micadehernandez.github.io/TP-final-ASET/dashboard.html

## De qué trata

El trabajo analiza las desigualdades de género en el mercado laboral a partir de la **Encuesta Permanente de Hogares (EPH-INDEC), 1er trimestre de 2026**, comparando el total de los aglomerados urbanos del país con el aglomerado **Gran Córdoba**.

Se analizan:

- la cantidad de casos de la encuesta por sexo y rango etario;
- las tasas de actividad, empleo, desempleo y subocupación por sexo;
- la **informalidad laboral** (variable dummy `Informales`) por sexo, rango etario y rama de actividad;
- la segregación ocupacional (ramas de actividad, calificación y jerarquía del puesto);
- las brechas de ingresos laborales y la recepción de transferencias del Estado.

**Variable de informalidad:** aplica a la población **asalariada ocupada**. Se considera informal a quien no tiene descuento jubilatorio en su ocupación principal (`PP07H == 2`).

## Estructura del repositorio

| Archivo / carpeta | Contenido |
|---|---|
| `bases/` | Bases individuales de la EPH (`usu_individual_*.xlsx`) |
| `procesamiento.R` | Script de procesamiento: carga, transformación, guardado y log |
| `resultados/` | Tablas en `.csv`, gráficos en `resultados/graficos/` y `log_ejecuciones.csv` |
| `informe.Rmd` / `informe.html` | Informe en R Markdown con el análisis y los gráficos (ggplot) |
| `dashboard.Rmd` / `dashboard.html` | Dashboard hecho con `flexdashboard` |

## Cómo correrlo

1. Abrir `TP-final-ASET.Rproj` en RStudio.
2. Instalar los paquetes necesarios (una sola vez):

   ```r
   install.packages(c("tidyverse", "eph", "readxl", "rmarkdown", "flexdashboard", "DT"))
   ```

3. Correr `procesamiento.R` (botón **Source**). El script:
   - lee **todas** las bases `usu_individual_*.xlsx` que haya en `bases/` (si se agrega otro trimestre, se carga automáticamente);
   - crea las variables (sexo, rango etario, informalidad, ingreso por hora, transferencias, ramas, calificación y jerarquía);
   - calcula las tablas y los gráficos;
   - guarda las tablas (`.csv`) y los gráficos (`.png`) en `resultados/`;
   - agrega una fila a `resultados/log_ejecuciones.csv` con la fecha, las bases leídas y la cantidad de casos, para registrar cada vez que se corre.
4. Abrir `informe.Rmd` y apretar **Knit** para generar el informe. El informe corre el script al comenzar.
5. Abrir `dashboard.Rmd` y apretar **Knit** para generar el dashboard. El dashboard usa las tablas de `resultados/`.

## Fuente

Instituto Nacional de Estadística y Censos (INDEC). Encuesta Permanente de Hogares, base de microdatos individual, primer trimestre de 2026, y *Diseño de registros y estructura para las bases preliminares Hogar y Personas* (agosto de 2026).
