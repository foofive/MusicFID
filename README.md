# Tu playlist no es un diagnóstico: qué revelan (y qué no) nuestros hábitos musicales sobre la salud mental

Proyecto del Equipo 4 (MusicFID) para la asignatura Fundamentos de Ingeniería de Datos del M.U. Ingeniería del Software - Cloud, Ingeniería de Datos y Gestión T.I.

Dataset utilizado: [Music & Mental Health Survey Results](https://www.kaggle.com/datasets/catherinerasgaitis/mxmh-survey-results).

## Estructura

- `src/study.Rmd`: notebook con el análisis completo.
- `src/study.html`: informe generado a partir del notebook.
- `src/scripts/`: funciones de R que usa el notebook.
- `data/inputs/mxmh_survey_results.csv`: datos originales.
- `data/outputs/musicmh_preprocesado.csv` y `data/outputs/musicmh_clusters.csv`: datos generados por el notebook.

## Cómo reproducirlo

Hace falta R 4.1 o superior, pandoc (incluido en RStudio) y el paquete `rmarkdown`. El notebook instala los demás paquetes que falten.

Abre `src/study.Rmd` y pulsa *Knit*, o ejecuta desde la raíz del proyecto:

```
Rscript -e "rmarkdown::render('src/study.Rmd')"
```

Tarda unos 6 minutos. Hay que mantener la estructura de carpetas, porque las rutas son relativas.
