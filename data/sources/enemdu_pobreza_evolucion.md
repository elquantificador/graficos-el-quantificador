# Evolución de la pobreza por ingresos, ENEMDU

El borrador `draft_evolucion-pobreza-ecuador.png` muestra la pobreza por ingresos nacional de cada diciembre de 2007 a 2025 y la de junio de 2026, con su intervalo de confianza al 95 %. Corresponde a la fila 59 de la hoja Gráficos del pipeline.

## Fuente y archivo

Instituto Nacional de Estadística y Censos (INEC), Encuesta Nacional de Empleo, Desempleo y Subempleo (ENEMDU), tabulados de pobreza de junio de 2026. El portal es <https://www.ecuadorencifras.gob.ec/pobreza-por-ingresos/> y el archivo sale de <https://www.ecuadorencifras.gob.ec/documentos/web-inec/POBREZA/2026/Junio/tabulados_pobreza_jun_2026.zip>.

El archivo utilizado es `data/raw/enemdu/202606_Tabulados_Pobreza_EXCEL.xlsx`. La incidencia sale de la hoja `1.1.1.pobre_nacional` y los límites, de la hoja `1.3. Intervalos de confianza `.

## Indicador

Una persona es pobre por ingresos cuando el ingreso por persona de su hogar está por debajo de la línea de pobreza, que se actualiza con el índice de precios al consumidor. En junio de 2026 la línea fue de $92,82 al mes por persona. El gráfico usa las cifras publicadas, sin recalcularlas.

- De diciembre de 2007 (36,74 %) a diciembre de 2014 (22,49 %) la pobreza bajó 14,25 puntos.
- En junio de 2026 fue de 22,63 %, con un intervalo de 17,28 % a 27,97 %.

## Notas

- La serie usa los diciembres porque el INEC no publica el intervalo nacional de los junios de 2008 a 2013. Junio de 2026 es el único junio, por ser el último dato.
- En la hoja 1.3, diciembre de 2010 tiene cambiadas la incidencia (33,97) y el límite superior (32,76). La hoja 1.1.1 y el orden de los límites confirman que la incidencia es 32,76 %, con un intervalo de 31,56 % a 33,97 %.
- La nota del tabulado dice que el INEC recalculó los indicadores de septiembre de 2020 a mayo de 2021 por los cambios de la muestra, para mantener la comparación con los años anteriores.

## Reproducción

`scripts/data-cleaning/clean_enemdu_pobreza_evolucion.R` guarda `data/processed/enemdu_pobreza_evolucion.rds`. `scripts/plots/plot_enemdu_pobreza_evolucion.R` genera el PNG.
