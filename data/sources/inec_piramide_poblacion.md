# Pirámide de población, estimaciones y proyecciones del INEC

El gráfico 74, `74_piramide-poblacion-ecuador.png` compara la estructura por sexo y edad de la población ecuatoriana en 2022 y en 2050, a partir de las estimaciones y proyecciones de población del INEC.

## Fuente y archivo

Instituto Nacional de Estadística y Censos (INEC), [Estimaciones y Proyecciones de Población, revisión 2024](https://www.ecuadorencifras.gob.ec/estimaciones-y-proyecciones-de-poblacion-revision-2024/). El archivo utilizado es `data/raw/inec/tabul_nac_edad_sim_1950-2050.xlsx`, hojas `población_hombres` y `población_mujeres`, rango `B18:CY118` en ambas (edad simple de 0 a 100 años en filas, años 1950 a 2050 en columnas). Es el mismo archivo del gráfico 34 (ver `inec_proyecciones_edades.md`).

## Cálculo

Para 2022 y 2050, las edades simples se agrupan en tramos de 5 años (0 a 4, 5 a 9, y así hasta 90 a 94); el último tramo reúne de 95 a 100 años. La barra de cada sexo y tramo es su población dividida por la población total de ambos sexos en ese año. Por ejemplo, si un tramo de mujeres suma 40 personas de un total de 1.000, su barra mide 4%. Las barras de hombres y mujeres de un mismo año suman 100%.

El título usa la razón entre las personas de 15 a 64 años y las de 65 años y más. En 2050 son 13.764.337 y 3.729.816 (3,7); en 2022, 11.690.775 y 1.373.598 (8,5). Las cifras de 2050 son proyecciones basadas en supuestos demográficos, no conteos observados.

El texto usa dos cálculos más con el mismo archivo. Las personas de 40 años y más son el 32,0% de la población en 2022 y el 50,5% en 2050. Las de 80 años y más pasan de 301.639 a 1.120.751 (3,7 veces), y en 2050 el 57,3% son mujeres.

Comprobación: la presentación del INEC de la revisión 2024 da 17.715.301 habitantes en 2022 y 21.141.923 en 2050, y 102,25 personas de 65 años y más por cada 100 menores de 15 años en 2050. El archivo da los mismos valores (https://www.ecuadorencifras.gob.ec/documentos/web-inec/Poblacion_y_Demografia/Proyecciones_Poblacionales/censo_2022/revision_2024_areas/Presentacion_EPPv2.pdf).

## Relación con el artículo

El gráfico acompaña el artículo Demographic Shifts and Aging in the Middle of the World: Health Challenges and Policy Opportunities in Ecuador (The Gerontologist, 2025, doi 10.1093/geront/gnaf176), cuyas figuras demográficas citan las proyecciones del INEC (2024). El artículo menciona 7,84% de población de 65 años y más en 2022; la revisión 2024 del INEC da 7,75%, que es la que da el archivo del gráfico. Del artículo salen también las cifras de la publicación sobre el acceso a los beneficios del IESS (cerca del 38% de las personas en edad de trabajar) y sobre los cuidados (más del 75% lo dan familiares sin pago).

## Reproducción

`scripts/data-cleaning/clean_inec_piramide_poblacion.R` guarda `data/processed/inec_piramide_poblacion.rds`. `scripts/plots/plot_74_inec_piramide_poblacion.R` genera el PNG.
