# Pirámide de población, estimaciones y proyecciones del INEC

El gráfico 74, `74_piramide-poblacion-ecuador.png` compara la estructura por sexo y edad de la población ecuatoriana en 2022 y en 2050, a partir de las estimaciones y proyecciones de población del INEC.

## Fuente y archivo

Instituto Nacional de Estadística y Censos (INEC), [Estimaciones y Proyecciones de Población, revisión 2024](https://www.ecuadorencifras.gob.ec/estimaciones-y-proyecciones-de-poblacion-revision-2024/). El archivo utilizado es `data/raw/inec/tabul_nac_edad_sim_1950-2050.xlsx`, hojas `población_hombres` y `población_mujeres`, rango `B18:CY118` en ambas (edad simple de 0 a 100 años en filas, años 1950 a 2050 en columnas). Es el mismo archivo del gráfico 34 (ver `inec_proyecciones_edades.md`).

## Cálculo

Para 2022 y 2050, las edades simples se agrupan en tramos de 5 años (0 a 4, 5 a 9, y así hasta 90 a 94); el último tramo reúne de 95 a 100 años. La barra de cada sexo y tramo es su población dividida por la población total de ambos sexos en ese año. Por ejemplo, si un tramo de mujeres suma 40 personas de un total de 1.000, su barra mide 4%. Las barras de hombres y mujeres de un mismo año suman 100%.

Las cifras del texto salen de los mismos datos. Los adultos mayores son la suma de los tramos desde 65 años; los niños, la de los tramos de 0 a 4, 5 a 9 y 10 a 14. En 2050 son 3,73 y 3,65 millones; en 2022, 1,37 y 4,65 millones. En la serie 1950 a 2050 del INEC, 2050 es el primer año en que los adultos mayores superan a los niños. Las cifras de 2050 son proyecciones basadas en supuestos demográficos, no conteos observados.

La descripción usa tres cálculos más con el mismo archivo. Las personas de 80 años y más son 301.639 en 2022 y 1.120.751 en 2050 (3,7 veces), y en 2050 el 57,3% son mujeres. Por cada persona de 65 años y más hay 8,5 personas de 15 a 64 años en 2022 y 3,7 en 2050.

Comprobación: la presentación del INEC de la revisión 2024 da 17.715.301 habitantes en 2022 y 21.141.923 en 2050, y 102,25 personas de 65 años y más por cada 100 menores de 15 años en 2050. El archivo da los mismos valores (https://www.ecuadorencifras.gob.ec/documentos/web-inec/Poblacion_y_Demografia/Proyecciones_Poblacionales/censo_2022/revision_2024_areas/Presentacion_EPPv2.pdf).

## Relación con el artículo

El gráfico acompaña el artículo Demographic Shifts and Aging in the Middle of the World: Health Challenges and Policy Opportunities in Ecuador (The Gerontologist, 2025, doi 10.1093/geront/gnaf176), cuyas figuras demográficas citan las proyecciones del INEC (2024). El artículo menciona 7,84% de población de 65 años y más en 2022; la revisión 2024 del INEC da 7,75%, que es la cifra que usa el gráfico.

## Reproducción

`scripts/data-cleaning/clean_inec_piramide_poblacion.R` guarda `data/processed/inec_piramide_poblacion.rds`. `scripts/plots/plot_74_inec_piramide_poblacion.R` genera el PNG.
