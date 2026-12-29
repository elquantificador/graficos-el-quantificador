# REESS: publicación de octubre de 2026

## Fuente

- Instituto Nacional de Estadística y Censos (INEC), Registro Estadístico de Empleo en la Seguridad Social (REESS), publicación del 29 de diciembre de 2026.
- [Página de resultados y archivos](https://www.ecuadorencifras.gob.ec/registro-empleo-seguridad-social/).
- [Presentación de resultados, octubre de 2026](https://www.ecuadorencifras.gob.ec/documentos/web-inec/Estadisticas_Economicas/Estadistica_empleo_seguridad_social/2026/octubre/10_2026_REESS_Presentacion_Resultados.pdf).
- [Tabulados en CSV](https://www.ecuadorencifras.gob.ec/documentos/web-inec/Estadisticas_Economicas/Estadistica_empleo_seguridad_social/2026/octubre/10_2026_REESS_Tabulados_CSV.zip). El archivo de empleo `Indicadores Laborales_Empleo_10_2026/1_1_5.csv` contiene el cuadro por sector de afiliación; `Índice.csv` describe los cuadros disponibles.

## Propuesta de visualización

**Pregunta:** ¿Cómo cambió el empleo registrado en cada sector de afiliación entre octubre de 2025 y octubre de 2026?

Un gráfico de barras divergentes puede mostrar el cambio neto de personas registradas por sector. Las cifras de la página 17 de la presentación permiten comprobar el cálculo:

| Sector de afiliación | Octubre 2025 | Octubre 2026 | Cambio neto |
|---|---:|---:|---:|
| Privado | 2.304.186 | 2.369.969 | +65.783 |
| Público | 648.490 | 648.034 | -456 |
| Doméstico | 64.014 | 61.512 | -2.502 |
| Seguro Social Campesino | 359.326 | 359.699 | +373 |
| Total | 3.376.016 | 3.439.214 | +63.198 |

La diferencia por sector compara saldos; puede incluir cambios de sector de afiliación, por lo que no debe describirse como contratación o creación bruta de puestos. El REESS cuenta personas registradas en el IESS bajo las categorías incluidas en su metodología; no mide todo el empleo del país. El seguro campesino comprende representantes de hogar afiliados, según la metodología de la presentación.

El INEC clasifica enero-noviembre de 2025 como semidefinitivo y diciembre de 2025-octubre de 2026 como provisional. Ambos periodos pueden ser revisados. Antes de producir el gráfico, contrastar los valores y sus categorías con el cuadro CSV original y conservar un extracto pequeño en `data/raw/reess/` para reproducir el análisis.

Estado: investigación inicial; pendiente de extracción, scripts, gráfico y revisión visual.

## Comparación con empleo adecuado

El gráfico 70 compara la variación interanual del número de personas con empleo registrado con la del número estimado de personas con empleo adecuado. REESS proviene de registros del IESS y ENEMDU de una encuesta de hogares; los grupos se pueden superponer y no deben sumarse. Los cambios mensuales de ENEMDU tienen incertidumbre muestral y el gráfico no presenta pruebas de significancia.

El extracto `data/raw/reess/reess_empleo_total_octubre_2026.csv` conserva la fila `Total Empleo registrado` del cuadro `Indicadores Laborales_Empleo_10_2026/1_1_5.csv`, del ZIP de tabulados enlazado arriba, para enero de 2021 a octubre de 2026. El archivo `data/raw/enemdu/202611_Tabulados_Mercado_Laboral_EXCEL.xlsx`, hoja `1. Poblaciones`, aporta las estimaciones nacionales de empleo adecuado. El último mes común es octubre de 2026. Cada variación se calcula como 100 × (personas del mes / personas del mismo mes del año anterior − 1).

Scripts: `scripts/data-cleaning/clean_reess_enemdu_crecimiento.R` y `scripts/plots/plot_70_reess_enemdu_crecimiento.R`.
