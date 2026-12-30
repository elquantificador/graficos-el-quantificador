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

Esta propuesta por sector queda pendiente; el gráfico 70 aborda la comparación con la ENEMDU descrita abajo.

## Comparación con empleo adecuado

El gráfico 70 compara el nivel de cinco series: personas con empleo registrado del REESS; personas ocupadas de la ENEMDU que aportan al IESS; una aproximación experimental de la ENEMDU a los conceptos del REESS; y las personas con empleo adecuado y en el sector formal según ENEMDU. REESS proviene de registros del IESS y ENEMDU de una encuesta de hogares; los grupos se pueden superponer y no deben sumarse. Los cambios mensuales de ENEMDU tienen incertidumbre muestral y el gráfico no presenta pruebas de significancia. El archivo procesado también conserva las plazas del REESS, aunque no se muestran en los gráficos.

El extracto `data/raw/enemdu/enemdu_mensual_aportes_iess_2025_2026.csv` contiene 22 totales mensuales por tipo de aporte. Se obtuvieron de los archivos mensuales de personas en la columna `url`, con EcuDataMCP Bogotá: agrupar por `condact` y `p61b1`, sumar `fexp` y conservar `condact` 1 a 6 (ocupados), sumando por separado `p61b1` 1 (IESS general), 2 (voluntario) y 3 (campesino). El gráfico suma los tres. Los microdatos crudos superan el tamaño necesario para esta pieza y no se versionan; en cada URL el miembro es `enemdu_persona_AAAA_MM.csv`. La agregación de abril de 2026 se contrastó con el archivo SPSS mensual local y dio los mismos totales. La ENEMDU registra aportes declarados en el momento de la encuesta; REESS utiliza registros administrativos mensuales, excluye afiliación voluntaria e incluye representantes de hogar del Seguro Social Campesino. Por esas diferencias, los totales no son equivalentes.

### Aproximación experimental a los conceptos del REESS

El extracto `data/raw/enemdu/enemdu_aportes_reess_ajuste_2025_2026.csv` contiene, para cada mes, la suma del factor `fexp` entre personas ocupadas (`condact` 1 a 6) que declaran aportar al IESS general (`p61b1` 1), y entre las que declaran aportar al Seguro Campesino (`p61b1` 3) y son identificadas como jefe de hogar en la encuesta (`p04` 1). Se obtuvo de las URL indicadas en el propio archivo con EcuDataMCP Bogotá: agrupar por `condact`, `p61b1` y `p04`, sumar `fexp` y contabilizar observaciones. El script suma los dos componentes. Se excluye el seguro voluntario (`p61b1` 2), que sí figura en la serie de aportes sin ajustar. La suma campesina de abril de 2026 se contrastó con el SPSS local: 141.107,2 personas ponderadas.

Esta serie es una aproximación experimental, no una réplica del REESS. Ser jefe de hogar en la encuesta no prueba que la persona sea el representante registrado del Seguro Campesino; a la inversa, el representante registrado puede no ser jefe del hogar encuestado. La ENEMDU usa la semana de referencia y los hogares encuestados; el REESS usa registros administrativos mensuales y puede tener una cobertura diferente, incluidos representantes campesinos no identificados como ocupados en la encuesta. No se armonizaron completamente pensiones, fechas de aporte o todas las categorías administrativas. Las diferencias residuales no deben atribuirse automáticamente al error de la encuesta o del registro. En octubre de 2026 se estiman 1.869.631,5 personas con aporte general y 183.941,9 jefes de hogar con aporte campesino: 2.053.573,4 en total, frente a 3.439.214 personas del REESS. La comparación es descriptiva, sin intervalos de confianza ni pruebas de significancia.

El extracto `data/raw/reess/reess_empleo_total_octubre_2026.csv` conserva la fila `Total Empleo registrado` del cuadro `Indicadores Laborales_Empleo_10_2026/1_1_5.csv`, del ZIP de tabulados enlazado arriba. El extracto `data/raw/reess/reess_plazas_total_octubre_2026.csv` contiene la fila `Total Plazas de empleo registrado` del cuadro homónimo de plazas. El archivo `data/raw/enemdu/202611_Tabulados_Mercado_Laboral_EXCEL.xlsx`, hoja `1. Poblaciones`, aporta las estimaciones nacionales de empleo adecuado y empleo total. La hoja `4. Sectorización del Empleo` aporta la proporción nacional en el sector formal; se multiplica por el empleo total para estimar el número de personas. La categoría se refiere al sector del establecimiento y no es sinónimo de afiliación individual al IESS. Aunque el tabulado ENEMDU llega a noviembre de 2026, el gráfico termina en octubre de 2026 para comparar el mismo periodo con REESS. El cambio se calcula como 100 × (valor del mes / valor de enero de 2025 − 1); usa la misma base para cada serie, no mide variación interanual.

Scripts: `scripts/data-cleaning/clean_reess_enemdu_crecimiento.R` y `scripts/plots/plot_70_reess_enemdu_crecimiento.R`.
