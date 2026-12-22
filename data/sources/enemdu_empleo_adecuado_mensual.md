# Empleo adecuado mensual, ENEMDU

El gráfico 64 compara la tasa nacional de empleo adecuado de cada mes de 2026 con la de 2021 a 2025. Es el gráfico 1 del artículo de El Quantificador sobre el regreso de las cifras del INEC en diciembre de 2026.

## Fuente y archivo

Instituto Nacional de Estadística y Censos (INEC), Encuesta Nacional de Empleo, Desempleo y Subempleo (ENEMDU), tabulados de mercado laboral de noviembre de 2026, publicados el 20 de diciembre de 2026. El portal de resultados es <https://www.ecuadorencifras.gob.ec/enemdu-2026/>.

El archivo utilizado es `data/raw/enemdu/202611_Tabulados_Mercado_Laboral_EXCEL.xlsx`. El script lee la hoja `2. Tasas`: la columna 2 es el periodo (por ejemplo, `nov-26`), la 3 el indicador y la 4 el total nacional.

## Cálculo

La tasa de empleo adecuado es el número de personas con empleo adecuado dividido para la población económicamente activa, por 100. Tiene empleo adecuado quien gana al menos el salario básico y trabaja 40 horas o más a la semana, o menos sin querer trabajar más. La serie empieza en enero de 2021, cuando la ENEMDU pasó a ser mensual.

El gráfico usa la tasa publicada, sin recalcularla. Por ejemplo, noviembre de 2026 da 41,3 % y octubre de 2026, 35,2 %, así que el cambio es de 6,1 puntos. De octubre a noviembre, los años de 2021 a 2025 cambiaron entre −1,6 y +1,8 puntos. La significancia del salto de 2026 sale del artículo, que aplica la prueba del documento de pruebas de significancia del INEC (2021): diferencia de 6,1 puntos para un error estándar de 2,6, es decir 2,4, por encima de 1,96.

## Reproducción

`scripts/data-cleaning/clean_enemdu_empleo_adecuado_mensual.R` guarda `data/processed/enemdu_empleo_adecuado_mensual.rds`. `scripts/plots/plot_64_enemdu_empleo_adecuado_noviembre.R` produce el PNG del gráfico 64.
