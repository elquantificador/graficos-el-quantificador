# Exportaciones de 2025 por país de destino

El borrador `draft_exportaciones-destino-ecuador.png` muestra las exportaciones FOB de Ecuador de enero a diciembre de 2025 por país de destino y destaca los tres primeros. Autor: Moisés Francisco Guzmán Proaño.

## Fuente y archivo

Banco Central del Ecuador (BCE), Información Estadística Mensual, cuadro 3.1.4, «Exportaciones FOB mensuales por continente y país destino». El archivo utilizado es `data/raw/importaciones_colombia/IEM-314-e.xlsx`, del boletín 2094, que ya estaba en el repositorio y se describe en `importaciones_colombia.md`. Las columnas B a M contienen los doce meses de 2025.

## Indicador

Se suman los doce meses de cada país. El porcentaje divide esa suma para el «Total general» del mismo cuadro:

`Peso de los tres primeros = (6.831,0 + 6.411,6 + 5.988,1) / 37.152,0 × 100 = 51,8 %`.

Los tres son Estados Unidos, Panamá y China. El título redondea a 52 %.

## Notas

- El cuadro detalla 23 países y agrupa a los demás. «Resto de Europa» suma $3.274 millones y «Resto de Asia», $2.532 millones, más que los Países Bajos ($1.597 millones), que ocupan el cuarto lugar. Desde ese lugar, el orden solo vale entre los países que el BCE detalla. Los tres primeros no cambian, porque ningún grupo llega a $5.988 millones.
- Los grupos no aparecen en el gráfico, pero sí cuentan en el total.
- El BCE incluye las reexportaciones.
- El destino es el declarado al exportar y puede no ser el final.

## Reproducción

`scripts/data-cleaning/clean_bce_exportaciones_destino.R` guarda `data/processed/bce_exportaciones_destino.rds`. `scripts/plots/plot_bce_exportaciones_destino.R` genera el PNG.
