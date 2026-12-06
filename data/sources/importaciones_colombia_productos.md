# Importaciones desde Colombia por producto y precios al consumidor

Insumos del gráfico 63 (63_a y 63_b), que sigue al gráfico 61. El gráfico 61 muestra que las importaciones FOB desde Colombia cayeron 46,0% entre febrero y mayo de 2026, mientras rigió la tasa de seguridad. Este gráfico muestra qué productos de consumo se dejaron de comprar y cómo variaron sus precios en el IPC en esos mismos meses.

La comparación es descriptiva. El IPC mide el precio de cada producto sin importar su origen, y los precios responden también a la producción nacional, a otros proveedores y al tipo de cambio de los demás países. Con estos datos no se puede atribuir un cambio de precio a la tasa.

## Importaciones por subpartida

### Fuente

Banco Central del Ecuador (BCE), sistema Síntesis, reporte «07. Export. o Import. por País y Subpartida» (SAP BusinessObjects). Consulta del 6 de diciembre de 2026, con datos hasta septiembre de 2026. Punto de entrada público:

<https://sintesis.bce.fin.ec/AccesoBO/genericOpenDocument.jsp?tipo=Tab&idObjeto=FrvlWGABHwkAHhkAAAAnMGD.AFBWrX1h>

Parámetros de la consulta:

| Parámetro | Valor |
|---|---|
| Tipo de transacción | Importaciones |
| País | Origen: Colombia |
| Acumulado | Anual, por meses seleccionados |
| Meses | Feb, Mar, Abr, May; luego Jun, Jul, Ago, Sep |
| Años | 2025 y 2026, una consulta por año |
| Unidad | Miles de USD FOB y toneladas métricas |
| Nivel | Subpartida NANDINA de 10 dígitos |

El reporte no se pudo exportar como archivo desde el visor. La tabla se copió del visor página por página y se unieron las cuatro consultas por código de subpartida. El visor falla después de la página 41 cuando se piden dos años juntos, por eso se consultó un año a la vez.

### Archivo

`data/raw/importaciones_colombia_productos/bce_importaciones_colombia_subpartida_2025_2026.csv`

Separador `;`, punto decimal, UTF-8. Una fila por subpartida:

| Columna | Contenido |
|---|---|
| `codigo_subpartida` | Código NANDINA de 10 dígitos, o `RESTO` |
| `subpartida` | Descripción del BCE, tal como aparece en el reporte |
| `tm_feb_may_2025`, `fob_feb_may_2025` | Toneladas y miles de USD FOB, febrero a mayo de 2025 |
| `tm_feb_may_2026`, `fob_feb_may_2026` | Lo mismo, febrero a mayo de 2026 |
| `tm_jun_sep_2025`, `fob_jun_sep_2025` | Lo mismo, junio a septiembre de 2025 |
| `tm_jun_sep_2026`, `fob_jun_sep_2026` | Lo mismo, junio a septiembre de 2026 |

Una celda vacía significa que el reporte no registra importaciones de esa subpartida en ese período.

El archivo tiene 725 subpartidas con al menos USD 100 mil FOB en alguno de los cuatro períodos. Las otras 2.453 subpartidas se suman en la fila `RESTO`. Así, cada columna suma el total del reporte:

| Período | Total, miles de USD FOB | BCEData, grupo 87 |
|---|---:|---:|
| Feb-may 2025 | 588.871,4 | 588.870,1 |
| Feb-may 2026 | 318.074,6 | 318.076,6 |
| Jun-sep 2025 | 643.132,5 | 643.133,4 |
| Jun-sep 2026 | 556.035,5 | 556.034,4 |

La columna BCEData suma los meses de `data/raw/importaciones_colombia/bce_colombia_importaciones_mensuales_2024_2026.csv`, la serie del gráfico 61. Las diferencias son de USD 2 mil o menos (menos de 0,001%) y vienen de redondear cada subpartida a un decimal.

### Cuidados

- **Cambios de código en 2026.** Algunas subpartidas se abrieron en 2026 en códigos nuevos (por ejemplo, 2309109000 pasó a 2309109010 y 2309109090; 3902100000 a 3902100090; 3904102000 a 3904102090). Una subpartida que aparece en cero en 2026 puede haber cambiado de código. Para comparar esos productos, suma los códigos a 4 o 6 dígitos. Los 10 productos del gráfico no tienen ese problema: sus códigos son los mismos en ambos años.
- **Electricidad.** La subpartida 2716000000, energía eléctrica, tuvo la mayor caída en dólares (de USD 16,0 millones a USD 0,3 millones) y luego subió a USD 61,0 millones entre junio y septiembre de 2026. No es un bien de consumo de los hogares ni tiene un producto en el IPC, y sus cambios dependen de la oferta eléctrica de Colombia. El script la separa en los totales.
- **Detalle del visor.** Dos descripciones traen el carácter `¬` del original («cruza¬do», «electromagné¬tico s»). Se conserva en el crudo y el script de limpieza lo quita.

## Precios al consumidor

INEC, índice de precios al consumidor (IPC) nacional, base 2014 = 100, índices por producto de enero de 2015 a junio de 2026. Es el archivo `data/raw/ipc_inec_2026_06/indices/ipc_ind_nac_reg_ciud_06_2026/1. NACIONAL.csv`, que ya estaba en el repositorio (ver la fila de `ipc_inec_2026_06/` en `data/sources/README.md`). Desde julio de 2026 el INEC publica el IPC con base nueva, por eso la comparación usa febrero a mayo, que la base 2014 cubre en ambos años.

La variación de precio de cada producto es el promedio del índice de febrero a mayo de 2026 dividido para el promedio de febrero a mayo de 2025, menos 1. Por ejemplo, el índice del azúcar promedió 8,2% menos en 2026 que en 2025, y el IPC general 2,1% más.

## Correspondencia entre subpartidas e IPC

El script `scripts/data-cleaning/clean_bce_importaciones_colombia_productos.R` define la correspondencia. Son los 10 productos de consumo con mayor caída en dólares entre febrero y mayo que tienen un producto equivalente en el IPC.

| Producto | Subpartidas NANDINA | Producto del IPC (código CCIF) |
|---|---|---|
| Azúcar | 1701999090 | Azúcar (01181091) |
| Baterías para vehículos | 8507100000 | Batería (07211244) |
| Toallas sanitarias | 9619001010 | Toallas sanitarias (12131342) |
| Cerveza | 2203000000 | Cerveza envasada (02131118) |
| Caramelos y confites | 1704101000, 1704901000, 1704909000 | Caramelos (01182093) |
| Refrigeradoras | 8418102000, 8418103000, 8418109000 | Refrigeradora (05311186) |
| Motocicletas | 8711200099 | Motocicleta (07121242) |
| Pasta dental | 3306100000 | Pasta dental (12131340) |
| Galletas | 1905310000, 1905320000, 1905901000 | Galletas (01115010) |
| Lavadoras | 8450200000 | Lavadora y secadora de ropa (05311187) |

Quedaron fuera productos con caídas grandes que no son de consumo de los hogares, como cables eléctricos (8544), plaguicidas (3808), atún para las enlatadoras (0303) y tensoactivos industriales (3402).

## Reproducir

```powershell
Rscript scripts/data-cleaning/clean_bce_importaciones_colombia_productos.R
Rscript scripts/plots/plot_63_a_bce_importaciones_colombia_productos.R
Rscript scripts/plots/plot_63_b_inec_ipc_productos_colombia.R
```
