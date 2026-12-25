# Carrusel 65: regalos de Navidad

Tres fuentes alimentan el carrusel de Navidad del 25 de diciembre de 2026.

## 65_b: importaciones de juguetes por mes (SENAE)

- **Fuente:** Servicio Nacional de Aduana del Ecuador (SENAE), datos abiertos de
  declaraciones aduaneras de importación, régimen general:
  <https://www.datosabiertos.gob.ec/dataset/datos-de-declaraciones-aduaneras-de-importacion-regimen-general>.
- **Archivos locales (no versionados, unos 1,3 GB):**
  `data/raw/senae_importaciones/senae_importacion_general_enero_junio_2023.csv`,
  `..._julio_diciembre_2023.csv`, `..._enero_junio_2024.csv`,
  `..._julio_diciembre_2024.csv` y `..._ene_dic_2025.csv`. Bajados el 13 de
  diciembre de 2026.
- **Formato:** texto separado por barras (`|`), UTF-8, punto decimal. Una fila
  por línea de declaración con salida autorizada.
- **Filtro:** `SUBPARTIDA` que empieza por `9503` (triciclos, patinetes,
  muñecas, trenes eléctricos, modelos a escala, rompecabezas y demás juguetes)
  y `REGIMEN` 10 (importación a consumo). El mes es el de `FEC_INGRESO`. El
  valor es `FOB` en dólares. China es `PAIS_ORIGEN` igual a `CN-CHINA`.
- **Resultado:** en 2025 entraron juguetes por 73,7 millones de dólares FOB; el
  76% vino de China. Entre julio y noviembre llegó el 62% del año (68% en 2023
  y 2024).
- **Nota:** UN Comtrade solo tiene datos mensuales de Ecuador para 2024, por eso
  se usan las declaraciones del SENAE. El régimen simplificado (courier 4x4) no
  se incluye: su país de origen suele ser el de envío, no el de fabricación.

## 65_c: precio de los juguetes (INEC)

- **Fuente:** INEC, Índice de Precios al Consumidor, series empalmadas de enero
  de 2005 a junio de 2026, base julio 2025 a junio 2026 = 100.
- **Archivo:** `data/raw/ipc_inec_2026_10/empalmadas_2005_2026_06/indice_nacional.csv`
  (ya versionado para el carrusel 60).
- **Series:** `CCIF` `Total` (IPC general) y `0921` (juegos y juguetes). Cada
  serie se cambia de base a diciembre de 2014 = 100.
- **Corte:** junio de 2026. Desde julio de 2026 la base nueva amplía la clase
  0921 con consolas y videojuegos; su índice pasa de 98,7 en junio a 88,0 en
  julio, así que no se une con la serie empalmada.

## 65_a: ventas del comercio (SRI), portada

- **Fuente:** Servicio de Rentas Internas (SRI), conjuntos «Ventas_Compras» de
  2019 a 2025 en <https://www.datosabiertos.gob.ec/organization/sri>.
- **Archivos locales (no versionados, unos 37 MB):**
  `data/raw/sri_ventas/sri_ventas_2019.csv` a `sri_ventas_2025.csv`. Bajados el
  13 de diciembre de 2026, uno por uno: el servidor del SRI corta las descargas
  en paralelo.
- **Formato:** de 2019 a 2024, separados por barras y en Latin-1; 2025,
  separado por comas y en UTF-8. Todos con coma decimal.
- **Filtro:** `CODIGO_SECTOR_N1 == "G"` (comercio al por mayor y al por menor;
  reparación de vehículos). Se suma `TOTAL_VENTAS` (ventas netas sin IVA más
  exportaciones) de todas las provincias y cantones.
- **Resultado:** diciembre fue el mes con más ventas en los siete años. En
  diciembre de 2025 el comercio vendió 13.534 millones de dólares, 37% más que
  su promedio mensual del año.
- **Nota:** la sección G mezcla comercio minorista y mayorista; la tarifa del
  IVA cambió en abril de 2024, pero la serie es de ventas netas sin IVA.
