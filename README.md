# Graficos - El Quantificador

Repositorio para la reproduccion y publicacion de los graficos de El Quantificador. Cada grafico tiene sus datos documentados, un script de limpieza y un script de visualizacion separados.

## Licencias

El repositorio usa un esquema de licencias separadas:

- **Codigo y scripts**: [MIT](LICENSE)
- **Graficos y tablas** (`outputs/figures/` y `outputs/tables/`, salvo nota en contrario): [CC BY-NC 4.0](LICENSE-images)
- **Datos de terceros** (`data/raw/`): conservan los terminos de su fuente ([aviso](DATA-NOTICE.md))
- **Logotipo y marca** (incluyendo `quantificador.png`): todos los derechos reservados

Las cifras y resultados pueden citarse libremente. Menciona a los autores y a El Quantificador (LIDE) y enlaza la publicacion original. Los usos comerciales de graficos o tablas requieren autorizacion previa: elquantificador@laboratoriolide.org. Ver tambien `CITATION.cff` y `CONTRIBUTING.md`.

## Estructura del proyecto

```
graficos-el-quantificador/
├── data/
│   ├── raw/
│   ├── processed/
│   └── sources/
├── outputs/
│   ├── figures/
│   ├── tables/
│   └── chart_catalog/
├── scripts/
│   ├── packages.R
│   ├── utils.R
│   ├── validate_chart_catalog.py
│   ├── templates/
│   ├── data-cleaning/
│   └── plots/
└── quantificador.png
```

## Catalogo de visualizaciones

El sitio de El Quantificador sincroniza `outputs/chart_catalog/chart_catalog.csv` para crear o actualizar paginas bajo `content/visualizaciones` y referenciar las imagenes publicadas.

- Las imagenes publicadas viven en `outputs/figures/`.
- `outputs/chart_catalog/chart_catalog.csv` es el unico catalogo de visualizaciones y se edita manualmente.
- Cada fila debe tener un `Chart ID` canonico y un `Status` explicito.
- La documentacion del catalogo vive en `outputs/chart_catalog/README.md`.
- Antes de commit o push, corre `python scripts/validate_chart_catalog.py`.

## Lifecycle de graficos

Estados permitidos en `Status`:

- `published`: grafico ya publicado y sincronizable al sitio.
- `draft`: grafico en preparacion, todavia no publico.
- `supplementary`: variante o pieza complementaria asociada a una principal.
- `archived`: pieza guardada para referencia, no destinada a publicacion actual.
- `hold`: idea o artefacto congelado temporalmente.

## Flujo recomendado para un grafico nuevo

1. Colocar datos crudos en `data/raw/[source]/`.
2. Crear `scripts/data-cleaning/clean_[source]_[topic].R`.
3. Crear `scripts/plots/plot_[viz_number]_[source]_[topic].R`.
4. Generar el `.png` en `outputs/figures/`.
5. Registrar o actualizar la fila en `outputs/chart_catalog/chart_catalog.csv`.
6. Validar con `python scripts/validate_chart_catalog.py`.
7. Actualizar `README.md`, `TODO.md` y `data/sources/README.md` cuando haga falta.

## Plantillas reutilizables

Hay esqueletos base para acelerar piezas nuevas en `scripts/templates/clean_template.R` y `scripts/templates/plot_template.R`.

## Graficos actuales

La lista completa y el estado de cada grafico estan en
`outputs/chart_catalog/chart_catalog.csv`. Solo las filas con `Status=published`
se sincronizan con el sitio de El Quantificador. Consulta el catalogo para conocer el numero de graficos publicados.

Los ultimos graficos y su estado son:

- `49_contribuciones-inflacion-ecuador.png`
- `50_mercado-laboral-pobreza-ecuador.png` (indicadores de mercado laboral y pobreza, ENEMDU 2026)
- `51_balance-energetico-ecuador.png` (balance de fuentes y destinos del BNEE de ARCONEL, agosto de 2025 a julio de 2026)
- `52_a_colada-hacer-comprar-ecuador.png` (costo por litro de colada morada hecha en casa y comprada en locales, octubre de 2026)
- `52_b_sipa-colada-difuntos-ecuador.png` (precio mayorista por libra de las frutas de la colada morada, septiembre y semana del 26 de octubre al 1 de noviembre de 2025, SIPA)
- `64_empleo-adecuado-noviembre-ecuador.png` (tasa nacional de empleo adecuado, 2021-2026; publicada en el sitio el 21 de diciembre de 2026, sin post de LinkedIn)

Otros gráficos publicados y en preparación:

Los archivos con los nombres anteriores de los gráficos de la refinería (`68_a`) y El Niño (`69_a`) se conservan para que sigan funcionando los enlaces existentes. El catálogo usa sus nuevos números, `67_a` y `68_a`.

- `55_gta-vi-horas-trabajo-ecuador.png` (horas equivalentes al precio de GTA VI, por provincia, ENEMDU anual 2025; publicado en LinkedIn)
- `56_a_homicidios-menores-ecuador.png` (víctimas menores de 18 años de muertes violentas intencionales, enero a septiembre, 2014 a 2026, MDI; autora: Odalis Clemente; publicado en LinkedIn el 21 de noviembre de 2026)
- `56_b_homicidios-menores-provincias-ecuador.png` (víctimas menores de 18 años por provincia, enero a septiembre, 2020 a 2026, MDI; autora: Odalis Clemente; publicado en LinkedIn el 21 de noviembre de 2026)
- `57_a_arroz-precios-piladoras-ecuador.png` (precios de compra de arroz en cáscara y de venta de arroz pilado en piladoras, grano largo, 2022 a octubre de 2026, SIPA, con franjas de El Niño, inundaciones y cierre de Colombia; carrusel del arroz; publicado en LinkedIn el 24 de noviembre de 2026)
- `57_b_arroz-incidencia-inflacion-ecuador.png` (incidencia de los diez productos con mayor aporte a la inflación mensual de octubre de 2026, IPC del INEC; carrusel del arroz; publicado en LinkedIn el 24 de noviembre de 2026)
- `57_c_arroz-indice-precios-ecuador.png` (índice nacional de precios al consumidor del arroz y general, base 2014, enero de 2015 a junio de 2026, IPC del INEC, con franjas de eventos; carrusel del arroz; publicado en LinkedIn el 24 de noviembre de 2026)
- `58_salario-basico-precio-capital-ecuador.png` (salario básico unificado frente a los índices de precios productor de maquinaria, computadoras y software de Estados Unidos, 2007 a 2026, con 2007 = 100; Gráfico 4 del artículo sobre el salario básico de $500)
- `62_a_gana-menos-basico-sector-ecuador.png` (porcentaje de personas que trabajan y ganan menos de $482, por sector y con o sin empleo formal, ENEMDU de enero a mayo de 2026; Gráfico 3 del artículo sobre el salario básico de $500; carrusel 62, en hold hasta el 4 de enero de 2027)
- `62_b_vab-por-trabajador-sector-ecuador.png` (variación del valor agregado por trabajador por sector frente a la del salario básico, 2017-2025; BCE, OIT-ILOSTAT y Ministerio del Trabajo; Gráfico 2 del artículo sobre el salario básico de $500; carrusel 62, en hold hasta el 4 de enero de 2027).
- `62_c_presion-basico-sector-ecuador.png` (variación del valor agregado por trabajador, 2017-2025, frente a la parte de los formales que gana hasta el básico, ENEMDU de enero a mayo de 2026, por sector; Gráfico 5 del artículo sobre el salario básico de $500; carrusel 62, en hold hasta el 4 de enero de 2027).
- `65_a_ventas-comercio-diciembre-ecuador.png` (ventas mensuales del sector comercio declaradas al SRI, 2019 a 2025, con el porcentaje de cada diciembre sobre el promedio mensual de su año; portada del carrusel 65 de Navidad, viernes 25 de diciembre de 2026)
- `65_b_juguetes-importados-mes-ecuador.png` (importaciones de juguetes, subpartida 9503, por mes de llegada en 2025, desde China y desde otros países, en millones de dólares FOB; SENAE, régimen general; carrusel 65 de Navidad)
- `65_c_precio-juguetes-ecuador.png` (IPC nacional de juegos y juguetes frente al IPC general, diciembre 2014 = 100, hasta junio de 2026; series empalmadas del INEC; carrusel 65 de Navidad)
- `66_a_efecto-base-pib-ecuador.png` (crecimiento del PIB con y sin el efecto base del petróleo, 2024 a 2026, BCE; portada del carrusel 66, viernes 25 de diciembre de 2026)
- `66_b_sectores-crecimiento-empleo-ecuador.png` (peso de cada sector en el crecimiento del PIB y en el empleo adecuado, tercer trimestre de 2026, BCE y ENEMDU; carrusel 66)
- `66_c_exportaciones-consumo-ecuador.png` (crecimiento de exportaciones, inversión y consumo, tercer trimestre de 2026, BCE; carrusel 66)
- `67_a_refineria-tercio-gasolina-ecuador.png` (producción de gasolina por refinería y mezclas en terminales, enero a noviembre de 2026, EP Petroecuador; domingo 27 de diciembre de 2026)
- `68_a_el-nino-2026-comparado-ecuador.png` (anomalía semanal de la temperatura del mar en la región Niño 1+2 por episodio de El Niño, de 1982-83 a 2026, NOAA; lunes 28 de diciembre de 2026)
- `69_a_precio-anio-viejo-ecuador.png` (precio de un monigote según su altura, diciembre de 2025, con figuras a escala; portada del carrusel 69 de año viejo, jueves 31 de diciembre de 2026)
- `69_b_contaminacion-anio-viejo-ecuador.png` (partículas finas PM2.5 por hora en Cuenca y Quito, noche de Año Nuevo de 2025 frente a una noche normal; IERSE y REMMAQ; carrusel 69 de año viejo)
- `59_deficit-actuarial-iess-ecuador.png` (déficit actuarial a 40 años del Seguro de Invalidez, Vejez y Muerte del IESS en los escenarios sin reforma, frente al PIB de 2025; valuación actuarial con corte a diciembre de 2024)

- `60_a_inflacion-quito-guayaquil-cuenca-ecuador.png` (inflación anual del IPC en Quito, Guayaquil y Cuenca, enero de 2006 a octubre de 2026, series empalmadas y base julio 2025 a junio 2026 del INEC; especial Fiestas de Quito; carrusel 60)
- `60_b_poblacion-quito-censos-ecuador.png` (población del cantón Quito en los censos nacionales de 1950 a 2022, INEC; especial Fiestas de Quito; carrusel 60)
- `61_importaciones-colombia-ecuador.png` (fila 47 del pipeline; importaciones y exportaciones mensuales FOB con Colombia, enero de 2024 a septiembre de 2026, en dólares nominales, con el período de la tasa de seguridad sombreado) Reemplazado el 7 de diciembre de 2026 por el carrusel 61 (61_a, 61_b y 61_c); fila archivada en el catálogo.
- `61_a_comercio-colombia-ecuador.png` (exportaciones e importaciones mensuales FOB con Colombia, enero de 2025 a septiembre de 2026, con la tasa de seguridad sombreada y la caída de febrero a mayo frente a 2025; portada del carrusel 61, martes 8 de diciembre de 2026; Angel Alava González y Daniel Sánchez Pazmiño)
- `61_b_proveedores-productos-colombia-ecuador.png` (cambio de las importaciones de 10 productos de consumo desde Colombia y desde los demás países, febrero a mayo de 2026 frente a 2025, por subpartida NANDINA y país de origen, BCE; carrusel 61, martes 8 de diciembre de 2026; Angel Alava González y Daniel Sánchez Pazmiño)
- `61_c_precios-productos-colombia-ecuador.png` (variación del precio de esos 10 productos en el IPC del INEC, febrero a mayo de 2026 frente a 2025, con el IPC general; carrusel 61, martes 8 de diciembre de 2026; Angel Alava González y Daniel Sánchez Pazmiño)
- `draft_piramide-poblacion-ecuador.png` (pirámide de población por sexo y edad, 2022 y proyección a 2050, estimaciones y proyecciones del INEC, revisión 2024; acompaña el artículo de The Gerontologist sobre envejecimiento en Ecuador; borrador sin fecha ni número; Daniel Sánchez Pazmiño)
- `draft_evolucion-pobreza-ecuador.png` (pobreza por ingresos nacional de cada diciembre, 2007 a 2025, y de junio de 2026, con su intervalo de confianza, tabulados de pobreza de junio de 2026 de la ENEMDU; fila 59 del pipeline; borrador sin fecha ni número; Daniel Sánchez Pazmiño)
- `draft_exportaciones-destino-ecuador.png` (exportaciones FOB de 2025 por país de destino, cuadro 3.1.4 del BCE; borrador sin fecha ni número; Moisés Francisco Guzmán Proaño)
- `draft_empleo-formal-informal-crecimiento-ecuador.png` (aporte de los sectores formal, informal, doméstico y no clasificado al crecimiento anual del empleo, diciembre de 2008 a 2025, tabulados de la ENEMDU; borrador sin fecha ni número; Joselin Amanda Palma Gavilanes)
- `71_a_busquedas-gasolina-ecuador.png` (búsquedas diarias de «gasolina» en Google en Ecuador, octubre a diciembre de 2026; borrador).
- `71_b_consultas-gasolina-ecuador.png` (consultas relacionadas con «gasolina» que más subieron en Google en Ecuador, siete días al 30 de diciembre de 2026; borrador).
- `71_d_provincias-gasolina-ecuador.png` (interés de búsqueda de gasolina por provincia, Google Trends, diciembre de 2026; borrador)

## Notas sobre los datos

Los archivos de datos crudos viven bajo `data/raw/`, organizados por tema o fuente. El inventario y las fichas metodologicas estan en `data/sources/`, empezando por `data/sources/README.md`.

- **70:** Empleo registrado del REESS y empleo de la ENEMDU, enero de 2025 a octubre de 2026.
