# Especial Fiestas de Quito, diciembre de 2026

Insumos del carrusel 60: `60_a` (inflación anual de Quito, Guayaquil y Cuenca) y `60_b` (población del cantón Quito por censo).

## `ipc_inec_2026_10/empalmadas_2005_2026_06/indice_*.csv`

- Fuente: INEC, IPC, «Series empalmadas» publicadas en julio de 2026, archivo `Tabulados_series_empalmadas_CSV.zip`, carpeta `DECON_05_IPC_ind_var_emp_CCIF_dom_2026_07`, cuadro `1.Índice.csv` de Quito, Guayaquil, Cuenca y nacional. <https://www.ecuadorencifras.gob.ec/documentos/web-inec/Inflacion/2026/julio/Series_empalmadas.zip>
- Índices empalmados en la base julio 2025 a junio 2026 = 100, enero de 2005 a junio de 2026. Se copiaron los archivos sin cambios y se renombraron por ciudad.

## `ipc_inec_2026_10/base_2025_jul_oct_2026/indice_*.csv`

- Fuente: INEC, IPC de octubre de 2026, archivo `Tabulados_y_series_historicas_CSV.zip`, carpeta `DECON_02_IPC_ind_var_CCIF_dom_2026_10`, cuadro `1.Índice.csv` de cada ciudad. <https://www.ecuadorencifras.gob.ec/documentos/web-inec/Inflacion/2026/octubre/Tabulados_y_series_historicas_CSV.zip>
- Base julio 2025 a junio 2026 = 100, julio a octubre de 2026. Se copiaron los archivos sin cambios y se renombraron por ciudad.

## Cálculo de la inflación anual (60_a)

- Ambas series están en la misma base, así que se ponen una después de la otra sin factor de empalme adicional.
- Inflación anual = índice general del mes / índice general del mismo mes del año anterior − 1.
- La serie nacional reproduce las variaciones anuales del Boletín Técnico N° 10-2026-IPC (por ejemplo, 1,39% en octubre de 2026 y 0,92% en mayo de 2026).
- El INEC anunció que publicará las variaciones anuales por ciudad de la base nueva desde julio de 2027. De julio a octubre de 2026, la inflación anual por ciudad es un cálculo propio con sus índices.
- Variación acumulada entre octubre de 2006 y octubre de 2026: Quito 62,7%, Guayaquil 61,1%, Cuenca 68,7%, nacional 64,5%.

## `censo_quito/poblacion_quito_censos.csv`

- 1950 y 2022: INEC, nota «Cifras históricas del INEC muestran cómo ha cambiado Quito, en sus 491 años de fundación», 2 de diciembre de 2025 (319.221 y 2.679.722 habitantes). <https://www.ecuadorencifras.gob.ec/institucional/cifras-historicas-del-inec-muestran-como-ha-cambiado-quito-en-sus-491-anios-de-fundacion/>
- 1962, 1974, 1982 y 1990: INEC, fascículo cantonal de Quito del Censo 2001, gráfico «Población por áreas, censos 1950-2001», en miles (511, 782, 1.116 y 1.372). En cada censo la suma de urbano y rural coincide con el total, y el crecimiento 1990-2001 que resulta (2,7% anual) es el que reporta el fascículo. <https://www.ecuadorencifras.gob.ec/documentos/web-inec/Bibliotecas/Fasciculos_Censales/Fasc_Cantonales/Pichincha/Fasciculo_Quito.pdf>
- 2001: mismo fascículo, cuadro de población del cantón (1.839.853).
- 2010: INEC, Censo de Población y Vivienda 2010, población del cantón Quito (2.239.191).
- Los límites del cantón cambiaron entre censos. En 1950 incluía Santo Domingo de los Colorados, y después se separaron otros cantones del noroccidente de Pichincha. Las cifras son las del cantón en cada censo, sin ajustar a límites constantes.
