# Inventario de fuentes de datos

Este directorio documenta los insumos crudos almacenados en `data/raw/` y las fichas metodologicas asociadas a cada grafico o analisis.

## Estructura esperada

- `data/raw/` contiene exclusivamente datos crudos u hojas extraidas listas para limpieza.
- `data/processed/` contiene derivados generados por los scripts de `scripts/data-cleaning/`.
- `data/sources/` contiene fichas descriptivas, notas metodologicas e inventario.

## Datos crudos no versionados

Para mantener el repositorio liviano, los archivos comprimidos y los microdatos grandes no se versionan. Para reproducir un grafico, descarga el archivo desde la fuente oficial y colocalo en la ruta indicada, desde la raiz del proyecto. Los scripts de limpieza listados leen exactamente esas rutas.

| Archivo local esperado | Fuente oficial | Scripts que lo usan |
|---|---|---|
| `data/raw/enemdu/2_BDD_DATOS_ABIERTOS_ENEMDU_2025_CSV.zip` | <https://www.ecuadorencifras.gob.ec/documentos/web-inec/EMPLEO/2025/anual/2_BDD_DATOS_ABIERTOS_ENEMDU_2025_CSV.zip> | `clean_enemdu_juventud_empleo_2025.R`, `clean_enemdu_nini_razones_sexo.R` |
| `data/raw/ensanut/1_BDD_ENS2018_f1_personas.dta.zip` | Portal del INEC (<https://www.ecuadorencifras.gob.ec>), seccion ENSANUT 2018, base de datos del formulario 1 (personas), formato Stata | `clean_ecuatorianos_altos.R`, `clean_ensanut_menores_padre_hogar.R` |
| `data/raw/ipc_inec_2026_06/` y `data/raw/ipc_inec_2026_08/` (zips de series, tabulados e incidencias del IPC) | <https://www.ecuadorencifras.gob.ec/indice-de-precios-al-consumidor-2026/>; cada zip lleva el mes de publicacion en su nombre | `clean_inec_inflacion_contribuciones.R`, `clean_ipc_ciudades_leonor.R` |
| `data/raw/reem/DATOS_ABIERTOS_REEM_2025.zip` (622 MB; solo se versiona el tabulado derivado) | <https://www.ecuadorencifras.gob.ec/documentos/web-inec/Estadisticas_Economicas/Registro_Empresas_Establecimientos/2025/Semestre_I/DATOS_ABIERTOS_REEM_2025.zip> | `clean_reem_antiguedad_empresas_activas.R` |
| `data/raw/acled_conflicto_ecuador/` | ACLED, disponible previa solicitud por sensibilidad; ver `acled_conflicto_ecuador.md` | `clean_acled_conflicto_ecuador.R` |
| `data/raw/enemdu/evolucion/enemdu_persona_YYYY_*_trimestre.csv` (ENEMDU trimestral 2021-2025, 20 archivos, unos 700 MB) | <https://www.ecuadorencifras.gob.ec/empleo-encuesta-nacional-de-empleo-desempleo-y-subempleo-enemdu/>, base de personas en CSV de cada trimestre | `clean_evolucion_nini.R` |
| `data/raw/enemdu/*.sav` (ENEMDU mensual, anual y trimestral en SPSS: personas, hogar y consumidor) | <https://www.ecuadorencifras.gob.ec/empleo-encuesta-nacional-de-empleo-desempleo-y-subempleo-enemdu/>, base de datos de cada periodo en formato SPSS; el nombre local de cada archivo está en el inventario de abajo | `clean_escolaridad_ingreso.R`, `clean_enemdu_horas_sector_lineas.R`, `clean_enemdu_ingreso_sector_laboral.R`, `clean_enemdu_ingreso_hogar.R` y los demás scripts ENEMDU que leen `.sav` |
| `data/raw/uso_tiempo/201912_multibdd_personas.sav.csv`, `data/raw/uso_tiempo/201912_multibdd_uso_del_tiempo.sav.csv` | Portal del INEC (<https://www.ecuadorencifras.gob.ec>), Encuesta Multipropósito de diciembre de 2019, bases de personas y de uso del tiempo; ver `uso_tiempo.md` | `clean_uso_tiempo.R` |
| `data/raw/actividad_fisica_joan/2024_12/2_BDD_DATOS_ABIERTOS_ACTIVIDAD_FISICA_2024_12_CSV.csv` | <https://www.ecuadorencifras.gob.ec/actividad-fisica-y-sedentarismo/>, base de datos abiertos de diciembre de 2024 en CSV | `clean_enemdu_actividad_fisica_insuficiente.R` |
| `data/raw/lgbti/7. Base_datos_ENCV_LGBTI+_2025_tratada_fexp_VF_V3.xlsx` | Portal del INEC (<https://www.ecuadorencifras.gob.ec>), Encuesta de Condiciones de Vida de la población LGBTI+ 2025, base de datos con factor de expansión | `clean_lgbti_aceptacion_orientacion_identidad.R`, `clean_lgbti_conocen_orientacion_identidad.R` |
| `data/raw/wvs/WVSEcuador.dta` | World Values Survey, base de Ecuador en Stata (<https://www.worldvaluessurvey.org>; requiere aceptar sus condiciones de uso, que no permiten redistribuirla) | `clean_wvs_homosexualidad_vecinos.R`, `clean_wvs_homosexualidad_padres.R` |
| `data/raw/inec_geoestadistico_2022/shapefile/parroquias/` y `.../cantones/` (no los usa ningún gráfico actual) | <https://idgn.ecuadorencifras.gob.ec/server/rest/services/Hosted/Marco_Geoestadistico_2022/FeatureServer> | Ninguno; se conserva `provincias/`, que usa `plot_43_acled_conflicto_ecuador.R` |
| `data/raw/senae_importaciones/senae_importacion_general_*.csv` (régimen general de 2023, 2024 y 2025, cinco archivos, unos 1,3 GB) | Datos abiertos del SENAE en <https://www.datosabiertos.gob.ec/dataset/datos-de-declaraciones-aduaneras-de-importacion-regimen-general>, un archivo por semestre (2023 y 2024) o por año (2025); ver `navidad_regalos.md` | `clean_senae_juguetes.R` |
| `data/raw/sri_ventas/sri_ventas_2019.csv` a `sri_ventas_2025.csv` (siete archivos, unos 37 MB) | SRI, conjuntos «Ventas_Compras» de cada año en <https://www.datosabiertos.gob.ec/organization/sri> (por ejemplo <https://www.datosabiertos.gob.ec/dataset/ventas_compras-2025>); ver `navidad_regalos.md` | `clean_sri_ventas_comercio.R` |

Las fichas `.md` de cada fuente documentan la version, el archivo interno utilizado y las notas metodologicas.

## Inventario actual de datasets crudos

| Tema | Ruta en `data/raw/` | Estado | Fuente |
|---|---|---|---|
| ENEMDU tabulados de mercado laboral, noviembre 2026 | `enemdu/202611_Tabulados_Mercado_Laboral_EXCEL.xlsx` | Usado en `clean_enemdu_empleo_adecuado_mensual.R` | `enemdu_empleo_adecuado_mensual.md` |
| ENEMDU tabulados de pobreza, junio 2026 | `enemdu/202606_Tabulados_Pobreza_EXCEL.xlsx` | Usado en `clean_enemdu_pobreza_evolucion.R` | `enemdu_pobreza_evolucion.md` |
| ENEMDU mensual enero 2026 | `enemdu/enemdu_persona_2026_01.sav` | Usado en `clean_escolaridad_ingreso.R` | `escolaridad_ingreso.md` |
| ENEMDU horas promedio por sector 2018-2026 | `enemdu/ENEMDU_PERSONAS_2018_12_hom.sav`, `enemdu/enemdu_persona_201912.sav`, `enemdu/enemdu_persona_2020_12.sav`, `enemdu/enemdu_persona_2021_12.sav`, `enemdu/enemdu_persona_2022_12.sav`, `enemdu/enemdu_persona_2023_12.sav`, `enemdu/enemdu_persona_2024_12.sav`, `enemdu/enemdu_persona_2025_12.sav`, `enemdu/enemdu_persona_2026_l_trimestre.sav` | Usado en `clean_enemdu_horas_sector_lineas.R` | `enemdu_horas_sector_lineas.md` |
| Serie histórica anterior de horas por sector 2007-2026 | `enemdu/enemdu_horas_sector_2007_2026.csv` | Insumo histórico de `clean_enemdu_horas_sector.R` | `enemdu_horas_sector_lineas.md` |
| ENSANUT 2018 personas | `ensanut/1_BDD_ENS2018_f1_personas.dta.zip` | Usado en `clean_ecuatorianos_altos.R` | `ecuatorianos_altos.md` |
| ENEMDU trimestral 2021-2025 | `enemdu/evolucion/*.csv` | Usado en `clean_evolucion_nini.R` | `evolucion_nini.md` |
| ENDI R2 | `endi_r2/BDD_ENDI_R2_f1_personas.rds` | Usado en `clean_endi_desnutricion.R` | `endi_desnutricion.md` |
| ENDI R2 anemia por quintil | `endi_r2/BDD_ENDI_R2_f1_personas.rds` | Usado en `clean_endi_anemia_quintil.R` | `endi_anemia_quintil.md` |
| ENDI R2 cuidador principal | `endi_r2/BDD_ENDI_R2_f2_salud_ninez.rds` | Usado en `clean_endi_cuidador_principal.R` | `endi_cuidador_principal.md` |
| ENDI R2 juguetes y juego infantil | `endi_r2/BDD_ENDI_R2_f3_desarrollo_inf.rds` | Usado en `clean_endi_juguetes.R` | `endi_juguetes.md` |
| ENDI R1 a R3, desnutrición crónica y sobrepeso (tabulados oficiales) | `endi_r3/Tabulados_ENDI_R{1,2,3}.xlsx` | Usado en `clean_endi_r3_desnutricion_sobrepeso.R` | `endi_r3.md` |
| Uso del tiempo 2019 | `uso_tiempo/201912_multibdd_*.sav.csv` | Usado en `clean_uso_tiempo.R` | `uso_tiempo.md` |
| Censo 2010 y 2022 | `censo/censo_padres_hijos_*.xlsx` | Usado en `clean_padres_hijos_censo.R` | `padres_hijos_censo.md` |
| IPC enero 2026 | `ipc/ipc_ind_nac_reg_ciud_01_2026.xlsx` | Usado en `clean_san_valentin.R` | `san_valentin.md` |
| IPC marzo 2026 | `ipc/ipc_ind_nac_reg_ciud_03_2026.xlsx` | Usado en `clean_salario_ipc.R` | `salario_ipc.md` |
| REESS enero 2026 | `reess/REESS Indicadores Laborales_Empleo_01_2026.xlsx` | Usado en `clean_salario_ipc.R` | `salario_ipc.md` |
| REESS febrero 2026 | `reess/Indicadores Laborales_Empleo_02_2026.xlsx` | Usado en `clean_reess_salario_industrias.R` | `reess_salario_industrias.md` |
| RAS MSP nacional | `ras/msp_serie_nac.rds` | Usado en `clean_ras_personal_salud.R` | `ras_personal_salud.md` |
| Fiscalia muertes de mujeres | `fiscalia/muertes_fem_fiscalia_2026.csv` | Usado en `clean_femicidios.R` | `femicidios.md` |
| Exportaciones BCE | `exportaciones/05. Export. por Producto Principal y Pais.xlsx` | Usado en `clean_exportaciones_eeuu.R` | `exportaciones_eeuu.md` |
| EF EPI Ecuador 2025 | `ef_epi/ef_epi_ecuador_extracted.xlsx` | Usado en `clean_ef_epi_job.R` | `ef_epi_job.md` |
| IESS estudio actuarial IVM, déficit por escenario y PIB 2025 | `iess/estudio_actuarial_ivm_2024.csv` | Usado en `clean_iess_deficit_actuarial.R` | IESS, Valuación actuarial del Seguro IVM con corte al 31 de diciembre de 2024, tabla 1.2 (aprobada el 13 de octubre de 2026); PIB 2025 del BCE |
| WVS religion | `wvs/wvs_importance_of_religion_in_life.xls` | Usado en `clean_wvs_religion_importance.R` | `wvs_religion_importance.md` |
| WVS Ecuador actitudes hacia la homosexualidad | `wvs/WVSEcuador.dta` | Usado en `clean_wvs_homosexualidad_vecinos.R` y `clean_wvs_homosexualidad_padres.R` | `wvs_homosexualidad.md` |
| ENIGHUR tabulados de ingresos, gastos y promedios | `enighur/cuadro_2_1_1_ingresos.rds`, `cuadro_2_1_3_gastos.rds`, `cuadro_2_2_1_promedios.rds`, `mapeo_categorias_gasto.rds` | Usado en `clean_enighur_ingreso_gasto.R` | `enighur_ingreso_gasto.md` |
| ENIGHUR gasolina y transporte por quintil | `enighur/enighur_gasolina_transporte_publico_quintiles_2025.csv` | Usado en `clean_enighur_gasolina_transporte_quintiles.R` | `enighur_gasolina_quintiles.md` |
| ENIGHUR share de gasolina por quintil y encuesta | `enighur/enighur_gasolina_share_quintiles_2012_2025.csv` | Usado en `clean_enighur_gasolina_share_quintiles_years.R` | `enighur_gasolina_quintiles.md` |
| ENEMDU marzo 2026: ingreso laboral por sector e ingreso del hogar | `enemdu/enemdu_persona_2026_03.sav` | Usado en `clean_enemdu_ingreso_sector_laboral.R` y `clean_enemdu_ingreso_hogar.R` | `enemdu_ingreso_sector_laboral.md`, `enemdu_ingreso_hogar.md` |
| ENEMDU marzo 2026, empleo adecuado por edad | `enemdu/202603_Tabulados_Mercado_Laboral_EXCEL (2).xlsx` | Usado en `clean_enemdu_empleo_adecuado_edad.R` | `enemdu_empleo_adecuado_edad.md` |
| ENEMDU matriz de transicion laboral IV 2022-IV 2023 | `enemdu/Trimestre_IV_2022_2023_tabulados_matriz.xlsx` | Usado en `clean_enemdu_transicion_laboral_desempleo_zona.R` | `enemdu_transicion_laboral_desempleo_zona.md` |
| FBref minutos de ecuatorianos en Big Five 2019/20-2025/26 | `fbref/ecuatorianos_big5_minutos_2019_2026.csv` | Usado en `clean_fbref_ecuatorianos_big5.R` | `fbref_ecuatorianos_big5.md` |
| ENSANUT 2018 padre en hogar de menores | `ensanut/1_BDD_ENS2018_f1_personas.dta.zip` | Usado en `clean_ensanut_menores_padre_hogar.R` | `ensanut_menores_padre_hogar.md` |
| ENCV LGBTI+ 2025 aceptacion de orientacion o identidad | `lgbti/7. Base_datos_ENCV_LGBTI+_2025_tratada_fexp_VF_V3.xlsx` | Usado en `clean_lgbti_aceptacion_orientacion_identidad.R` | `lgbti_aceptacion_orientacion_identidad.md` |
| ENCV LGBTI+ 2025 conocimiento de orientación o identidad | `lgbti/7. Base_datos_ENCV_LGBTI+_2025_tratada_fexp_VF_V3.xlsx` | Usado en `clean_lgbti_conocen_orientacion_identidad.R` | `lgbti_conocen_orientacion_identidad.md` |
| ENEMDU modulo de actividad fisica diciembre 2024 | `actividad_fisica_joan/2024_12/2_BDD_DATOS_ABIERTOS_ACTIVIDAD_FISICA_2024_12_CSV.csv` | Usado en `clean_enemdu_actividad_fisica_insuficiente.R` | `enemdu_actividad_fisica_insuficiente.md` |
| Aranceles aplicados a importaciones desde Colombia | `aranceles_colombia/COL_completo_con_arancel.xlsx`, `aranceles_colombia/lista-de-ecuador.xlsx` | Usado en `clean_aranceles_colombia.R` | `aranceles_colombia.md` |
| Importaciones mensuales desde Colombia, enero de 2024 a septiembre de 2026 | `importaciones_colombia/bce_colombia_importaciones_mensuales_2024_2026.csv`, `importaciones_colombia/bcedata_importaciones_fob_2024_2026.json`, `importaciones_colombia/bcedata_importaciones_cif_2024_2026.json`, `importaciones_colombia/IEM-318-e.xlsx`, `importaciones_colombia/IEM-319-e.xlsx` | Usado en `clean_bce_comercio_colombia.R` y `plot_61_bce_importaciones_colombia.R` | `importaciones_colombia.md` |
| Recaudación SRI de la tasa por servicio aduanero a Colombia, enero-agosto de 2026 | `recaudacion_colombia/sri_estadisticas_recaudacion_agosto2026.xlsx`, `recaudacion_colombia/sri_tasa_servicio_aduanero_colombia_2026_01_08.csv` | Insumo complementario, no usado en el gráfico 51 | `importaciones_colombia.md` |
| Exportaciones FOB hacia Colombia, enero de 2024 a septiembre de 2026 | `importaciones_colombia/bce_colombia_exportaciones_mensuales_2024_2026.csv`, `importaciones_colombia/bcedata_exportaciones_fob_2024_2026.json`, `importaciones_colombia/IEM-314-e.xlsx` | Usado en `clean_bce_comercio_colombia.R` y `plot_61_bce_importaciones_colombia.R` | `importaciones_colombia.md` |
| Importaciones desde Colombia por subpartida NANDINA, febrero-mayo y junio-septiembre de 2025 y 2026, e importaciones de los 10 productos del carrusel 61 por país de origen, febrero-mayo de 2025 y 2026 | `importaciones_colombia_productos/bce_importaciones_colombia_subpartida_2025_2026.csv` y `importaciones_colombia_productos/bce_importaciones_paises_subpartida_feb_may_2025_2026.csv`; también lee `ipc_inec_2026_06/indices/ipc_ind_nac_reg_ciud_06_2026/1. NACIONAL.csv` | Usado en `clean_bce_importaciones_colombia_productos.R`, que alimenta los gráficos 61_b y 61_c | `importaciones_colombia_productos.md` |
| Ofertas de empleo de datos y tecnología, junio-julio 2026 | `jobs_scrape/jobs_20260617_043911.csv`, `jobs_scrape/jobs_20260716_013707.csv` | Usado en `clean_jobs_habilidades_mensuales.R` | `jobs_habilidades_demandadas.md` |
| Ofertas de empleo de datos y tecnología, habilidades blandas | `jobs_scrape/jobs_20260617_043911.csv`, `jobs_scrape/jobs_20260716_013707.csv` | Usado en `clean_jobs_habilidades_blandas.R` | `jobs_habilidades_blandas.md` |
| ENEMDU anual 2025, informalidad y empleo no remunerado por provincia | `enemdu/enemdu_anual_2025_provincial.csv` | Usado en `clean_enemdu_informalidad_provincial.R` | `enemdu_informalidad_provincial.md` |
| ENEMDU anual 2025, razones para no estudiar ni trabajar entre jóvenes NINI | `enemdu/2_BDD_DATOS_ABIERTOS_ENEMDU_2025_CSV.zip` | Usado en `clean_enemdu_nini_razones_sexo.R` | `enemdu_nini_razones_sexo.md` |
| ENEMDU mayo 2026 y pobreza por ingresos diciembre 2025, indicadores nacionales | `enemdu/inec_mercado_laboral_pobreza_2026.csv` | Usado en `clean_inec_mercado_laboral_pobreza_2026.R` | `inec_mercado_laboral_pobreza_2026.md` |
| Muertes violentas por hora, 2014–mayo 2026 | `homicidios/mdi_homicidiosintencionales_pm_2014_2026.xlsx` | Usado en `clean_homicidios_hora.R` | `homicidios_hora.md` |
| Muertes intencionales, desapariciones y presupuesto policial, 2017–2025 | `homicidios/mdi_homicidiosintencionales_pm_2014_2026.xlsx`, `crimen/mdi_personasdesaparecidas_pm_2017_2026.xlsx`, `crimen/Gasto_proforma.xlsx` | Usado en `clean_crimen_desapariciones.R` | `crimen_desapariciones.md` |
| Homicidios de menores de edad por año y provincia, enero a septiembre, 2014–2026 | `homicidios/mdi_homicidiosintencionales_2014_sep2026.xlsx` | Usado en `clean_homicidios_menores.R` | `homicidios_menores.md` |
| Desapariciones y fallecimientos, 2017–2025 | `desapariciones/mdi_personasdesaparecidas_pm_2017_2025.xlsx` | Usado en `clean_desaparecidos_fatalidad.R` | `desaparecidos_fatalidad.md` |
| Remesas recibidas, PIB nominal y país de origen, Ecuador, Colombia y Perú, 2000–2025 | `remesas_regional/world_bank_remesas_wdi.csv`, `remesas_regional/world_bank_ecuador_gdp_wdi.csv`, `remesas_regional/bce_eren2025anual.pdf`, `remesas_regional/bce_RemesasIntegradoWEB_PUB.xlsx` | Usado en `clean_remesas_regional.R` | `remesas_regional.md` |
| IPC por ciudad, enero de 2021–junio de 2026 | `ipc_inec_2026_06/` | Usado en `clean_ipc_ciudades_leonor.R` | `ipc_ciudades_leonor.md` |
| IPC, series empalmadas y tabulados nacionales, enero de 2022–agosto de 2026 | `ipc_inec_2026_08/Series_empalmadas_2026_07.zip`; `ipc_inec_2026_08/Tabulados_y_series_historicas_CSV_2026_07.zip`; `ipc_inec_2026_08/Tabulados_y_series_historicas_CSV_2026_08.zip` | Usado en `clean_inec_inflacion_contribuciones.R` | `ipc_inflacion_contribuciones.md` |
| IPC general de Quito, Guayaquil, Cuenca y nacional: series empalmadas, enero de 2005–junio de 2026, y base julio 2025–junio 2026, julio–octubre de 2026 | `ipc_inec_2026_10/empalmadas_2005_2026_06/indice_*.csv`, `ipc_inec_2026_10/base_2025_jul_oct_2026/indice_*.csv` | Usado en `clean_inec_ipc_quito_ciudades.R` | `quito_fiestas.md` |
| IPC nacional de juegos y juguetes (clase 0921) e IPC general, series empalmadas, diciembre de 2014–junio de 2026 | `ipc_inec_2026_10/empalmadas_2005_2026_06/indice_nacional.csv` | Usado en `clean_inec_ipc_juguetes.R` | `navidad_regalos.md` |
| SENAE, importaciones a consumo de la subpartida 9503 (juguetes) por mes y país de origen, 2023–2025 | `senae_importaciones/` (no versionado) | Usado en `clean_senae_juguetes.R` | `navidad_regalos.md` |
| SRI, ventas mensuales por sector CIIU, provincia y cantón, 2019–2025 | `sri_ventas/` (no versionado) | Usado en `clean_sri_ventas_comercio.R` | `navidad_regalos.md` |
| Población del cantón Quito en los censos de 1950 a 2022 | `censo_quito/poblacion_quito_censos.csv` | Usado en `clean_inec_censo_quito.R` | `quito_fiestas.md` |
| IPC del arroz: incidencias por producto de octubre de 2026 e índice nacional del arroz y general, base 2014, enero de 2015–junio de 2026 | `ipc_arroz/ipc_incidencias_productos_octubre_2026.csv`, `ipc_arroz/ipc_arroz_general_nacional_2015_2026_06.csv` | Usado en `clean_inec_ipc_arroz.R` | `ipc_arroz.md` |
| SIPA, precios mensuales de piladoras de arroz por cantón, 2012–octubre de 2026 | `sipa_piladoras/sipa_precios_piladoras_2012_2026_10.csv` | Usado en `clean_sipa_piladoras_arroz.R` | `ipc_arroz.md` |
| Precios productor de Estados Unidos (BLS vía FRED: WPU11, PCU334111334111, PCU511210511210), mensuales, 2007–octubre de 2026, y salario básico unificado 2007–2027 (Ministerio del Trabajo) | `fred/*.csv`, `mdt/sbu_ecuador_2007_2027.csv` | Usado en `clean_fred_precio_capital.R` | n/a |
| ENEMDU de enero a mayo de 2026: ingreso laboral, sector del empleo y rama de actividad (microdatos SPSS) | `enemdu/enemdu_persona_2026_l_trimestre.sav`, `enemdu/enemdu_persona_2026_04.sav`, `enemdu/enemdu_persona_2026_05.sav` (no versionados; <https://www.ecuadorencifras.gob.ec/empleo-desempleo-y-subempleo/>) | Usado en `clean_enemdu_gana_menos_basico_sector.R` y `clean_enemdu_presion_basico_sector.R` | n/a |
| Cuentas Nacionales Trimestrales del BCE, tercer trimestre de 2026 (boletín 137, 24 de diciembre de 2026): oferta y utilización, valor agregado por industria y petrolero | `bce_cuentas_trimestrales/tou_137_202603.xlsx`, `bce_cuentas_trimestrales/vab_137_202603.xlsx`, `bce_cuentas_trimestrales/vab_p_np_137_202603.xlsx` (<https://contenido.bce.fin.ec/boletin-de-cuentas-nacionales-trimestrales/>) | Usado en `clean_bce_enemdu_pib_empleo.R` | `bce_enemdu_pib_empleo.md` |
| Matriz de Empleo e Ingresos del BCE, 2018 a 2024 (2024 provisional) | `bce_cuentas_anuales/mcn_mei_2018_2024p.xlsx` (<https://contenido.bce.fin.ec/matriz-de-empleo-e-ingresos-mei/>) | Usado en `clean_bce_enemdu_pib_empleo.R` | `bce_enemdu_pib_empleo.md` |
| ENEMDU trimestral, tabulados del tercer trimestre de 2026 y microdatos del tercer trimestre de 2025 y de 2026 | `enemdu/2026_III_trimestre_Tabulados_Mercado_Laboral.xlsx`; `enemdu/2_BDD_DATOS_ABIERTOS_ENEMDU_2025_III_TRIMESTRE_CSV.zip` y `enemdu/2_BDD_DATOS_ABIERTOS_ENEMDU_2026_III_TRIMESTRE_CSV_FINAL.zip` (no versionados) | Usado en `clean_bce_enemdu_pib_empleo.R` | `bce_enemdu_pib_empleo.md` |
| Valor agregado bruto por industria en dólares corrientes, 2017 y 2025 (BCE, IEM 4.3.2, boletín 2096), y personas que trabajan por sección CIIU, 2017 y 2025 (OIT, ILOSTAT, EMP_TEMP_NB), copiados de `data/raw` del repositorio del artículo `dsanchezp18/salario-basico-2027` | `salario_basico_2027/iem_432_vab_corriente_2017_2025_todas.csv`, `salario_basico_2027/ilostat_empleo_seccion_2017_2025.csv` | Usado en `clean_bce_vab_por_trabajador_sector.R` | n/a |
| ENEMDU anual 2025, empleo adecuado y desempleo juvenil por sexo y provincia | `enemdu/2_BDD_DATOS_ABIERTOS_ENEMDU_2025_CSV.zip` | Usado en `clean_enemdu_juventud_empleo_2025.R` | `enemdu_juventud_empleo_2025.md` |
| ENIGHUR 2024-2025, hogares con dos adultos y dos hijos para comparación con la canasta | `enighur/enighur_2025_hogares_2adultos_2hijos.csv` | Usado en `clean_inec_canasta_ingreso.R` | `inec_canasta_ingreso.md` |
| Canasta básica e ingreso familiar, enero 2025 | `inec_canasta_ingreso/canasta_vs_ingreso_karel.csv` | Usado en `clean_inec_canasta_ingreso.R` | `inec_canasta_ingreso.md` |
| ACLED conflicto en Ecuador, 2018-2025 | `acled_conflicto_ecuador/acled_ecuador_maestro_20260903.csv` | Usado en `clean_acled_conflicto_ecuador.R`; disponible previa solicitud por sensibilidad | `acled_conflicto_ecuador.md` |
| Marco Geoestadístico 2022 del INEC | `inec_geoestadistico_2022/shapefile/` | Usado en `plot_43_acled_conflicto_ecuador.R` | `inec_geoestadistico_2022.md` |
| REEM 2025, tabulado de antigüedad de empresas activas | `reem/reem_2025_antiguedad_empresas_activas.csv` | Usado en `clean_reem_antiguedad_empresas_activas.R` y `plot_44_reem_antiguedad_empresas_activas.R` | `reem_antiguedad_empresas_activas.md` |
| INEC estimaciones y proyecciones de población 1950-2050 | `inec/tabul_nac_edad_sim_1950-2050.xlsx` | Usado en `clean_inec_proyecciones_edades.R` | `inec_proyecciones_edades.md` |
| INEC estimaciones y proyecciones de población 1950-2050, hojas de hombres y mujeres por edad simple | `inec/tabul_nac_edad_sim_1950-2050.xlsx` | Usado en `clean_inec_piramide_poblacion.R` y `plot_inec_piramide_poblacion.R` | `inec_piramide_poblacion.md` |
| Población nacida en Ecuador en Norteamérica | Cifras incorporadas en `plot_22_norteamerica_mapa_placeholder.R` | Usado en el gráfico 22 | `norteamerica_ecuatorianos.md` |
| PISA Ecuador, PISA-D 2017 y PISA 2025 | `pisa_ecuador/pisa_ecuador_mean_scores.csv`, `pisa_ecuador/pisa_2025_tables_ib1_2a_36_38.xlsx`, `pisa_ecuador/pisa_participation_by_cycle.xlsx` | Usado en `clean_pisa_ecuador_puntajes.R` y `plot_45_pisa_ecuador_puntajes.R` | `pisa_ecuador.md` |
| REMD 2020-2025, cohorte de matrimonios inscritos en 2020 | `remd_matrimonios/cohort_2020_survival_input.csv` | Usado en `clean_remd_matrimonios_hijos.R` y `plot_48_remd_matrimonios_hijos.R` | `remd_matrimonios_hijos.md` |
| Balance Nacional de Energía Eléctrica, corte a julio de 2026 | `BNEE_julio_2026.xls` | Usado en `clean_bnee_arconel_sankey_corte_2026_07.R` | `bnee_arconel_sankey_corte_2026_07.md` |
| Colada morada: costo por litro (octubre 2026) y precios mayoristas SIPA de septiembre y fin de octubre (2025) | `colada_morada/costo_litro_colada_2026_10.csv`, `colada_morada/sipa_precios_sep_oct_2025.csv` | Usado en `plot_52_a_colada_hacer_comprar.R` y `plot_52_b_sipa_colada_difuntos.R` | `colada_morada.md` |
| PM2.5 por hora en Cuenca y Quito, noche de Año Nuevo de 2025 y noches normales, y PM2.5 por día en Guayaquil, diciembre de 2018 a enero de 2021 | `anio_viejo/cuenca_pm25_por_hora.csv`, `anio_viejo/quito_pm25_fin_de_anio.csv`, `anio_viejo/quito_pm25_noche_normal.csv`, `anio_viejo/guayaquil_pm25_por_dia.csv` | Usado en `clean_anio_viejo_aire.R` | `anio_viejo.md` |
| Precios de monigotes publicados por la prensa, diciembre de 2025 | `anio_viejo/precios_monigotes_prensa_2025.csv` | Usado en `clean_anio_viejo_precios.R` | `anio_viejo.md` |

## Cobertura de documentacion

- Cada dataset usado por un script debe tener una ficha en este directorio.
- Si se agrega un archivo nuevo bajo `data/raw/`, debe registrarse aqui aunque todavia no tenga grafico asociado.

### GTA VI: ingreso laboral por hora y provincias

- Microdatos: INEC, ENEMDU anual 2025, `data/raw/gta_vi/enemdu_2025_anual.zip`; descarga: https://www.ecuadorencifras.gob.ec/documentos/web-inec/EMPLEO/2025/anual/2_BDD_DATOS_ABIERTOS_ENEMDU_2025_CSV.zip. Miembro: `BDDenemdu_personas_2025_anual.csv`.
- Geografía del mapa: CONALI, Organización Territorial del Estado, capa provincial simplificada de `geoecu` 0.4.2, datos publicados por el paquete con corte al 17 de julio de 2026. Insumo local no versionado: `data/raw/gta_vi/geoecu_dpa_baja.gpkg`; recuperación y documentación: https://f-slg.github.io/geoecu/. Se muestran las 23 provincias continentales; la zona en estudio queda sin estimación. La capa de referencia original del IGM, localizada mediante EcuDataMCP, se conserva en `data/raw/gta_vi/igm_provincias.zip` y se descargó de https://www.geoportaligm.gob.ec/nacional/wfs?service=WFS&version=2.0.0&request=GetFeature&typeNames=nacional_2024%3AORGANIZACION_TERRITORIAL_PROVINCIAL&outputFormat=SHAPE-ZIP.
- Precio: edición estándar de PlayStation Ecuador, US$79,99; se supone IVA adicional de 15% (US$91,99), sin ISD ni consola. Fuente: https://www.playstation.com/es-ec/games/grand-theft-auto-vi/. Revisar el cargo efectivo al pagar antes de publicación.
- Cálculo: ocupados de 15 años o más con ingreso laboral mensual positivo y válido, horas de la semana anterior entre 1 y 168 y factor de expansión positivo. Ingreso por hora = `ingrl / (p24 * 52 / 12)`. Se calcula la mediana ponderada por `fexp` en cada provincia; horas = precio dividido para la mediana. Se excluyen ingresos sin respuesta, negativos y cero. El ingreso mensual y las horas de la semana anterior pueden no referirse al mismo período; no representa ingreso disponible ni incluye gastos básicos. Verificar incertidumbre muestral antes de publicar.
- Los dos ZIP y el GeoPackage son insumos locales no versionados. Scripts: `clean_enemdu_gta_vi.R` y `plot_enemdu_gta_vi.R`.

- El titular nacional usa la mediana de las 24 provincias, incluida Galápagos; el mapa muestra las 23 provincias continentales. Con el precio supuesto, la mediana nacional equivale a 34,66 horas y el 51,49% de las personas incluidas requiere al menos 34 horas.

### Producción de gasolina (67_a): EP Petroecuador

- `data/raw/petroecuador/produccion_gasolina_ene_nov_2026.csv`: totales de enero a noviembre transcritos de las páginas 35 (producción nacional), 37 (Refinería Esmeraldas), 38 (La Libertad) y 39 (Shushufindi) del Informe Estadístico Mensual de EP Petroecuador, cifras provisionales: https://www.eppetroecuador.ec/wp-content/uploads/downloads/2026/12/INFORME-ESTADISTICO-MENSUAL-NOVIEMBRE-2026.pdf. Un barril equivale a 42 galones y el período tiene 334 días.
- La caída de 13% en los despachos que cita la descripción sale de EP Petroecuador, Despachos día por terminal y producto, corte al 23 de diciembre de 2026: https://www.eppetroecuador.ec/wp-content/plugins/download-monitor/download.php?id=3291. Petroecuador reemplaza el archivo en esa dirección.

### Temperatura del mar en la región Niño 1+2 (68_a): NOAA

- `data/raw/noaa_sst/wksst9120.for`: temperatura semanal del mar y anomalía frente al promedio de 1991 a 2020, del Climate Prediction Center de la NOAA, descargada el 27 de diciembre de 2026 de https://www.cpc.ncep.noaa.gov/data/indices/wksst9120.for. La serie va del 2 de septiembre de 1981 al 16 de diciembre de 2026. La NOAA reemplaza el archivo en esa dirección cada semana.
- Las personas fallecidas e impactadas que cita la descripción salen de la Secretaría Nacional de Gestión de Riesgos, SitRep 168, corte al 26 de diciembre de 2026: https://www.gestionderiesgos.gob.ec/wp-content/uploads/2026/12/SitRep_No_168_Lluvias_29082026_al_26122026_16h56.pdf.

- REESS y ENEMDU, comparación hasta octubre de 2026: [fuentes y metodología](reess_octubre_2026.md).

### Búsquedas de gasolina (71): Google Trends

- `data/raw/google_trends/gasolina_ecuador_diario.csv`: interés de búsqueda diario de la palabra «gasolina» en Ecuador, últimos tres meses, descargado el 30 de diciembre de 2026 con `scripts/data-cleaning/download_google_trends_gasolina.R` (https://trends.google.com/trends/explore?geo=EC&q=gasolina&date=today%203-m). El índice es relativo (máximo del período = 100) y se calcula con muestras, así que puede variar un poco entre descargas.
- `data/raw/google_trends/gasolina_ecuador_relacionadas.csv` (71_b): consultas relacionadas con «gasolina» en Ecuador, últimos siete días, mismo script y fecha de descarga.

- `data/raw/google_trends/gasolina_ecuador_provincias.csv` (gráfico 71_d): Google Trends, interés de búsqueda de "gasolina" por provincia, últimos siete días, consultado el 30 de diciembre de 2026.

### Producción de diésel (72): EP Petroecuador

- `data/raw/petroecuador/produccion_diesel_ene_nov_2026.csv`: parte de la producción nacional de diésel de cada refinería, de enero a noviembre de 2026, y galones diarios de Esmeraldas. Son los valores redondeados de la fila del gráfico en el Pipeline de gráficos, tomados del Informe Estadístico Mensual de EP Petroecuador (cifras provisionales), el mismo documento del gráfico 67_a. Pendiente: reemplazarlos por los barriles de las páginas de producción (35 a 39).
- El 81% importado de la nota compara los 35,3 millones de barriles de diésel 2 y prémium importados (página 8 del mismo informe) con la producción nacional.

### Exportaciones por país de destino (73): BCE

- [Fuente, indicador y notas](bce_exportaciones_destino.md). Los productos por destino que cita la descripción salen de `data/raw/exportaciones/05. Export. por Producto Principal y País.xlsx`, año 2025, que suma el mismo total (37.152,0 millones de dólares).

### Hectáreas perdidas por El Niño (74): SNGR

- `data/raw/sngr/sitrep_hectareas_provincia_2026.csv`: hectáreas afectadas y perdidas por provincia, sección «Afectaciones a medios de vida» de los informes de situación (SitRep) 168, corte al 26 de diciembre de 2026 a las 16:56, y 176, corte al 31 de diciembre de 2026 a las 12:09: https://www.gestionderiesgos.gob.ec/wp-content/uploads/2026/12/SitRep_No_176_Lluvias_29082026_al_31122026_12h09.pdf. Un guion en el informe se guarda como 0. El informe no separa por cultivo. Para actualizar, agrega las filas del nuevo SitRep.
