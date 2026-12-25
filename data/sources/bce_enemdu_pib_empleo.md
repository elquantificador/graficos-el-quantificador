# PIB trimestral y empleo, tercer trimestre de 2026

## Fuentes

- BCE, Cuentas Nacionales Trimestrales, boletín 137, publicado el 24 de diciembre de 2026: <https://contenido.bce.fin.ec/boletin-de-cuentas-nacionales-trimestrales/>. Series ajustadas de estacionalidad, en volumen encadenado (2018 = 100).
- BCE, Matriz de Empleo e Ingresos 2018 a 2024 (2024 provisional): <https://contenido.bce.fin.ec/matriz-de-empleo-e-ingresos-mei/>.
- INEC, Encuesta Nacional de Empleo, Desempleo y Subempleo (ENEMDU) trimestral: <https://www.ecuadorencifras.gob.ec/enemdu-trimestral/>.
- Microdatos no versionados. Descárgalos en `data/raw/enemdu/`:
  - <https://www.ecuadorencifras.gob.ec/documentos/web-inec/EMPLEO/2025/Trimestre_III/2_BDD_DATOS_ABIERTOS_ENEMDU_2025_III_TRIMESTRE_CSV.zip>
  - <https://www.ecuadorencifras.gob.ec/documentos/web-inec/EMPLEO/2026/Trimestre_III/2_BDD_DATOS_ABIERTOS_ENEMDU_2026_III_TRIMESTRE_CSV_FINAL.zip>
- El cierre de los oleoductos en julio de 2025 (casi tres semanas) viene del Boletín Analítico del Sector Petrolero del BCE, citado por [El Comercio](https://www.elcomercio.com/actualidad/negocios/la-produccion-petrolera-de-ecuador-se-muestra-a-la-baja-en-el-tercer-trimestre-de-2025/).

## Cálculo

- Efecto base: el valor agregado petrolero del tercer trimestre de 2025 (1.638 millones de dólares de 2018) se reemplaza por el promedio del segundo y el cuarto trimestre de ese año (2.105 millones). El peso del petróleo (5,1% del PIB) sale de dividir su aporte al crecimiento para su propio crecimiento, según el BCE. El crecimiento del PIB pasa de 5,3% a 3,7%: 1,5 puntos, 29% del total. Con otras referencias (el primer o el segundo trimestre de 2025, o el tercero de 2024) queda entre 3,7% y 3,9%. Con los niveles encadenados, que no suman exacto, da 3,6%. El [Boletín Analítico Trimestral de Comercio Exterior](https://contenido.bce.fin.ec/documentos/Estadisticas/SectorExterno/ComercioExterior/informes/ResultCE_032026.pdf) del BCE también atribuye a la base de comparación una parte importante del alza petrolera.
- Empleos por millón de dólares de valor agregado en 2024: 3,6 en petróleo (servicios petroleros, extracción y refinación), 80,5 en comercio y 75,1 en el total de industrias. Es empleo directo; no incluye el de los proveedores.
- La diferencia de tasas entre 2025 y 2026 usa el diseño muestral (UPM, estrato y factor de expansión) y trata los dos trimestres como muestras independientes. Empleo adecuado: 37,2% a 36,4%, −0,8 puntos, error estándar 1,5, no significativo. Subempleo: 18,5% a 16,1%, −2,3 puntos, error estándar 0,9, significativo.
- El número total de ocupados subió en 169.000 personas, con un error estándar de unas 500.000. No se usa en los gráficos porque no es significativo.
- El peso de cada sector en el crecimiento es su aporte en puntos porcentuales dividido para el crecimiento del PIB (5,27%). El peso en el empleo adecuado es la parte de las personas de 15 años o más con empleo adecuado (`condact` 1) en cada sección de la CIIU (`rama1`).
- Las industrias del BCE y las secciones de la CIIU se llevan a los mismos 10 grupos. La refinación de petróleo queda en manufactura en los dos lados.
