# Fuente de datos: experiencia exigida en ofertas de empleo (resumen)

## Dataset
Resumen de ofertas de empleo publicadas en Ecuador el 10 de diciembre de 2026
en Multitrabajos (corte completo según su sitemap), Mipleo (corte completo) y
Computrabajo (muestra de 105 ocupaciones, 10 páginas por término).

## Proveedor
Portales privados de empleo. Los textos de las ofertas son de terceros y no se
publican (ver `DATA-NOTICE.md`); solo se publican los agregados de este archivo.

## Archivo
`outputs/tables/jobs_experiencia_resumen.csv`, una fila por grupo de ofertas.
`outputs/tables/jobs_experiencia_anios_entrada.csv`, una fila por tramo de
años exigidos (menos de 1, 1, 2, 3 o más) entre los 747 avisos de puestos de
entrada que dan una cifra; es la base del gráfico 63.
Los genera esta cadena de scripts, en orden:
1. `scripts/data-cleaning/clean_jobs_ofertas.R` apila los cortes de
   `data/raw/jobs_scrape/ofertas_2026-*.csv` y `ofertas_todas_2026-*.csv`, que
   salen del scraper `laboratoriolide/data-jobs-scrape` (modo de todas las ocupaciones).
2. `scripts/data-cleaning/clean_jobs_experiencia_menciones.R` lee los años de
   experiencia en el texto de cada oferta.
3. `scripts/data-cleaning/clean_jobs_experiencia_resumen.R` escribe las dos tablas.
Los cortes y los `.rds` de `data/processed/` no se versionan porque traen el
texto de las ofertas. Los scripts vienen del repo local `experiencia-exigida-ofertas`,
que se retiró el 12 de diciembre de 2026.

## Clasificación de cada oferta
| Categoría | Criterio |
|---|---|
| Exige experiencia, con años | El texto pide una cantidad de años o meses de experiencia |
| Exige experiencia, sin años | Pide experiencia ("experiencia en ventas") sin decir cuántos años |
| Acepta sin experiencia | Dice "sin experiencia", "no se requiere experiencia" o equivalentes |
| No menciona experiencia | Ninguna de las anteriores |

Se descartan las menciones que hablan de la empresa ("más de 15 años de
experiencia en el mercado") y las que la presentan como algo deseable o que se
ofrece ("adquirir experiencia", "valorable"). Puesto de entrada: nivel Junior o
Trainee del portal, o título con pasante, practicante, trainee, junior,
auxiliar o ayudante.

## Variables
`share_exigen` es el porcentaje de todas las ofertas del grupo que exigen
experiencia, con o sin años. `share_exigen_con_postura` deja fuera las ofertas
que no mencionan experiencia. `share_2_anios_entre_con_anios` es el porcentaje
de las ofertas con años que piden 2 años o más.

## Límites
Es una foto de un día. Las ofertas que no mencionan experiencia no se pueden
leer como "no la exigen". La clasificación por texto se revisó a mano en
muestras, sin una tasa de error calculada. Computrabajo es una muestra.
