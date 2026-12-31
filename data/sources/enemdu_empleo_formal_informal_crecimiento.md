# Aportes del empleo formal e informal al crecimiento del empleo

El borrador `draft_empleo-formal-informal-crecimiento-ecuador.png` separa el crecimiento anual del empleo de cada diciembre, de 2008 a 2025, en los aportes del sector formal, el informal, el servicio doméstico y los no clasificados. Autora: Joselin Amanda Palma Gavilanes.

## Fuente y archivo

Instituto Nacional de Estadística y Censos (INEC), Encuesta Nacional de Empleo, Desempleo y Subempleo (ENEMDU), tabulados de mercado laboral de marzo de 2026. El archivo utilizado es `data/raw/enemdu/202603_Tabulados_Mercado_Laboral_EXCEL (2).xlsx`, que ya estaba en el repositorio. El empleo nacional sale de la hoja `1. Poblaciones` y las participaciones por sector, de la hoja `4. Sectorización del Empleo`, bloque Nacional.

## Indicador

El empleo de cada sector es su participación por el empleo nacional del mismo diciembre. Su aporte es el cambio frente al diciembre anterior, dividido para el empleo total de ese diciembre anterior:

`Aporte del sector formal en 2025 = (3.495,7 - 3.205,7) / 8.339,9 × 100 = 3,48 puntos`, con el empleo en miles de personas.

En 2025 el sector informal aportó -3,75 puntos, el servicio doméstico 0,04 y los no clasificados 0,37. La suma es el crecimiento total, 0,14 %.

## Notas

- El script revisa que los cuatro aportes sumen el crecimiento total en los 18 años.
- La autora deja pendiente revisar la comparabilidad de la serie entre años.
- No se calculan errores estándar, así que el gráfico no dice si un cambio es estadísticamente significativo.

## Reproducción

`scripts/data-cleaning/clean_enemdu_empleo_formal_informal_crecimiento.R` guarda `data/processed/enemdu_empleo_formal_informal_crecimiento.rds` y `outputs/tables/draft_empleo_formal_informal_crecimiento_ecuador.csv`. `scripts/plots/plot_enemdu_empleo_formal_informal_crecimiento.R` lee esa tabla y genera el PNG.
