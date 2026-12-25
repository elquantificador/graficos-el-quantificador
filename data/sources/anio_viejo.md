# Carrusel 66: año viejo

Tres fuentes de aire y una de precios alimentan el carrusel del 31 de
diciembre de 2026. El aire es de la noche del 31 de diciembre de 2024 al 1 de
enero de 2025. Los precios son de diciembre de 2025. Son dos fines de año
distintos, así que los precios no explican el aire.

Todas las cifras de aire son partículas finas (PM2.5) en microgramos por metro
cúbico. No compares el nivel de una ciudad con el de otra: cada una mide con
otro equipo y otra limpieza.

## 66_b: cálculo

Cada hora de la noche de Año Nuevo se divide para la misma hora de una noche
normal de esa ciudad. En Cuenca el máximo es 6,4 veces a las 0 h, y en Quito,
4,4 veces a la 1 h y a las 2 h. El pico junta la quema de años viejos y la
pirotecnia: [Atmosphere 16(5), 495](https://mdpi.com/2073-4433/16/5/495) las
mide juntas en Quito y no las separa.

## 66_b: Cuenca (Universidad del Azuay)

- **Fuente:** Universidad del Azuay, Instituto de Estudios de Régimen Seccional
  del Ecuador (IERSE), estación de calidad del aire:
  <https://ierse.uazuay.edu.ec/aire/>. Consulta del 22 de diciembre de 2026.
- **Archivo:** `data/raw/anio_viejo/cuenca_pm25_por_hora.csv`. Cada valor es el
  promedio que da la página para esa hora, a partir de lecturas por minuto. La
  fecha es la del día en que empieza la noche; las horas 0 a 5 son del día
  siguiente.
- **Noche normal:** la del 19 de diciembre de 2024, cercana a la mediana de
  ocho noches de ese diciembre.
- **Resultado:** a las 0 h del 1 de enero de 2025 hubo 31,3 frente a 4,9.
- **Límites:** es una sola estación, y la página no dice si las lecturas están
  validadas.

## 66_b: Quito (REMMAQ)

- **Fuente:** Secretaría de Ambiente de Quito, Red Metropolitana de Monitoreo
  Atmosférico (REMMAQ), archivo de PM2.5: <https://datosambiente.quito.gob.ec/>.
  Consulta del 22 de diciembre de 2026.
- **Archivos:** `data/raw/anio_viejo/quito_pm25_fin_de_anio.csv` (lecturas por
  estación, de 18 h a 5 h, con un decimal) y
  `data/raw/anio_viejo/quito_pm25_noche_normal.csv` (mediana por estación y hora
  de las noches del 8 al 20 de diciembre).
- **Cálculo:** en cada hora se promedian las estaciones que tienen los dos
  datos.
- **Resultado:** a la 1 h del 1 de enero de 2025 hubo 49,7 frente a 11,3.
- **Límites:** a las 0 h y a la 1 h solo hay datos de 4 de 8 estaciones. Falta
  Guamaní, que ese día llegó a 200,9 según
  [Atmosphere 16(5), 495](https://mdpi.com/2073-4433/16/5/495), así que el pico
  real pudo ser mayor.

## Guayaquil (ESPOL), sin gráfico

La limpieza conserva estos datos, pero el carrusel no los usa porque terminan
en 2021.

- **Fuente:** Moran-Zuloaga et al. (2023), Escuela Superior Politécnica del
  Litoral, <https://doi.org/10.17617/3.UA3GQG>, licencia CC0. Consulta del 25 de
  diciembre de 2026.
- **Archivo:** `data/raw/anio_viejo/guayaquil_pm25_por_dia.csv`, con el promedio
  de cada día del 1 de diciembre al 7 de enero de tres temporadas.
- **Cálculo:** el 1 de enero frente a la mediana del 1 al 25 de diciembre.
- **Resultado:** 10 frente a 12 en 2019, 38 frente a 20 en 2020 y 31 frente a 24
  en 2021.
- **Límites:** es un solo sensor óptico (Dylos DC1100 PRO). No hay valores por
  hora y la serie termina en 2021.

## 66_a: precios de monigotes (prensa)

- **Archivo:** `data/raw/anio_viejo/precios_monigotes_prensa_2025.csv`. Cada fila
  es un precio o un rango publicado, con su medio, su fecha y su enlace. Las
  notas son de diciembre de 2025 y del 1 de enero de 2026.
- **Filtro:** no entran caretas, máscaras ni cabezas de disfraz. Quedan 80
  precios y rangos de 29 notas, y 13 de ellos dan la altura.
- **Gráfico:** seis alturas con 10 precios: 8 de Guayaquil, 1 de Quito y 1 de
  Cuenca, publicados en El Universo, Primicias y El Mercurio. Cada figura mide
  el punto medio de su rango. Quedan fuera 1,40 m, más de 2 m y 2,50 m para que
  las figuras quepan.
- **Límites:** son precios que dan vendedores y medios, no una muestra.
