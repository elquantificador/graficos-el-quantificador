---
name: lide-social-package
description: "Preparar el paquete de redes sociales de El Quantificador y LIDE a partir de gráficos, análisis, artículos o convocatorias de cursos. Redacta un texto distinto para LinkedIn, X, Instagram, Facebook, Threads y Bluesky, hace los artes y carruseles, valida X (280 caracteres ponderados) e Instagram (sin enlaces, máximo 5 hashtags) y deja todo en una carpeta lista para publicar. No publica: eso lo hace lide-social-media."
---

# Paquete de redes de El Quantificador y LIDE

Esta skill prepara el material. No publica, no da likes y no toca las
cuentas. Cuando el paquete está listo, `lide-social-media` lo publica tal cual.

Responde en español, con tuteo y sin rayas largas (em dashes). Daniel suele
delegar todo ("ya sabes todo tú"). Decide los detalles, haz el trabajo y
reporta al final.

Archivos de apoyo:

- `references/platform-spec.md`: reglas de texto por red. Léelo antes de
  redactar.
- `scripts/validate_x_posts.py` y `scripts/validate_instagram_caption.py`:
  validan los textos de X e Instagram.

## 1. Datos fijos

- Correo de becas: capacitaciones@laboratoriolide.org.
- Página de cursos: elquantificador.org/talleres.
- Donaciones: Givebutter. El enlace está en la página de cada curso en el
  repo `adminlide/quantificador`.
- Menciones: LIDE en LinkedIn es "Ecuadorian Development Research Lab
  (LIDE)". En X, @LaboratorioLIDE.

## 2. Texto

Sigue `references/platform-spec.md`. Lo esencial:

- Di qué significa el gráfico, no todo lo que contiene. Abre con el hallazgo.
- Para cada patrón empírico, busca la explicación con mejor respaldo y dila
  directamente. No uses frases como "los datos no permiten" en lugar de una
  explicación. Si no hay fuente, pídela o limítate al hallazgo verificado.
- Nunca inventes cifras, fuentes, autores ni fechas. Conserva unidades,
  periodos y grupos de comparación.
- Da crédito al autor del análisis: hallazgo, análisis, autor, El
  Quantificador / LIDE. LIDE no es el protagonista de un post de datos.
- Un texto distinto por red. No copies el de una red en otra.
- Si Daniel entrega un texto final, solo corrige ortografía y lectura. No
  agregues matices ni advertencias.
- Promociones (New Dimensions, cursos) van separadas del hallazgo.
- Español natural de Ecuador. Sin "Desde LIDE queremos compartir", sin
  lenguaje de ONG ni de marketing, pocos o ningún emoji.

Reglas por red:

| Red | Largo | Enlaces | Hashtags |
|---|---|---|---|
| LinkedIn | 80 a 180 palabras | Sí, enlace completo | 0 a 3 |
| X | 280 caracteres ponderados por post, un tema por post en hilos | Sí (cuenta como 23) | 0 a 2 |
| Instagram | 50 a 120 palabras, un solo texto aunque sea carrusel | Nunca. Usa "link en la bio" | 3 a 5, máximo 5, al final |
| Facebook | 70 a 160 palabras | Sí, el enlace directo va aquí | 0 a 3 |
| Threads | Hasta 500 caracteres; mejor 200 a 400 | Opcional, enlace completo | 0 a 1 |
| Bluesky | Hasta 300 caracteres, el enlace cuenta completo | Opcional | 0 a 2 |

Threads y Bluesky van solo si Daniel los pide. Bluesky no se puede programar
y cada imagen lleva texto alternativo. Escríbelo en `textos.md`, una línea
por imagen. Cuenta los caracteres de Bluesky antes de entregar.

Valida antes de entregar:

```
python scripts/validate_x_posts.py posts.json
python scripts/validate_instagram_caption.py caption.txt
```

El validador de X necesita el paquete de Python `regex` (`pip install regex`).
`posts.json` es una lista de textos. `caption.txt` es el texto de Instagram en
UTF-8. Corrige y vuelve a validar hasta que pasen.

### Texto base para cursos (Facebook)

```
¿<Gancho en forma de pregunta>? Abrimos una nueva edición del curso gratuito de El Quantificador y LIDE.

Del <fechas>, de 19:30 a 20:30 (hora de Quito, Lima y Bogotá). Son <n> clases en vivo por YouTube para <objetivo>.

Si está dentro de tus posibilidades, apoya esta iniciativa con una donación voluntaria desde $5 y accede a las grabaciones, a las clases por Teams y al certificado. Si no puedes donar, pide una beca escribiendo a capacitaciones@laboratoriolide.org.

Inscríbete gratis: <enlace de Luma>
Más información: elquantificador.org/talleres

#AnalíticaDeDatos #CursoGratuito #Ecuador #ElQuantificador #LaboratorioLIDE
```

- Instagram: quita los dos enlaces y pon "Inscríbete con el link en la bio."
- LinkedIn: menciona a @LIDE, usa el enlace completo
  https://elquantificador.org/talleres y quita los hashtags.
- X: versión corta con @LaboratorioLIDE y el enlace de Luma.
- Menciona siempre la donación desde $5. Alonso lo pidió para que nadie
  piense que tiene que pagar mucho.

## 3. Artes

- Hazlos en Claude Design (artifact de tipo Design), no en Canva. Daniel
  encontró que los de Canva se ven "muy AI".
- Carrusel de 3 artes en 1080 × 1350.
- Colores de El Quantificador: azul #006b8f (oscuro #00566f), rojo de
  categoría #a8363d. Colores del logo: cian #00a1cb, rojo #d54d54, naranja
  #ef9f4e, pizarra #647a8f. Letra Open Sans.
- Fondo blanco con letras azules. Mayúscula solo al inicio de la frase. Sin
  emoji.
- El nombre del curso va grande, en una sola línea si cabe. Horarios, fechas
  y "clases en vivo" también van grandes. Los logos de El Quantificador y LIDE
  van grandes. La regla de Alonso: todo lo importante se tiene que leer en un
  teléfono.
- En un calendario pon el mes bajo cada número ("Dic"), no "Clase 1".
- Para gráficos de datos, sigue `HOUSE_STYLE.md` y `AGENTS.md` del repo
  `graficos-el-quantificador`.
- Exporta cada arte a JPG 1080 × 1350 con Playwright desde el HTML del board.
  Cambia las rutas `/_blob/` por rutas locales. Une los JPG en un PDF con PIL
  para LinkedIn.
- Reels: video vertical de 1080 × 1920. Si el diseño es 1080 × 1350, ponlo
  dentro de un lienzo 1080 × 1920 con margen de marca. Deja texto y logos lejos
  de los bordes y de los controles de abajo.
- Si Daniel quiere las imágenes en el iPhone, mándale los JPG con
  SendUserFile.

Para corregir un arte ya publicado, corrige el board, exporta otra vez los JPG
y el PDF y reemplázalos en la carpeta del paquete. Después `lide-social-media`
cambia los posts.

## 4. La carpeta del paquete

Guarda todo en `C:\Users\Daniel\Documents\Claude\Scheduled\<tema>\`, con
`<tema>` corto y en minúsculas (por ejemplo `viz-60-fiestas-quito`):

- `textos.md`: el texto exacto de cada red, cada uno bajo un título con el
  nombre de la red y entre `--- inicio ---` y `--- fin ---`. El hilo de X va
  como posts separados, cada uno con su número.
- Las imágenes en JPG, numeradas en el orden de publicación
  (`1_<nombre>.jpg`, `2_<nombre>.jpg`).
- El PDF del carrusel para LinkedIn, con el título que debe llevar.
- Al inicio de `textos.md`, en pocas líneas: la fecha y hora de publicación,
  el enlace del artículo o la página, si laboratoriolide va como colaborador
  en Instagram y cómo se escribe la mención de LinkedIn.

`lide-social-media` copia los textos tal cual. Si algo cambia, cámbialo en la
carpeta, no en el momento de publicar.

## 5. Revisión final

Antes de entregar el paquete, sigue este orden:

1. Esta skill escribe los textos.
2. `humanize` quita las frases típicas de IA.
3. `proofread` corrige errores. Va al final porque solo cambia errores.
4. Vuelve a correr los validadores de X e Instagram.

Los textos no llevan notas internas, comentarios para el editor, marcadores
pendientes ni advertencias que nadie pidió. Las dudas y los puntos que no
pudiste verificar van en el chat, no en `textos.md`.

## 6. Entrega

Di en pocas líneas dónde está la carpeta, qué contiene y qué falta, si falta
algo. Muestra los textos solo si Daniel los pide.
