# Datos de ejemplo

> **Estos textos son sintéticos.** Los escribió para este módulo un asistente de IA (Claude, de
> Anthropic) en diciembre de 2026. Ninguna frase procede de una persona real, una entrevista, una
> encuesta ni un texto publicado, y cualquier parecido es casual. Sirven para aprender y para
> probar el módulo. No permiten concluir nada sobre el cuidado, el trabajo a distancia o la migración.

Versión en español de [`data/README.md`](../../data/README.md). Al cambiar una, cambie la otra.

Son ocho archivos, cuatro en español y cuatro en inglés, en la biblioteca de datos de jamovi (**Abrir >
Biblioteca de datos > NarrativeLab**). Allí su nombre y su descripción dicen que son sintéticos, y
también lo dice la primera columna de cada fila (`origen` u `origin`).

| Conjunto | Español | Inglés | Filas | Palabras por documento (media) |
| --- | --- | --- | --- | --- |
| Entrevistas | `narrativelab_entrevistas_es.csv` | `narrativelab_interviews_en.csv` | 64 respuestas de 8 personas | 714 / 784 |
| Respuestas abiertas | `narrativelab_respuestas_es.csv` | `narrativelab_answers_en.csv` | 300 personas, 4 sin texto | 50 / 54 |
| Relatos | `narrativelab_relatos_es.csv` | `narrativelab_stories_en.csv` | 120 personas | 87 / 98 |
| Sesiones por fases | `narrativelab_sesiones_es.csv` | `narrativelab_sessions_en.csv` | 42 sesiones de 3 personas | 116 / 125 |

## Cómo se hicieron

- **Entrevistas:** cada respuesta se escribió completa y se usa tal como se escribió.
- **Respuestas abiertas y relatos:** la IA escribió un banco de frases con alternativas
  (`data-raw/example-texts/`), y un programa las eligió y las unió al azar, con una semilla fija. Por
  eso una misma frase aparece en varios textos: en las respuestas abiertas hay 1.379 frases, de las
  que 503 son distintas.
- **Los dos idiomas tienen el mismo diseño.** La fila 25 en español y la fila 25 en inglés son la
  misma persona inventada, con las mismas variables y las mismas frases, traducidas. No son dos
  muestras: no las junte en un análisis ni las compare como grupos.
- `Rscript data-raw/make_example_texts.R` vuelve a escribir los ocho archivos, idénticos. No los
  edite a mano.

## Cuál usar en cada análisis

| Análisis | Conjunto |
| --- | --- |
| Descripción, palabras en contexto | Cualquiera. Las entrevistas enseñan a unir filas con *ID del participante* |
| Comparar grupos | Respuestas abiertas: `modalidad` (distintos) y `momento_encuesta` (sin diferencia) |
| Mundos léxicos (Reinert) | Entrevistas |
| Temas y variables (stm) | Respuestas abiertas |
| Constructos guiados | Relatos |
| Emociones y categorías | Relatos |
| Caso único | Sesiones por fases |

## Entrevistas: cuidar a un familiar enfermo

Columnas: `origen`, `participante` (`E01` a `E08`), `turno` (1 a 8), `convive` (si vive con el
familiar), `mundo_introducido`, `respuesta`.

Se introdujo a propósito:

- **Cuatro mundos léxicos**, con 16 respuestas cada uno: *rutina* (aseo, comidas, pastillas),
  *sanidad* (hospital, recetas, seguro), *trabajo* (sueldo, gastos, turnos entre familiares) y
  *sentimientos* (tristeza, culpa, miedo, amor).
- **Una diferencia entre grupos.** Quienes viven con el familiar (`E01` a `E04`) tienen tres respuestas
  de rutina, tres de sentimientos, una de sanidad y una de trabajo. Los demás (`E05` a `E08`) tienen
  una, una, tres y tres.

No se incluyen las preguntas del entrevistador, porque contarían como palabras del participante.
Con 8 personas no tiene sentido una prueba entre grupos: son para describir.

## Respuestas abiertas: trabajar desde casa

Columnas: `origen`, `id`, `edad` (20 a 71), `hijos`, `modalidad` (remoto o híbrido),
`momento_encuesta` (mañana o tarde), `satisfaccion` (0 a 100), `tema_introducido`, `respuesta`.

Se introdujo a propósito:

- **Cinco temas:** familia, aislamiento, tecnología, sobrecarga y autonomía. Cada respuesta tiene de 3
  a 6 frases. Cada frase es del tema principal con probabilidad 0,7; si no, su tema se sortea de
  nuevo, y puede coincidir. `tema_introducido` es el principal.
- **De qué dependen los temas.** La probabilidad de cada tema sigue un modelo logit multinomial, con
  estos coeficientes y una variación al azar de cada persona (DE 0,4):
  - tener hijos aumenta *familia* (1,3);
  - trabajar solo a distancia aumenta *aislamiento* (1,1);
  - la edad aumenta *tecnología* (0,7 por cada 15 años).
- **Una variable sin efecto:** `momento_encuesta` se sorteó. Lo que un análisis encuentre ahí es azar.
- **Satisfacción** = 55 + 35 × autonomía + 15 × familia − 30 × aislamiento − 35 × sobrecarga + error
  (DE 10), donde cada tema es la proporción de frases de la respuesta, con límites de 0 a 100.
- **Una persona que distorsiona una comparación.** `R137`, híbrida, dice *impresora* 12 veces y nadie
  más la dice. La prueba habitual de keyness la da como la palabra que más distingue al grupo
  híbrido. Por eso hay que mirar cuántas personas usan una palabra.
- **Cuatro personas sin texto** (`R041`, `R118`, `R203`, `R266`), como en una encuesta real.

## Relatos: el año en que me mudé de ciudad

Columnas: `origen`, `id`, `trayectoria` (mejora o empeora), `bienestar` (1 a 7),
`recurso_introducido`, `frases_recurso` (1 a 4), `emocion_negada`, `relato`.

Se introdujo a propósito:

- **Una trayectoria emocional.** De los 120 relatos, 60 *mejoran* (emociones desagradables al principio y
  agradables al final) y 60 *empeoran* (al revés). El total no los distingue: los que mejoran tienen
  3,8 palabras agradables y 4,3 desagradables, y los que empeoran, 4,6 y 3,8. El orden sí.
- **Tres constructos**, con 40 relatos cada uno, inspirados en la teoría de la autodeterminación:
  *autonomía* (decidir, elegir, libertad), *competencia* (aprender, lograr, resolver) y *vínculo*
  (amigos, vecinos, familia). Cada relato tiene de 1 a 4 frases de su constructo principal y una de
  otro.
- **Emociones negadas.** En 40 relatos el final lleva una frase como «no sentí miedo en ningún
  momento». Un recuento que no atienda a la negación la toma por lo contrario.
- **Bienestar** = 2,7 + 1,2 si el relato mejora + 0,4 × `frases_recurso` + error (DE 0,6), con límites de
  1 a 7. No depende de qué constructo sea.

## Lo que encuentran las librerías

Comprobado en R 4.3.3 el 2026-12-25, con las palabras de `R/corpus.R` y sin palabras vacías. Es una
comprobación de los datos, no del módulo, que todavía no tiene estos análisis.

- **Reinert** (rainette, 4 clases, segmentos de unas 30 palabras): las cuatro clases son los cuatro mundos.
  El 99 % de los segmentos en español y el 93 % en inglés caen en la clase de su mundo.
- **stm en español**, 5 temas: son los cinco introducidos (93 % de las respuestas).
- **stm en inglés**, 5 temas: une aislamiento y tecnología en uno y divide autonomía en dos (78 %). Con 6
  temas aparecen los cinco (93 %). Es un buen ejemplo de por qué el número de temas se examina y no
  se da por supuesto.
- **stm con variables:** en los dos idiomas, tener hijos va con familia, y el trabajo a distancia, con el
  tema que contiene aislamiento.
- **Constructos guiados** (seededlda, una lista de semillas y una ejecución): el mayor de los tres
  constructos es el introducido en el 71 % de los relatos, en los dos idiomas; el azar daría 33 %.

## Límites

- Los textos son más ordenados que los reales: sin faltas, sin frases a medias y con temas mejor
  separados. Un método que funciona aquí puede fallar con textos reales, así que estos datos no
  lo validan.
- Las frases repetidas hacen que el vocabulario de las respuestas y los relatos sea más pobre que el
  de personas reales. Para la diversidad léxica, use las entrevistas.
- `edad` e `hijos` se sortearon por separado, así que algunas combinaciones son poco probables.

Licencia: la del módulo, [GPL-3.0](../../LICENSE).

## Sesiones por fases: un taller para manejar el estrés

Columnas: `origen`, `caso` (`C01` a `C03`), `semana` (1 a 14), `fase` (A, la línea base; B, el taller), `malestar` (0 a 10, con un decimal),
`frases_malestar`, `diario`.

Se introdujo a propósito:

- **Una línea base múltiple entre personas:** `C01` empieza el taller en la semana 6, `C02` en la 8 y `C03` en la 10.
- **Un cambio claro en dos personas y pequeño en la tercera.** Las frases de malestar de un diario son cerca de 5, 4.5 y 4 antes del taller y 1.5,
  1.5 y 3 durante él; la puntuación las sigue.
