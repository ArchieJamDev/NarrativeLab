# NarrativeLab: ayuda en español

Versión en español de `jamovi/docs/`, que jamovi muestra en inglés. Al cambiar una, cambie la
otra.

## Textos de ejemplo

En **Abrir > Biblioteca de datos > NarrativeLab** hay textos para practicar, en español y en
inglés: entrevistas a cuidadores, respuestas abiertas sobre el trabajo en casa y relatos de una
mudanza. **Son sintéticos**: los escribió una IA para este módulo y no proceden de ninguna persona
real, así que no permiten concluir nada sobre el cuidado, el trabajo o la migración. Las columnas
que terminan en *introducido* (*planted* en los archivos en inglés) dicen qué se puso a propósito en
cada texto, para compararlo con lo que encuentra un análisis. Detalles en
[Datos de ejemplo](datos-de-ejemplo.md).

Para probar la Descripción de los textos con las entrevistas, ponga `respuesta` en Texto y
`participante` en ID del participante: las 64 filas pasan a ser 8 documentos.

## Descripción de los textos

Prepara los textos, desde entrevistas pegadas en una caja o desde una columna, y describe el tamaño
del corpus y la longitud de los documentos.

### Entrevistas pegadas en la caja

Para entrevistas y otras transcripciones. Cópielas de su procesador de textos y marque quién habla:

```
### P01
E: ¿Cómo empezó a cuidar de su madre?
P: Al principio pensé que sería algo temporal.

### P02
E: ...
P: ...
```

- **Personas:** una línea con `###` y un código abre cada persona. Use códigos, no nombres.
- **Varias entrevistas de una persona:** repita el código y diga cuál es tras una barra: `### P01 | 1` y
  `### P01 | 2`, o `### P01 | antes` y `### P01 | después`. La misma línea dos veces se une, con un aviso,
  porque puede ser un pegado doble. Una tercera parte, `### P01 | 8 | B`, anota la fase de un diseño de
  caso único; se muestra en la tabla y todavía no se usa.
- **Turnos:** una etiqueta y dos puntos al inicio de la línea. Una línea sin etiqueta continúa el turno
  anterior. También se leen etiquetas en negrita, tiempos y tablas de Word.
- **Etiquetas:** *E*, *Entrevistador* o *Pregunta* preguntan; *P*, *R*, *Participante* o *Respuesta* responden.
  Las transcripciones varían (*P:* puede ser la pregunta): escriba las suyas en **Quién habla en las
  entrevistas**.
- **Omitir al entrevistador** y **Omitir las notas entre corchetes**, como [risas], vienen marcadas.
- **Insertar entrevistas de ejemplo** llena la caja vacía con unas sintéticas.

Mire primero **Entrevistas reconocidas** y **Etiquetas encontradas**: muestran lo que se leyó. Las líneas
que no son de nadie se nombran por su número, el que está a la izquierda de la caja.

**Privacidad:** el texto se guarda dentro del archivo .omv y quien lo reciba puede leerlo. Cada análisis
guarda su propia copia.

**Tamaño:** la caja admite hasta 900 KB, unas 150.000 palabras. Jamovi pierde los textos más largos, así
que no se leen, y una línea bajo la caja lo dice.

**Unir con los datos:** el **ID del participante** une cada entrevista con su fila por el código. **Un
documento es** una persona, con sus entrevistas juntas, o una entrevista. Con una fila por persona, al
guardar hay una columna por entrevista, como necesita el ANOVA de medidas repetidas. Si los datos tienen
una fila por entrevista, indique cuál es en **Entrevista o momento**. Las entrevistas de una misma persona
no son independientes.

### Textos en una columna

Para respuestas abiertas de encuestas. Elija *Una columna de los datos* en **Dónde están los textos**.

### Datos

- **Texto:** una columna con un texto por celda. Deje solo lo que dijo el participante: las
  preguntas del entrevistador contarían como palabras suyas.
- **ID del participante (opcional):** une las filas de cada participante, en el orden de los
  datos, en un solo documento. Una fila sin ID queda como documento aparte.

### Preparación de los textos

- **Idioma de los textos:** elige la lista de palabras vacías. No depende del idioma de jamovi.
- **Omitir números:** los elementos formados solo por cifras no cuentan como palabras.
- **Omitir palabras vacías:** quita artículos, preposiciones, pronombres y otras palabras muy
  frecuentes (listas Snowball). Las listas incluyen palabras como *yo*, *me* y *no*. Escriba
  las que su estudio necesite en **No omitir nunca**, y cualquier otra que quiera quitar en
  **Omitir también**.

Las mayúsculas, la puntuación, los símbolos y las direcciones web nunca cuentan.

### Resultados

- **Corpus:** documentos, documentos sin texto, palabras, palabras distintas, y las palabras
  que se conservan sin las palabras vacías. Las palabras distintas crecen con la longitud de los
  textos, así que no sirven para comparar el vocabulario de textos de distinta longitud.
- **Palabras por documento:** media, mediana, desviación estándar, mínimo y máximo, contando
  todas las palabras.
- **Registro de reproducibilidad:** versiones y código R equivalente. El código nombra sus
  columnas y no contiene ninguno de los textos.

### Guardar en los datos

**Número de palabras** añade una columna que pueden usar los demás análisis de jamovi. Si un
participante tiene varias filas, el valor va en la primera y las demás quedan vacías, para que la
persona cuente una sola vez.

## Comprobación de la instalación

Comprueba que las librerías del módulo funcionan en este equipo. Cada una hace un cálculo
pequeño, con respuesta conocida, sobre textos inventados en español y en inglés. No usa sus datos.
Pertenece a las versiones de desarrollo y no estará en la versión 1.0.0.

- **Librerías:** una fila por librería, con su versión y su resultado. **Funciona** significa que
  la librería cargó y dio la respuesta esperada. Si no, la fila se conserva y una nota dice qué
  ocurrió. **Segundos** es el tiempo del primer cálculo, que incluye cargar la librería.
- **Palabras que aparecen en el mismo texto:** un gráfico de prueba. Debe mostrar las tildes y los
  colores de la paleta elegida en jamovi, también al exportarlo.
- **Registro de reproducibilidad:** versiones del módulo y de R.

Si una librería no funciona, envíe ese informe a los autores del módulo.
