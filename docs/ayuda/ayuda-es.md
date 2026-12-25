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

Prepara una columna de textos y describe el tamaño del corpus y la longitud de los documentos.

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
