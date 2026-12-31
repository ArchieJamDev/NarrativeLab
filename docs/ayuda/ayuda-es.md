# NarrativeLab: ayuda en español

Versión en español de `jamovi/docs/`, que jamovi muestra en inglés. Al cambiar una, cambie la
otra.

## Guía de métodos

Ayuda a elegir el análisis antes de analizar. Se indica la pregunta del estudio (¿Qué quiere saber?) y sobre quién se quiere concluir: un grupo
de personas, o una o pocas personas seguidas en el tiempo. Con las entrevistas pegadas o una columna de textos, añade una tabla con lo que tienen
y dice para qué análisis alcanzan. No muestra nada de lo que dicen.

Los límites salen de simulaciones con cuatro temas muy distintos (`validation/sample_size.R`): los textos reales son más difíciles, así que son un
mínimo. «Alcanza» significa que el método puede funcionar con esos textos, no que vaya a hallar algo.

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

Prepara los textos, desde entrevistas pegadas en una caja o desde una columna, y los describe: su tamaño,
las palabras más usadas, la variedad del vocabulario y la facilidad de lectura. Describe y no pone a prueba:
una diferencia entre grupos puede ser azar. Para ver cómo se usa una palabra, abra **Palabras en contexto**.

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
  caso único, que usa el análisis **Caso único**.
- **Turnos:** una etiqueta y dos puntos al inicio de la línea. Una línea sin etiqueta continúa el turno
  anterior. También se leen etiquetas en negrita, tiempos y tablas de Word.
- **Etiquetas:** *E*, *Entrevistador* o *Pregunta* preguntan; *P*, *R*, *Participante* o *Respuesta* responden.
  Las transcripciones varían (*P:* puede ser la pregunta): escriba las suyas en **Quién habla en las
  entrevistas**.
- **Omitir al entrevistador** y **Omitir las notas entre corchetes**, como [risas], vienen marcadas.
- **Usar las del otro análisis** copia las entrevistas que ya pegó en otro análisis del módulo, para no
  pegarlas dos veces.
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

#### Palabras más frecuentes

- **Palabras sueltas**, o **grupos de dos o tres palabras** formados con todo lo que se dijo: un grupo nunca
  cruza un punto ni el turno de otra persona.
- **Por 1000 palabras** permite comparar textos y grupos que no hablaron lo mismo.
- **Personas** y **Parte mayor** dicen si la palabra es del grupo o de una sola persona que habla mucho.
- **Grupo (opcional)** da la tasa en cada grupo. Si un documento es una entrevista, use una columna con un
  valor por entrevista.
- **Rango y frecuencia (Zipf)** dibuja todas las palabras, de la más usada a la menos usada. En la mayoría
  de los textos los puntos siguen una línea.

#### Vocabulario y legibilidad

- **Proporción de palabras distintas (TTR**, del inglés *type-token ratio***)** baja cuando el texto crece: no la compare entre textos de distinta
  longitud.
- **Diversidad en ventanas iguales (MATTR**, promedio móvil de la TTR**)** es la media de esa proporción en ventanas con el mismo número de palabras (50 si no lo cambia).
  Los textos más cortos que la ventana no tienen valor.
- **MTLD** es cuántas palabras se dicen, en promedio, antes de que el vocabulario se repita bastante.
  Necesita al menos 100 palabras.
- **Entropía** es mayor cuando el uso se reparte entre muchas palabras. También crece con la longitud.
- **Legibilidad** es la fórmula de Szigriszt-Pazos con la escala INFLESZ en español, y la facilidad de lectura
  de Flesch en inglés. Más alta es más fácil. Los puntos de una transcripción los puso quien transcribió:
  compare solo textos transcritos de la misma manera.
- **Tabla de cada documento**, **Gráfico de los documentos** y **Gráfico del cambio entre entrevistas** muestran
  los valores uno a uno. El último necesita *Una entrevista* en **Un documento es**, y dibuja una línea por persona.

#### Informe

- **Interpretación de sus resultados:** debajo de cada bloque, un texto escrito con sus datos. Dice qué se encontró y en
  cuántas personas, qué significa aquí, cuánto se puede confiar en ello y qué mirar después.
- **Qué muestra cada gráfico:** debajo de cada gráfico, un texto escrito con lo que se ve en él con sus datos.
- **Conclusión**, al final: qué se encontró en conjunto y hasta dónde llega con estas personas. Incluye **Para su
  informe**: frases con sus números, para adaptarlas.
- **Párrafo de método:** un párrafo para la sección de Método, escrito con lo que hizo el análisis: textos y personas, lo
  que se dejó fuera, preparación, medidas o pruebas y versiones.
- **Ayudas:** para qué sirve el análisis, cómo leer cada tabla, qué indicar en su informe y sus elecciones.
  Estos textos nunca cambian con los datos; desmarque la opción para un informe breve.
- **Registro de reproducibilidad:** versiones y código R equivalente. El código nombra sus
  columnas y no contiene ninguno de los textos.

### Guardar en los datos

**Número de palabras**, **Vocabulario (MATTR)**, **Vocabulario (MTLD)**, **Entropía** y **Legibilidad** añaden columnas
que pueden usar los demás análisis de jamovi. Si un
participante tiene varias filas, el valor va en la primera y las demás quedan vacías, para que la
persona cuente una sola vez.

## Palabras en contexto

Muestra cómo se usa una palabra, qué palabras aparecen cerca y cuáles van juntas en todo el corpus.
Úselo después de la Descripción de los textos, antes de dar un significado a una palabra frecuente.

Los textos, el participante y la preparación funcionan como en la Descripción de los textos. **Usar las del
otro análisis** llena la caja vacía con las entrevistas que ya pegó allí.

### Palabras que se buscan

Escriba las palabras separadas por comas. Un asterisco vale por cualquier final: *cuid\** encuentra *cuido*,
*cuidar* y *cuidadora*. Dos o tres palabras juntas, como *mi madre*, se buscan como una frase. Las mayúsculas no
importan; las tildes sí.

- **Palabras buscadas:** las formas encontradas, cuántas veces, la tasa por 1000 palabras, y en cuántos
  documentos y personas. Mire **Encontrada como**: un asterisco puede traer palabras que no quería.
- **Dónde aparecen en cada documento:** una marca por cada uso, del inicio del documento a su final.
- **Palabras cercanas:** las que están a la distancia que elija. **Esperadas** es cuántas veces caería allí la
  palabra si estuviera repartida por igual en el corpus, y **Fuerza**, cuántas veces se duplica ese valor: 1 es
  el doble y 2 es el cuádruple. Con pocos usos la fuerza es inestable; mire también **Veces cerca**.
- **Pasajes:** las palabras de antes y de después de cada uso. Son lo que dijeron los participantes, por eso no
  vienen marcados. Si hay más de los que pide, se toman a pasos iguales a lo largo del corpus, no los primeros.

**Privacidad:** los pasajes se guardan en el archivo .omv y salen en cualquier informe que exporte. Pueden
identificar a una persona aunque no digan su nombre.

### Palabras que van juntas

Dos o tres palabras que se dicen seguidas más de lo que daría el azar. **Lambda** es la fuerza y **z** tiene en
cuenta el número de usos; la tabla se ordena por z. No es una prueba de significación, porque las palabras
de una misma persona no son independientes. Un grupo de palabras que dice una sola persona es un hábito suyo.

### Red de palabras

Une las palabras más usadas cuando se dicen cerca. El tamaño del círculo es cuántas veces se usa la
palabra, y el ancho de la línea, cuántas veces están cerca las dos. Los colores son comunidades: palabras más
unidas entre sí que con el resto.

- **Posición de cada palabra:** **Puente** dice con qué frecuencia una palabra está en el camino más corto entre
  otras dos, de 0 a 1.
- La distancia entre los círculos no tiene un significado exacto. El dibujo no cambia al repetir el análisis.
- Las palabras que no llegan al mínimo quedan fuera, y una nota dice cuántas.

Una comunidad es un grupo de palabras para leer, no un tema ya encontrado.

### Informe

- **Interpretación de sus resultados:** debajo de cada bloque, un texto escrito con sus datos. Dice qué se encontró y en
  cuántas personas, qué significa aquí, cuánto se puede confiar en ello y qué mirar después.
- **Qué muestra cada gráfico:** debajo de cada gráfico, un texto escrito con lo que se ve en él con sus datos.
- **Conclusión**, al final: qué se encontró en conjunto y hasta dónde llega con estas personas. Incluye **Para su
  informe**: frases con sus números, para adaptarlas.
- **Párrafo de método:** un párrafo para la sección de Método, escrito con lo que hizo el análisis: textos y personas, lo
  que se dejó fuera, preparación, medidas o pruebas y versiones.
- **Ayudas:** para qué sirve el análisis, cómo leer cada tabla, qué indicar en su informe y sus elecciones.
  Estos textos nunca cambian con los datos; desmarque la opción para un informe breve.

## Comparar grupos

Encuentra las palabras que un grupo dice más que otro, o que cambian entre las entrevistas de las mismas personas, y
cuánto. Los textos y su preparación funcionan como en la Descripción de los textos. **Usar las del otro análisis**
llena la caja vacía con las entrevistas que ya pegó allí.

### Qué se compara

- **Grupos de personas:** pase a **Grupo** la columna que las separa. Con entrevistas en la caja, el **ID del
  participante** une cada código con su fila. Cada persona cuenta una vez, con todas sus entrevistas juntas.
- **Entrevistas de las mismas personas:** cada persona se compara consigo misma. En la caja, diga cuál es cada
  entrevista: `### P01 | antes`, `### P01 | después`. En una columna, use **Entrevista o momento**. Las personas con un
  solo momento quedan fuera.

Con dos grupos o momentos hay una comparación; con más, cada uno se compara con el resto.

### Por qué no la keyness habitual

G² y chi-cuadrado toman cada palabra como independiente, pero las de una misma persona no lo son: alguien que repite
una palabra crea una «diferencia» entre grupos. En nuestras simulaciones, sin ninguna diferencia, su p declaró
distintas de 21 a 34 de cada 100 palabras. Aquí se barajan personas completas entre los grupos o, en los momentos,
las entrevistas de cada persona. En las mismas simulaciones fueron 5 de cada 100 o menos. G² y chi-cuadrado se pueden
mostrar, sin p.

### Palabras comparadas

- **Por 1000 palabras** y **Personas que la usan**, en cada grupo. Una palabra de pocas personas no es la manera de
  hablar de un grupo.
- **Log-razón:** el tamaño de la diferencia. 0 es el mismo uso, 1 es el doble, 2 es el cuádruple y -1 es la mitad.
- **Intervalo:** sale de la variación entre personas. No se da si un grupo no dice nunca la palabra.
- **p:** con qué frecuencia, al barajar, sale una diferencia tan clara como esta. Con pocas personas se recorren todos
  los repartos y p es exacta.
- **p corregida:** tiene en cuenta que se comparan muchas palabras. Con la *habitual*, unas 5
  de cada 100 palabras marcadas pueden ser falsas, y sirve para explorar; con la *estricta*, 5 de cada 100 es la
  probabilidad de que siquiera una sea falsa, para cuando cada palabra sostiene una conclusión.
- **Usada al menos** y **Usada por al menos** eligen las palabras sobre todos los textos, sin mirar los grupos.

En los gráficos, un punto lleno es una palabra que difiere tras la corrección.

**¿Cuántas personas?** Con menos de 4 personas por grupo, o de 6 con dos momentos, p no puede bajar de 0,05 y un aviso
lo dice. Es solo el límite aritmético: comparar muchas palabras necesita más personas.

### Similitud entre grupos

Compara todas las palabras a la vez: 1 son las mismas palabras en la misma proporción y 0, ninguna en común. Es más
baja en textos cortos, así que léala junto al valor **con las personas barajadas**. Solo uno claramente más bajo
indica que los grupos hablan de otra manera.

### Informe

- **Interpretación de sus resultados:** debajo de cada bloque, un texto escrito con sus datos. Dice qué se encontró y en
  cuántas personas, qué significa aquí, cuánto se puede confiar en ello y qué mirar después.
- **Qué muestra cada gráfico:** debajo de cada gráfico, un texto escrito con lo que se ve en él con sus datos.
- **Conclusión**, al final: qué se encontró en conjunto y hasta dónde llega con estas personas. Incluye **Para su
  informe**: frases con sus números, para adaptarlas.
- **Párrafo de método:** un párrafo para la sección de Método, escrito con lo que hizo el análisis: textos y personas, lo
  que se dejó fuera, preparación, medidas o pruebas y versiones.
- **Ayudas:** para qué sirve el análisis, cómo leer cada tabla, qué indicar en su informe y sus elecciones.
  Estos textos nunca cambian con los datos; desmarque la opción para un informe breve.

El módulo [MEDA](https://sebastien-le.github.io/medasite/index.html), de Sébastien Lê y otros, ya describía en jamovi los
grupos por sus palabras. Este análisis añade la prueba que baraja personas completas.

## Mundos léxicos

Encuentra las maneras de hablar de unos pocos textos largos, con el método de Reinert: corta los textos en segmentos y
separa, una y otra vez, los que no usan las mismas palabras. Cada clase que queda es un grupo de segmentos con un
vocabulario en común, lo que Reinert llamó un mundo léxico. No se decide nada antes sobre los temas.

Úselo con entrevistas o narraciones largas. Con respuestas cortas hay pocas palabras en cada texto y casi todo puede
caer en una sola clase; el análisis avisa si ocurre, con su causa probable. Los textos y su preparación funcionan como
en la Descripción de los textos.

### Clases

- **Clasificación.** La *simple* divide en cada paso la clase con más segmentos. La *doble* lo hace dos veces, con
  segmentos de distinta longitud, y se queda con lo que ambas ponen junto: las clases son más firmes y algunos
  segmentos quedan sin ella.
- **Número de clases.** Lo decide usted. Suba mientras pueda distinguir las clases nuevas al leerlas.
- **Árbol de las clases.** Se lee desde la izquierda: la primera división separa las dos maneras de hablar más
  alejadas. Junto a cada clase están su tamaño y sus palabras más típicas.
- **Palabras de cada clase.** *En la clase* y *En el resto* son porcentajes de segmentos que tienen la palabra. χ²
  ordena las palabras y no es una prueba: las clases se hicieron con esas mismas palabras. Cuenta segmentos, así que no
  es el mismo número que en `rainette_plot()`, que cuenta usos.
- **Mayor parte de una sola persona** avisa si una clase es la manera de hablar de alguien en particular.
- **Fragmentos típicos** (apagados): los segmentos con más palabras de su clase, uno por persona cuando se puede. Son lo que
  dijeron los participantes y se guardan en el archivo: desmarque la opción antes de compartirlo.

### Quién habla en cada clase

- **Tabla y gráfico:** cómo se reparten entre las clases los segmentos de cada texto. Con más de 30 textos, el gráfico
  muestra los grupos.
- **Comparar los grupos, o las entrevistas:** con un **Grupo**, si una clase ocupa más sitio en alguno; sin él, y con
  *Un documento es: Una entrevista*, si cambia entre las entrevistas de las mismas personas. La prueba baraja personas
  completas, o las entrevistas de cada persona, porque los segmentos de una persona se parecen entre sí. La p corregida
  (Holm) tiene en cuenta que hay varias clases.
- **Guardar en los datos:** la clase principal de cada persona, para una tabla de contingencia, y la parte de cada clase,
  para una correlación o un ANOVA. Con una fila por persona y varias entrevistas, hay una columna por entrevista.

### Cómo se forman las clases

- **Palabras de un segmento:** unas 40. El texto se corta cerca de ese número, en un punto si lo hay.
- **Unir segmentos con menos palabras útiles de:** los que tienen pocas palabras que cuenten se unen al siguiente del
  mismo texto. La interpretación repite la clasificación con un número mayor y dice cuántos segmentos siguen en la misma
  clase.
- **Dividir una clase desde** y **Palabras usadas al menos en** evitan clases diminutas y palabras que no pueden unir nada.

Las clases son las del paquete de R rainette: el código equivalente del informe da las mismas.

El método de Reinert llegó antes a jamovi con [jmvrainette](https://github.com/hgisaac/jmvrainette), de Hugo Isaac Alves
Romero.

## Temas y variables

Encuentra de qué hablan muchos textos. Un tema es un grupo de palabras que suelen aparecer en los mismos textos, y cada texto
tiene una parte de cada tema. Después dice qué temas van con las variables de las personas o cambian entre sus entrevistas.

Úselo con muchos textos, unos diez o más por cada tema: las respuestas abiertas de una encuesta o entrevistas cortadas en
segmentos. Con pocas entrevistas largas conviene más **Mundos léxicos**. Los textos y su preparación funcionan como en
**Descripción de los textos**.

### Temas

- **Número de temas.** No hay un número correcto. *Comparar varios números de temas* los forma una vez por cada número y
  muestra cuáles se sostienen cuando faltan algunas personas. Entre esos, elija aquel cuyos temas pueda distinguir al leer.
- **Palabras que vuelven (de 10).** Los temas se forman otra vez, varias veces, sin una de cada cinco personas: cuántas de las 10
  primeras palabras de cada tema regresan, en promedio. Desde 7 es firme; por debajo de 5, otra muestra podría dar otro tema.
- **Coherencia** dice si las primeras palabras de un tema se dicen en los mismos textos, y **exclusividad**, si son de ese
  tema y no de otros. Comparan modelos de los mismos textos y no tienen un valor bueno por sí mismo.
- **Palabras de cada tema.** Cuánto del tema ocupa cada una y cuánto de su uso es del tema. El orden puede ser el de las más usadas o
  **FREX** (frecuencia y exclusividad), que pone primero las que distinguen al tema.
- **Gráfico de los temas que van juntos** (apagado): la correlación entre las partes de los temas. Como las partes suman 100,
  es de esperar que algunas correlaciones queden por debajo de 0.
- **Textos típicos** (apagado): lo que dijeron los participantes donde el tema ocupa más. Se guardan en el archivo: desmarque la
  opción antes de compartirlo.

### Con qué van los temas

- **Gráfico de los temas de cada texto o grupo:** cada barra es un texto o, si hay más de 30, la media de un grupo.
- **Diferencias**, en puntos porcentuales: cuánto más de lo que dicen va al tema. Con un número, como la edad, cuánto se mueve
  cuando el número sube una desviación estándar (DE).
- **La prueba cuenta personas y no textos.** Cada persona cuenta una vez, y la p sale de barajar personas completas con el efecto
  de las demás variables en su sitio (Freedman y Lane). La prueba habitual de los modelos de temas cuenta textos: con varios
  textos por persona y ninguna diferencia real, encontró una hasta en el 25 % de los casos de nuestras simulaciones, frente al
  5 % de esta (`validation/topic_false_positives.R`).
- **Las variables no entran en el modelo.** Si entran, las puntuaciones de cada persona se acercan a las de su grupo, y la prueba
  hallaría en parte lo que el modelo había puesto.
- **Cruzar el grupo con las demás variables** pregunta si la diferencia entre grupos es igual para todos.
- **Tiempo.** Con *Un documento es: Una entrevista*, el cambio entre entrevistas se prueba dentro de cada persona, y también si
  difiere según las variables.
- **Guardar en los datos:** el tema principal y la parte de cada tema, para una correlación, una regresión o un ANOVA.

### Cómo se forman los temas

- **Cortar los textos largos en segmentos.** En una entrevista larga se habla de todo y los temas no se pueden separar. La puntuación
  de cada texto es la media de sus segmentos, según sus palabras.
- **Palabras usadas en al menos:** una palabra de un solo texto no puede unir dos textos.

Los temas son los del paquete de R stm con la misma semilla: el código equivalente del informe da los mismos.

## Constructos guiados

Mide cuánto habla cada texto de lo que usted busca. Usted escribe unas pocas palabras de cada constructo, sus **palabras
semilla**; el programa halla las otras que se dicen con ellas y da a cada texto una puntuación en cada constructo. Después dice qué
constructos van con las variables de las personas, cambian entre sus entrevistas o cambian del principio al final del texto.

Úselo cuando la teoría le dice qué buscar: autonomía, apoyo, estigma. Si quiere que los textos digan qué hay en ellos, use
**Temas y variables** o **Mundos léxicos**. Los textos y su preparación funcionan como en **Descripción de los textos**.

Para probarlo: *Insertar entrevistas de ejemplo* escribe también tres constructos con sus palabras semilla, si usted no ha
escrito ninguno.

### Constructos

- **Constructo y palabras semilla.** Un nombre y sus palabras, separadas por comas. Un asterisco vale por cualquier terminación:
  `decid*`. Son palabras sueltas. Una palabra semilla siempre se cuenta, aunque la tengan pocos textos o sea una palabra vacía.
- **Cómo elegirlas.** Palabras que usarían los participantes y no las de la teoría. Cuatro o más por constructo, y ninguna en
  dos.
- **Tabla de las palabras semilla:** qué halla cada una, cuántas veces y en cuántas personas. Mírela primero: un asterisco también
  puede hallar lo que usted no quería.
- **Palabras de cada constructo.** Las que más espacio ocupan. *Semilla* es una palabra suya; *Añadida*, una que el modelo sumó
  porque se dice con ellas.
- **Acuerdo con sus semillas:** la correlación entre la puntuación de cada texto y el porcentaje de sus palabras que son
  semillas. Cerca de 0, el modelo usó ese lugar para otro asunto.
- **Estabilidad:** el modelo usa números al azar. Se ajusta varias veces, y esta es la correlación media entre las puntuaciones que
  se muestran y las de las demás. Desde 0.80 apenas cambian; por debajo de 0.60, no compare personas con ellas.
- **Textos típicos** (apagado): lo que dijeron los participantes donde el constructo ocupa más. Se guardan en el archivo: desmarque
  la opción antes de compartirlo.

La puntuación dice cuánto se habla de un constructo, y no si la persona lo tiene.

### Con qué van los constructos

El gráfico de cada texto o grupo, las diferencias con su intervalo y la prueba por personas funcionan como en **Temas y
variables**: cada persona cuenta una vez. Solo se prueban los constructos, y no los temas libres.

### Textos cortados en segmentos

- **Cortar los textos largos en segmentos** (encendido): en una entrevista entera se habla de todo. La puntuación de cada texto es la
  media de sus segmentos, según sus palabras. Una respuesta corta queda entera.
- **Cambios del principio al final de los textos** (apagado): cada texto se divide en tres partes, y el cambio de la primera a la
  última se prueba dentro de cada persona. Necesita tres segmentos por texto. En una entrevista, el orden de las preguntas puede
  producir por sí solo este cambio.
- **Tener en cuenta el segmento anterior** (apagado): la versión secuencial de seededlda. Lo que sigue suele continuar con el mismo
  asunto, y eso ayuda con los segmentos cortos.

### Cómo se forman los constructos

- **Temas libres para el resto:** donde el modelo pone lo que no es de ningún constructo. Con 0, los constructos se llevan también lo
  que no es suyo.
- **Peso de las palabras semilla:** cuánto se aferra el modelo a ellas. 0.01 es el valor habitual de seededlda.
- **Repeticiones con otros números al azar.** La ejecución que se muestra es la que más se parece a las demás. En nuestras pruebas
  con los relatos de ejemplo, entre el 2 % y el 20 % de las ejecuciones sueltas perdió un constructo, y ninguna de las 80 elegidas
  así (`validation/construct_runs.R`). Es una de las ejecuciones de seededlda y no un promedio: el código equivalente del informe
  da los mismos números.

## Emociones y categorías

Cuenta cuánto usa cada texto las palabras de un diccionario que usted trae: emociones o cualquier otro conjunto de categorías. Separa lo
que se niega, dice cuánto del texto reconoce el diccionario y después qué categorías van con las variables de las personas, cambian
entre sus entrevistas o cambian del principio al final del texto.

Úselo cuando sabe qué palabras cuentan en cada categoría, o tiene un diccionario publicado con permiso para usarlo. Si solo conoce
algunas de las palabras, use **Constructos guiados**. Los textos y su preparación funcionan como en **Descripción de los textos**.

**El módulo no trae ningún diccionario.** Los más conocidos piden no redistribuirse. *Insertar diccionario de ejemplo* escribe uno corto,
hecho para los textos de ejemplo: no está validado, y sirve para aprender y no para concluir.

### Diccionario

Se puede escribir o pegar de cualquiera de estas formas:

```
Tristeza (-): trist*, llor*, me siento mal
Alegría (+): alegr*, feliz, risa*
```

- Una categoría por línea, con sus palabras separadas por comas; o su nombre tras `#`, y las palabras en las líneas de debajo.
- Dos columnas copiadas de una hoja de cálculo, palabra y categoría. Una tercera columna con 0 deja fuera la palabra.
- El contenido de un archivo `.dic` de LIWC, si tiene licencia para usarlo.

- **Un asterisco** vale por cualquier terminación. Se admiten **expresiones** de varias palabras: *me siento mal*.
- **(+) y (-)** tras el nombre dicen que la categoría es agradable o desagradable. Solo hacen falta para el balance.
- **Ignorar las tildes** (apagado): en español una tilde puede cambiar la palabra. Márquelo si los textos se escribieron sin cuidarlas.

### Palabras negadas

*No tuve miedo* no habla con miedo. Una palabra se toma como negada cuando *no*, *nunca*, *sin* o una parecida va unas palabras antes,
sin puntuación en medio; *No, estoy feliz* no niega nada. Usted elige cuántas palabras alcanza una negación, qué otras palabras
niegan y qué se hace con lo negado: no cuenta en ninguna categoría (lo habitual), cuenta del otro lado del balance, o cuenta como lo
demás.

Es una regla sencilla y falla con algunas frases. **Palabras en su pasaje** (apagado) muestra algunos usos, primero los negados. Se
guardan en el archivo: desmarque la opción antes de compartirlo.

### Categorías

- **Categorías:** usos por cada 100 palabras, personas que la usan, usos negados y cuántas de sus entradas están en los textos.
- **Cuánto reconoce el diccionario**, de todas las palabras y sin las palabras vacías.
- **Palabras frecuentes que no tiene:** para completar el diccionario. Hágalo antes de mirar las diferencias entre grupos.
- **Palabras de cada categoría:** cuáles hay detrás de cada número. Si una sola es casi toda la categoría, lo que se mide es esa palabra.

Las cuentas son las de `quanteda::tokens_lookup()`, con cada palabra contada una vez en cada categoría.

### Con qué van las categorías

El gráfico de cada texto o grupo, las diferencias con su intervalo y la prueba por personas funcionan como en **Temas y variables**:
cada persona cuenta una vez.

**Del principio al final de los textos:** cada texto se divide en tres partes con el mismo número de palabras, y el cambio de la primera a
la última se prueba dentro de cada persona. Con un grupo, se prueba también si los grupos cambian de manera distinta: cuando unas
historias mejoran y otras empeoran, el cambio del conjunto es cero. En una entrevista, el orden de las preguntas puede producir por
sí solo este cambio. Un texto necesita 30 palabras.

### Informe de las categorías

- **Interpretación de sus resultados**, bajo cada bloque, y **qué muestra cada gráfico**, bajo cada gráfico: escritas con sus datos.
- **Conclusión**, al final, con **Para su informe**: frases con sus números, para adaptarlas.
- **Párrafo de método**, para la sección de Método, escrito según lo que hizo el análisis.
- **Ayudas:** cómo leer cada tabla, qué informar y sus elecciones. Estos textos no cambian con los datos.
- **Guardar:** la puntuación de cada categoría, el balance y el porcentaje reconocido, como columnas de los datos.

Un diccionario cuenta palabras. No entiende la ironía, y no dice lo que siente una persona ni si tiene un trastorno.

El módulo [wowordcount](https://github.com/gdc0000/wowordcount), de Gabriele Di Cicco, ya contaba en jamovi las palabras de
un diccionario propio. Si solo hacen falta los recuentos y porcentajes, basta con él.

## Caso único

Sigue a una persona, o a unas pocas, sesión tras sesión: cómo cambia lo que dicen, o una puntuación, de una línea base a las fases que vienen
después, como un tratamiento, un curso o una situación nueva.

Úselo cuando tiene muchas sesiones de pocas personas. Con dos o tres entrevistas de muchas personas, use **Emociones y categorías**, que
compara los momentos por personas.

### Sesiones

- **En la caja:** cada sesión se abre con su persona, su número y su fase: `### P01 | 8 | B`. *Insertar entrevistas de ejemplo* escribe las
  de tres personas.
- **En los datos:** una fila por sesión, con su texto o su puntuación en una columna, la fase en **Fase** y, si las filas no van en orden, el
  número o la fecha en **Sesión**. Con **ID del participante**, varias personas.
- **La línea base** es la fase de la primera sesión de cada persona. Cada otra fase se compara con la línea base anterior.

### Qué se mide

Una medida cada vez: el porcentaje de palabras de una categoría que usted escribe, el número de palabras dichas, la variedad del vocabulario
(MATTR) o una puntuación de los datos, como una escala o las columnas que guardan otros análisis. Con **Qué se esperaba** se da la dirección del
cambio antes de mirar los datos.

### Resultados

- **Fases:** sesiones, media, desviación estándar, mediana, rango y cambio por sesión de cada persona y fase.
- **Tamaño del cambio:** diferencia de medias, porcentaje de cambio y diferencia de medias estandarizada, con su intervalo.
- **Solapamiento:** NAP y Tau-BC, que quita primero la tendencia de la línea base. Son los de `SingleCaseES`.
- **Regresión por fases:** tendencia de la línea base, salto al empezar la fase y cambio de la tendencia, con `scan`.
- **Prueba de aleatorización:** solo si el inicio de la fase se sorteó. Con una persona y cinco sesiones al menos por fase hacen falta 29
  sesiones para llegar a p = .05.
- **Palabras que más cambian:** de la línea base a las fases, solo para describir.

Con menos de tres sesiones en una fase solo se dan las medias; se recomiendan cinco.

### Qué permite concluir

Con un solo cambio en una persona se puede decir que cambió, y no qué lo causó. Para atribuirlo a la fase hay que verlo tres veces: volviendo a
la línea base o con tres personas que empiezan en momentos distintos. El informe describe cómo habla cada persona: no es un diagnóstico ni una
mejoría clínica.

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
