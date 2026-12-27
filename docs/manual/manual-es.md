# Manual de NarrativeLab

Un caso resuelto por análisis, con los datos de ejemplo del módulo. Todos los textos son **sintéticos**: ninguna persona real dijo nada de esto
(`data/README.md`). Las cifras se obtienen con `LANGUAGE=es Rscript tools/manual_cases.R es` y con la versión 0.9.0.

## Cómo empezar

1. Abra un archivo de ejemplo: en jamovi, **Abrir › Biblioteca de datos › NarrativeLab**.
2. En la pestaña de análisis, abra el menú **Narrative Lab** y elija el análisis.
3. Elija **Dónde están los textos**: «Una columna de los datos» para estos archivos. Las entrevistas también se pueden pegar en la caja
   (`### P01` abre a cada persona; `E:` pregunta y `P:` responde).
4. Ponga la columna de texto en **Texto** y el código de la persona en **ID del participante**. Sin ID, cada fila cuenta como una persona.
5. En **Idioma de los textos** elija el de los textos, que puede no ser el de jamovi.

Cada informe tiene bloques **Interpretación**, que hablan de sus datos, y **Guías**, que son texto fijo (se ocultan con «Ayudas» en Contenido del
reporte). Termina con una conclusión, un párrafo de método y el código equivalente.

## 1. Guía de métodos

**Pregunta:** ¿qué análisis uso para saber de qué hablan 300 respuestas sobre el teletrabajo?

Archivo *Respuestas sobre el trabajo desde casa*. Texto `respuesta`, ID `id`. En **¿Qué quiere saber?** elija «De qué hablan muchos textos».

La guía cuenta 296 textos de 296 personas, con 7491 palabras que no son vacías, y recomienda **Temas y variables**. El mapa dice además que los
textos alcanzan para casi todo, pero no para Caso único, porque nadie tiene seis sesiones.

**Cuidado:** la guía cuenta palabras; no sabe si los textos hablan de lo que usted estudia.

## 2. Descripción de los textos

**Pregunta:** ¿cómo son estas respuestas?

Mismo archivo. Grupo `modalidad`; active la legibilidad.

El corpus tiene 296 documentos y 14787 palabras, 600 distintas; 4 personas no escribieron. Las más usadas son *casa, familia, trabajo, ahora,
mejor*. La mediana es de 50 palabras por texto, la diversidad (MATTR, ventana de 50) de 0.81 y la legibilidad (INFLESZ) de 79, bastante fácil.

**Cómo leerlo:** la diversidad depende de la longitud; compare textos parecidos o use MATTR. Ninguna palabra la dice la mitad de las personas, así
que no hay un vocabulario común que describir.

## 3. Palabras en contexto

**Pregunta:** ¿de qué hablan las personas cuidadoras cuando hablan de la noche?

Archivo *Entrevistas con personas cuidadoras*. Texto `respuesta`, ID `participante`. En la búsqueda escriba `noche*`.

«noche*» aparece 21 veces, en 7 de las 8 personas. Cerca de ella, dos personas o más dicen *teléfono* (3 veces) y *miedo* (2 veces). La red une 23
palabras en 7 comunidades.

**Cuidado:** las palabras cercanas no son lo que la gente quiere decir. Active los fragmentos y léalos; antes de compartirlos, compruebe que no
identifican a nadie.

## 4. Comparar grupos

**Pregunta:** ¿hablan igual quienes trabajan en remoto y en modalidad híbrida?

Archivo de respuestas. Texto `respuesta`, ID `id`, grupo `modalidad`.

Difieren 3 de 428 palabras tras la corrección, todas más dichas en remoto: *olvidó*, *hablar* y *cara*. La similitud del conjunto es 0.87; con las
mismas personas barajadas sería de cerca de 0.94 (p = .001).

**Cómo leerlo:** la prueba cuenta personas y no palabras. El grupo no tiene por qué ser la causa: sus personas pueden diferir en otras cosas.

## 5. Mundos léxicos

**Pregunta:** ¿qué formas de hablar hay en ocho entrevistas largas?

Archivo de entrevistas. Texto `respuesta`, ID `participante`, 4 clases.

Salen 146 segmentos en 4 clases: el cuidado del cuerpo (25 %: *pongo, doy, cama*), la salud (23 %: *seguro, consulta, receta*), lo que se siente
(25 %: *culpa, sentí, tristeza*) y el dinero y el trabajo (27 %: *sueldo, pago, turnos*). Los nombres de las clases los pone quien investiga.

**Cuidado:** con segmentos de otro largo solo el 71 % sigue en la misma clase. Tome las clases como una propuesta y confírmelas leyendo.

## 6. Temas y variables

**Pregunta:** ¿de qué hablan y qué cambia con la modalidad?

Archivo de respuestas. Texto `respuesta`, ID `id`, variable `modalidad`, 5 temas.

Los temas son: casa y familia (33 %), compañeros y distancia (23 %), internet y programas (17 %), libertad (15 %) y jefe y carga (12 %). El de
compañeros pesa 20.4 puntos más en remoto (IC de 13.0 a 27.8; p corregida = .001) y el de jefe y carga, 8.3 puntos más en híbrido (IC de 2.3 a
14.2; p = .035). Al quitar una de cada cinco personas vuelven 8.2 de cada 10 palabras de cada tema.

**Cuidado:** un tema es un grupo de palabras que aparecen juntas, no una idea de una persona. Nómbrelo después de leer sus textos.

## 7. Constructos guiados

**Pregunta:** ¿cuánto hablan de autonomía, competencia y vínculo quienes cuentan una mudanza?

Archivo *Relatos sobre mudarse a otra ciudad*. Texto `relato`, ID `id`, variable `trayectoria`. Constructos:

- Autonomía: `decid*, eleg*, elij*, escog*, libertad`
- Competencia: `aprend*, logr*, resolv*, resuelv*, consegu*, consig*`
- Vínculo: `amig*, vecin*, familia, compañer*`

Autonomía ocupa el 27 % de lo dicho, Competencia el 25 % y Vínculo el 23 %. El informe **avisa** de que en Competencia se hallaron menos de 4
palabras semilla y de que no conviene concluir todavía sobre ella. Así se usa el aviso: se añaden palabras que las personas dicen y se vuelve a
calcular. No hay diferencias claras con la trayectoria (menor p corregida = .994).

## 8. Emociones y categorías

**Pregunta:** ¿qué emociones aparecen en los relatos y cambian según la trayectoria?

Archivo de relatos. Texto `relato`, ID `id`, variable `trayectoria`. Pulse **Insertar diccionario de ejemplo** (no está validado: es para aprender).

El diccionario reconoce el 7.8 % de las palabras (15.1 % sin las vacías). Alegría 2.1 de cada 100 palabras, Tristeza 1.6, Miedo 1.2, Enojo 0.9,
Afecto 0.8, Calma 0.7 y Culpa 0.1; 49 de 818 usos estaban negados. El total de cada relato no difiere entre trayectorias, pero el **recorrido**
dentro del texto sí: unos van de lo desagradable a lo agradable y otros al revés.

**Cuidado:** dice qué palabras se usan, no lo que siente cada persona. Con textos de unas 86 palabras, fíese de las medias de los grupos.

## 9. Caso único

**Pregunta:** ¿baja el malestar de tres personas al empezar un taller en semanas distintas?

Archivo *Sesiones por fases*. Texto `diario`, ID `caso`, sesión `semana`, fase `fase`. Categoría «Malestar» con
`agobi*, insomnio, ansiedad, angusti*, cansancio, agotamiento, tensión, llor*, lloré, miedo, preocup*, presión, irritable, desbord*`. Se esperaba
que bajara, y el inicio se sorteó.

El malestar bajó en las 3: de 4.8 a 1.9 (NAP 1.00), de 3.6 a 1.5 (NAP 0.98) y de 3.6 a 3.0 (NAP 0.73, con poco cambio). La prueba de
aleatorización da p = .016. Como cada persona empieza en una semana distinta, el diseño permite atribuir el cambio a la fase.

**Cuidado:** se mide cómo habla cada persona. No es un diagnóstico ni una mejoría clínica.

## Si algo no sale

- **«Ninguna palabra de las categorías está en los textos»:** revise el idioma y las terminaciones (`llor*` encuentra *lloraba*).
- **Caracteres raros al abrir un CSV:** guárdelo en UTF-8 con BOM.
- **Jamovi no responde con muchos textos:** baje las repeticiones; los textos pegados en la caja llegan hasta 900 KB.
- **No aparece una tabla:** revise las casillas del panel y el aviso de arriba del informe.
