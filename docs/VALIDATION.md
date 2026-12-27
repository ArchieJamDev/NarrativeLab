# Validation / Validación

What was checked by simulation. Each script is run from the root with the module installed, and writes its CSV beside it.
ES: Lo que se comprobó por simulación. Cada script se ejecuta desde la raíz con el módulo instalado y escribe su CSV al lado.

| Question / Pregunta | Script | Result / Resultado |
|---|---|---|
| False positives of Compare Groups / Falsos positivos de Comparar grupos | `validation/compare_false_positives.R` | With no difference, p ≤ 0.05 in 5 % of the words or fewer; the usual G² gives 21 to 34 %. |
| False positives of topics and variables / De temas y variables | `validation/topic_false_positives.R` | About 5 % with the test by people; about 20 to 25 % with the usual one of stm. |
| Constructs lost by chance / Constructos perdidos por azar | `validation/construct_runs.R` | A single run of seededlda loses a construct in 2 to 20 % of the cases; the run the module keeps, in 0 of 80. |
| How many texts the models need / Cuántos textos hacen falta | `validation/sample_size.R` | The limits of the warnings and of the Method Guide. Made with four clearly different topics, so they are a minimum. |
| Regression of Single Case with no change / Regresión de Caso único sin cambio | `validation/single_case.R` | With sessions that resemble each other (autocorrelation 0.3 to 0.5), the ordinary regression finds a change in 9 to 25 % of the series. |

Known limits / Límites conocidos: the shares of topics, constructs and classes are estimates and their tests do not carry that uncertainty;
segments of one person are used as separate units to form classes, topics and constructs (the tests at the end are by people); no correction
covers a whole table of effects.
ES: las partes de temas, constructos y clases son estimaciones y sus pruebas no cargan esa incertidumbre; los segmentos de una persona se usan
como unidades separadas para formar clases, temas y constructos (las pruebas finales son por personas); ninguna corrección cubre una tabla de
efectos entera.
