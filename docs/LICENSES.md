# Licences of what NarrativeLab uses

NarrativeLab is distributed under the GPL, version 3 or later. This file answers, for every
library and every language resource, whether the module may carry it. A library or a resource
does not enter the module before it has a line here (`tests/testthat/test-audit.R` checks the
libraries).

Checked on 2026-12-25. The licences are the ones that each package declares in jamovi's copy of
CRAN (Posit snapshot of 2026-05-11, R 4.6). This is the reading of the authors of the module, not
legal advice.

## Libraries that the module calls

| Library | Version in jamovi's copy | Licence | Answer |
| --- | --- | --- | --- |
| ggplot2 | 4.0.3 | MIT | Yes; jamovi already brings it |
| igraph | 2.3.1 | GPL (>= 2) | Yes; jamovi already brings it |
| jmvcore | brought by jamovi | GPL (>= 2) | Yes; jamovi already brings it |
| Matrix | brought by R | GPL (>= 2) | Yes; it comes with R, and quanteda already uses it |
| quanteda | 4.4 | GPL-3 | Yes |
| quanteda.textstats | 0.97.2 | GPL-3 | Yes |
| R6 | brought by jamovi | MIT | Yes; jamovi already brings it |
| rainette | 0.3.3 | GPL (>= 3) | Yes |
| scan | 0.68 | GPL (>= 3) | Yes |
| seededlda | 1.4.3 | GPL-3 | Yes |
| SingleCaseES | 0.7 | GPL-3 | Yes |
| stm | 1.3.8 | MIT | Yes |
| stringi | brought by quanteda | BSD 3 clauses (and ICU) | Yes; quanteda already uses it |

## Libraries that they bring with them

| Licence | Packages | Answer |
| --- | --- | --- |
| MIT, BSD, Apache 2.0, MPL 2.0 | data.table, foreach, gridtext, iterators, RSpectra, shiny, SnowballC, sourcetools, stopwords, viridis | Yes |
| LGPL (>= 2.1) | lda | Yes |
| GPL (>= 2), GPL-2 or GPL-3, GPL-3, GPL (>= 3) | dendextend, ggwordcloud, gridExtra, httpuv, jpeg, miniUI, nsyllable, png, progressr, proxyC, shape, xtable | Yes |
| GPL-2 | fastmatch, glmnet, ISOcodes, slam | Yes, with the note below |

**The four GPL-2 packages.** They declare version 2 without "or later", which on paper does not
combine with version 3. quanteda (GPL-3) needs fastmatch and stm needs glmnet and slam, so this comes
with the libraries and is how CRAN distributes them. The .jmo carries each one
as a separate and unmodified package, with its own licence. NarrativeLab must never copy code from
them.

## JavaScript in the panel

| Component | Licence | Answer |
| --- | --- | --- |
| [brace](https://registry.npmjs.org/brace/-/brace-0.11.1.tgz) 0.11.1, a build of the Ace editor, in `jamovi/js/node_modules/brace` | MIT (brace), BSD 3 clauses (Ace) | **Yes**. The same unchanged files as in ItemSemanticLab: `package.json`, `LICENSE`, `README.md`, `index.js` and `mode/text.js` |

## Language resources

| Resource | Licence | Answer |
| --- | --- | --- |
| Stop words in Spanish and English: [Snowball](https://github.com/snowballstem/snowball/blob/master/COPYING) lists, in `R/stopword-lists.R` | BSD, 3 clauses | **Yes**, with its notice, which is in the file |
| NRC emotion lexicon | [Free for non-commercial research and education; its page asks not to redistribute it](https://saifmohammad.com/WebPages/NRC-Emotion-Lexicon.htm) | **No**, until its author gives written permission. Until then the user brings a dictionary. syuzhet, which carries it, is not a dependency |
| Spanish lemmas: dictionary of [FreeLing](https://github.com/TALP-UPC/FreeLing/blob/master/COPYING), from the Spanish Resource Grammar (Universitat Pompeu Fabra) | [LGPL for linguistic resources](https://github.com/TALP-UPC/FreeLing/blob/master/LICENSES/LGPLLR.license) | **Yes**. Its section 4 allows a package that contains it to be distributed under the terms we choose, if they allow modification |
| English lemmas: exception lists and word lists of [WordNet 3.0](https://wordnet.princeton.edu/license-and-commercial-use) | WordNet licence: use, copy, modify and distribute for any purpose, keeping the notice | **Yes** |
| [lemmatization-lists](https://github.com/michmech/lemmatization-lists) (Spanish and English) | [ODbL](https://www.gnu.org/licenses/license-list.html) | **Not used**. The FSF lists the ODbL as incompatible with the GPL, though it accepts it for data. Its Spanish list comes from FreeLing, so the module goes to the source, whose terms are clear |
| [UniMorph](https://github.com/unimorph/spa) (Spanish and English) | CC BY-SA 3.0 | **Not used**. The licence could be solved, but it has no form of common verbs such as *tener* or *venir* |

What to do when the lemma tables enter the module:

- Keep each table as a file of its own in `inst/`, never inside the code, with the text of its
  licence and a note of what was changed and when.
- Name both resources in the help and in the reproducibility record when lemmas are used.
- Keep in the repository the script that makes the tables from the original files.

Size, measured on 2026-12-25: the Spanish table has 491,681 forms that change, 10,881 of them with
more than one possible lemma (*siento*: *sentar* or *sentir*), and takes 1.1 MB compressed.

---

# Licencias de lo que usa NarrativeLab

NarrativeLab se distribuye con la GPL, versión 3 o posterior. Este archivo responde, por cada
librería y cada recurso lingüístico, si el módulo puede llevarlo. Nada entra en el módulo sin tener
aquí su línea. Es la lectura de los autores del módulo, no asesoría legal.

- **Librerías:** todas se pueden incluir. Cuatro que llegan como dependencias (fastmatch, glmnet,
  ISOcodes y slam) declaran GPL-2 sin «o posterior», que en teoría no se combina con la versión 3.
  Vienen así con quanteda y stm, y así las distribuye CRAN; van como paquetes
  separados y sin modificar, y NarrativeLab no debe copiar su código.
- **Palabras vacías:** listas Snowball (BSD), dentro del módulo y con su aviso.
- **Diccionario NRC:** no se incluye hasta tener permiso escrito de su autor. Mientras tanto, el
  usuario aporta su diccionario.
- **Lemas en español:** diccionario de FreeLing (Universitat Pompeu Fabra), con licencia LGPL para
  recursos lingüísticos, que permite incluirlo en un paquete con otros términos.
- **Lemas en inglés:** WordNet 3.0, que permite usarlo, modificarlo y distribuirlo conservando su
  aviso.
- **No se usan** lemmatization-lists, porque la FSF considera la ODbL incompatible con la GPL y su
  lista española procede de FreeLing, ni UniMorph, que no tiene ninguna forma de verbos comunes como
  *tener* o *venir*.
