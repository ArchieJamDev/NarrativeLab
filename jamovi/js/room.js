'use strict';

// -----------------------------------------------------------------------------
// NarrativeLab
// Copyright (C) 2026 Arquímedes De León Chacón Chacón
// This file is part of NarrativeLab; see the GNU General Public License v3.0 or
// later in the LICENSE file.
// -----------------------------------------------------------------------------

// -----------------------------------------------------------------------------
// The room of the boxes. jamovi sends every option to R in one message, and its engine loses a message of more than 1 MB without an error:
// the limit is for the sum of the boxes, with room left for the other options and for the envelope. It has no dependencies, so that
// tests/js/room.test.js runs it with node alone.
// ES: El sitio de las cajas. jamovi envía todas las opciones a R en un solo mensaje, y su motor pierde sin error un mensaje de más de 1 MB:
// el límite es para la suma de las cajas, con margen para las demás opciones y el envoltorio. No tiene dependencias, para que
// tests/js/room.test.js lo ejecute solo con node.
// -----------------------------------------------------------------------------

const TOTAL = 900 * 1024;           // bytes of all the boxes together
const DICTIONARY = 300 * 1024;      // bytes of the dictionary alone

const bytes = (text) => new TextEncoder().encode(text).length;

// What of each box is sent. A box that does not fit is sent empty, so that no result of an older text stays on screen as if it were of
// this one. When the two fit alone and not together, the interviews are the ones held back: without them there is no result at all.
// ES: Qué se envía de cada caja. La que no cabe se envía vacía, para que no quede en pantalla un resultado de otro texto como si fuera de
// este. Cuando las dos caben por separado y no juntas, se retienen las entrevistas: sin ellas no hay ningún resultado.
const fit = function(interviews, dictionary) {
    let size = bytes(interviews);
    let words = bytes(dictionary);
    let dictionaryOver = words > DICTIONARY;
    let total = size + (dictionaryOver ? 0 : words);
    let over = total > TOTAL;
    return {
        interviews: over ? '' : interviews,
        dictionary: dictionaryOver ? '' : dictionary,
        size: size, words: words, total: size + words, excess: Math.max(0, total - TOTAL),
        over: over, dictionaryOver: dictionaryOver
    };
};

// The changes in the order that keeps every message small: what shrinks goes first.
// ES: Los cambios en el orden que mantiene pequeño cada mensaje: primero lo que encoge.
const ordered = function(changes) {
    return changes.filter((one) => one.before !== one.after)
        .sort((a, b) => (bytes(a.after) - bytes(a.before)) - (bytes(b.after) - bytes(b.before)));
};

module.exports = { TOTAL: TOTAL, DICTIONARY: DICTIONARY, bytes: bytes, fit: fit, ordered: ordered };
