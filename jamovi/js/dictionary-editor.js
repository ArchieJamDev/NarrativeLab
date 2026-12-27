'use strict';

// -----------------------------------------------------------------------------
// NarrativeLab
// Copyright (C) 2026 Arquímedes De León Chacón Chacón
// This file is part of NarrativeLab; see the GNU General Public License v3.0 or
// later in the LICENSE file.
// -----------------------------------------------------------------------------

// -----------------------------------------------------------------------------
// The box of the dictionary: a plain text area, whose text goes to the hidden option `dictionary`. A `TextBox` of jamovi has a single line,
// and a list pasted from a spreadsheet would lose its line breaks and join its words. Used by interviews-editor.js, which has the events
// of the panel.
// ES: La caja del diccionario: un área de texto, cuyo contenido va a la opción oculta `dictionary`. Un `TextBox` de jamovi tiene una sola
// línea, y una lista pegada de una hoja de cálculo perdería sus saltos y juntaría sus palabras. Lo usa interviews-editor.js, que tiene los
// eventos del panel.
// -----------------------------------------------------------------------------

const examples = require('./example-dictionaries');
const room = require('./room');

const PAUSE = 2000;            // milliseconds without typing before the text is written

const has = (ui) => ui.dictionaryEditor !== undefined;
const read = (ui) => String(ui.dictionary.value() || '');
const area = (ui) => ui.dictionaryEditor.el.querySelector('textarea');

// `changed` writes the two boxes together, within their room (interviews-editor.js).
// ES: `changed` escribe las dos cajas juntas, dentro de su sitio (interviews-editor.js).
let state = { ui: undefined, timer: undefined, changed: undefined };

// A text over its limit is not sent, and the line under the box says so.
// ES: Un texto que supera su límite no se envía, y la línea bajo la caja lo dice.
const save = function() {
    clearTimeout(state.timer);
    state.timer = undefined;
    let ui = state.ui;
    let over = room.bytes(area(ui).value) > room.DICTIONARY;
    let $said = ui.dictionaryEditor.el.querySelector('.nl-size');
    $said.textContent = over ? _('This dictionary is too long for jamovi and has not been read. Leave only the categories that you need.') : '';
    if (state.changed !== undefined)
        state.changed();
    allowExample(ui);
};

const allowExample = (ui) => ui.insertDictionary.setPropertyValue('enable', area(ui).value.trim() === '');

module.exports = {

    has: has,

    text: (ui) => area(ui).value,

    creating: function(ui) {
        let $contents = ui.dictionaryEditor.el;
        Object.assign($contents.style, {
            width: '100%', minWidth: '280px', boxSizing: 'border-box', display: 'flex', flexDirection: 'column' });
        let $text = document.createElement('textarea');
        $text.spellcheck = false;
        $text.setAttribute('aria-label', _('Dictionary'));
        $text.placeholder = _('Joy (+): happ*, joy, laugh*') + '\n' + _('Fear (-): afraid, fear*');
        Object.assign($text.style, {
            width: '100%', height: '150px', boxSizing: 'border-box', resize: 'vertical', border: '1px solid #AAAAAA', padding: '4px 6px',
            fontFamily: "Consolas, 'Courier New', monospace", fontSize: '13px', lineHeight: '1.4' });
        let $said = document.createElement('div');
        $said.className = 'nl-size';
        $said.setAttribute('role', 'status');
        Object.assign($said.style, { width: '0', minWidth: '100%', whiteSpace: 'normal', fontSize: '11px', color: '#B00020', margin: '2px 0' });
        $contents.appendChild($text);
        $contents.appendChild($said);
    },

    loaded: function(ui, changed) {
        state.ui = ui;
        state.changed = changed;
        let $text = area(ui);
        $text.addEventListener('input', () => {
            clearTimeout(state.timer);
            state.timer = setTimeout(save, PAUSE);
        });
        $text.addEventListener('paste', () => setTimeout(save, 0));
        $text.addEventListener('blur', save);
        // jamovi reads some keys in its own panel (Enter, arrows): in this box they belong to the text.
        // ES: jamovi lee algunas teclas en su panel (Intro, flechas): en esta caja son del texto.
        $text.addEventListener('keydown', (event) => event.stopPropagation());
        this.show(ui);
    },

    // One box is shared by all the analyses of the session: it shows the text of the one in the panel.
    // ES: Una sola caja la comparten los análisis de la sesión: muestra el texto del que está en el panel.
    show: function(ui) {
        if (state.timer !== undefined && state.ui !== ui)
            save();
        state.ui = ui;
        let $text = area(ui);
        if ($text.value !== read(ui) && document.activeElement !== $text)
            $text.value = read(ui);
        allowExample(ui);
    },

    // The words of the user are never replaced.
    // ES: Las palabras del usuario nunca se sustituyen.
    insertExample: function(ui) {
        if (area(ui).value.trim() !== '')
            return;
        state.ui = ui;
        area(ui).value = examples[ui.language.value()] || examples.es;
        save();
    }
};
