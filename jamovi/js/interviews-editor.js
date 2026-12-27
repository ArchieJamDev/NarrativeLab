'use strict';

// -----------------------------------------------------------------------------
// NarrativeLab
// The box where the interviews are pasted. R/transcripts.R explains how they are written.
//
// Copyright (C) 2026 Arquímedes De León Chacón Chacón
//
// This file is part of NarrativeLab; see the GNU General Public License v3.0 or later in
// the LICENSE file. It bundles the Ace editor through the npm package `brace` (MIT licence;
// Ace is BSD-3-Clause), see docs/LICENSES.md.
// -----------------------------------------------------------------------------

// -----------------------------------------------------------------------------
// Adapted from the item editor of ItemSemanticLab. jamovi has no control for several lines
// of text, so an empty `CustomControl` (`interviewsEditor`) holds an Ace editor, and the
// text is kept in the hidden option `transcripts`, which has no control of its own. The
// numbers of its lines are the ones that the notices of the results name.
//
// Two things differ from ItemSemanticLab, because interviews are long:
//  - The text is written on pasting and after a pause in the typing, not only on leaving
//    the box: a file saved with the cursor still inside must hold the interviews.
//  - There is a limit. jamovi sends the options to its R engine in one message, and the
//    engine drops the messages of more than 1 MB (the default of nanomsg, checked on
//    2026-12-26): the analysis would wait forever, without an error. A longer text stays
//    in the box, is not sent, and a line under the box says so.
//
// ES: Adaptado del editor de ítems de ItemSemanticLab. jamovi no tiene un control de varias
// líneas, así que un `CustomControl` vacío contiene un editor Ace y el texto se guarda en la
// opción oculta `transcripts`. Los números de línea son los que nombran los avisos.
// Dos diferencias, porque las entrevistas son largas: el texto se escribe al pegar y tras una
// pausa al teclear, no solo al salir de la caja; y hay un límite, porque jamovi envía las
// opciones a R en un solo mensaje y el motor descarta los de más de 1 MB: el análisis
// esperaría para siempre, sin error. Un texto más largo se queda en la caja, no se envía, y
// una línea bajo la caja lo dice.
// -----------------------------------------------------------------------------

const ace = require('brace');
require('brace/mode/text');
const examples = require('./example-interviews');
const dictionary = require('./dictionary-editor');
const room = require('./room');

// Seed words for the example interviews: only Guided Constructs has a place for them.
// ES: Palabras semilla para las entrevistas de ejemplo: solo Constructos guiados tiene dónde ponerlas.
const exampleConstructs = {
    es: [
        { name: 'Rutina de cuidado', words: 'cama, baño, pastilla*, desayun*, lavo, ropa, silla' },
        { name: 'Sistema de salud', words: 'médic*, hospital, cita*, receta*, seguro, enfermera*, exámenes' },
        { name: 'Carga emocional', words: 'tristeza, culpa, miedo, rabia, angustia, soledad, llor*, pena, amor, sentí, extraño, duelo, dolor*' }
    ],
    en: [
        { name: 'Care routine', words: 'bed, bath*, pill*, breakfast, wash*, clothes, chair' },
        { name: 'Health system', words: 'doctor*, hospital, appointment*, prescription*, insurance, nurse*, test*' },
        { name: 'Emotional burden', words: 'sad*, guilt*, fear*, afraid, anger, anguish, lonel*, cry*, cried, love, felt, miss, grief, pain' }
    ]
};

// The category of the example sessions: only Single Case has a place for it.
// ES: La categoría de las sesiones de ejemplo: solo Caso único tiene dónde ponerla.
const exampleCategory = {
    es: { name: 'Malestar', words: 'agobi*, insomnio, ansiedad, angusti*, cansancio, agotamiento, tensión, llor*, lloré, miedo, preocup*, presión, irritable, desbord*' },
    en: { name: 'Distress', words: 'overwhelm*, insomnia, anxi*, anguish, exhaust*, tension, cried, afraid, worry, pressure, irritable' }
};

const PAUSE = 2000;            // milliseconds without typing before the text is written

const PLACEHOLDER = '### P01\nE: ...\nP: ...\n\n### P02\nE: ...\nP: ...\n';

// A failure here must never stop the options panel from loading.
// ES: Un fallo aquí nunca debe impedir que cargue el panel de opciones.
const safely = function(name, handler) {
    return function(...args) {
        try {
            return handler.apply(this, args);
        }
        catch (e) {
            console.error('NarrativeLab editor (' + name + ')', e);
        }
    };
};

const readOption = function(ui) {
    let value = ui.transcripts.value();
    return (value === null || value === undefined) ? '' : String(value);
};

const dictionaryText = (ui) => (dictionary.has(ui) ? dictionary.text(ui) : '');

// The line under the box: how much of the room is used, alone or with the dictionary, or why the text does not fit.
// ES: La línea bajo la caja: cuánto sitio se usa, solo o con el diccionario, o por qué el texto no cabe.
const showSize = function(state, fits) {
    let kb = (n) => String(Math.ceil(n / 1024));
    let text = '';
    if (fits.over && fits.words > 0 && !fits.dictionaryOver)
        text = _('The interviews and the dictionary take {total} KB, {excess} KB more than jamovi can read, so the interviews have not been read. Paste fewer interviews or shorten the dictionary.');
    else if (fits.over)
        text = _('This text is too long for jamovi and has not been read: {size} KB of {limit} KB. Paste fewer interviews, or use a column of the data set.');
    else if (fits.words > 0 && !fits.dictionaryOver)
        text = _('{size} KB of interviews; with the dictionary, {total} KB of {limit} KB');
    else if (fits.size > 0)
        text = _('{size} KB of {limit} KB');
    state.$size.textContent = text.replace('{size}', kb(fits.size)).replace('{total}', kb(fits.total)).replace('{limit}', kb(room.TOTAL))
        .replace('{excess}', kb(fits.excess));
    state.$size.style.color = fits.over ? '#B00020' : '#666666';
};

// Write the boxes in their options, never more than jamovi can read (room.js).
// ES: Escribir las cajas en sus opciones, nunca más de lo que jamovi puede leer (room.js).
const save = safely('save', function(state) {
    clearTimeout(state.timer);
    state.timer = undefined;
    let ui = state.ui;
    let fits = room.fit(state.editor.getValue(), dictionaryText(ui));
    let session = state.editor.getSession();
    session.nlTooLong = fits.over;
    session.nlWhen = Date.now();
    showSize(state, fits);
    let changes = [{ option: ui.transcripts, before: readOption(ui), after: fits.interviews }];
    if (dictionary.has(ui))
        changes.push({ option: ui.dictionary, before: String(ui.dictionary.value() || ''), after: fits.dictionary });
    for (let one of room.ordered(changes))
        one.option.setValue(one.after);
    allowExample(state);
});

// The interviews of the other analyses of the module that are open in this jamovi window, the
// last ones written first. Each kind of analysis has a frame of its own, with the same
// origin, so the frames can see each other; nothing is written anywhere to share the text.
// An analysis that has not been opened since the file was loaded has no frame yet.
// ES: Las entrevistas de los demás análisis del módulo abiertos en esta ventana de jamovi,
// primero las últimas que se escribieron. Cada tipo de análisis tiene su propio marco, con
// el mismo origen, así que los marcos se ven entre sí; el texto no se escribe en ningún
// sitio para compartirlo. Un análisis sin abrir desde que se cargó el archivo no tiene marco.
const otherInterviews = function(state) {
    let found = [];
    let current = state.editor.getSession();
    for (let i = 0; i < window.parent.frames.length; i++) {
        try {
            let sessions = window.parent.frames[i].nlInterviews;
            for (let id in sessions) {
                let session = sessions[id];
                if (session !== current && !session.nlTooLong && session.getValue().trim() !== '')
                    found.push({ text: session.getValue(), when: session.nlWhen || 0 });
            }
        }
        catch (e) {
            // A frame of another origin (the results): it cannot be read, and it has no box.
            // ES: Un marco de otro origen (los resultados): no se puede leer ni tiene caja.
        }
    }
    return found.sort((a, b) => b.when - a.when);
};

// Both buttons only fill an empty box: they never replace what the user wrote.
// ES: Los dos botones solo llenan una caja vacía: nunca sustituyen lo que escribió el usuario.
const allowExample = function(state) {
    let empty = state.ui.source.value() === 'box' && state.editor.getValue().trim() === '';
    state.ui.insertExample.setPropertyValue('enable', empty);
    state.ui.copyInterviews.setPropertyValue('enable', empty && otherInterviews(state).length > 0);
};

const fill = function(state, text) {
    state.editor.setValue(text, -1);
    save(state);
};

// With the texts in a column, the box keeps its text but cannot be used.
// ES: Con los textos en una columna, la caja conserva su texto pero no se puede usar.
const followSource = function(state) {
    let active = state.ui.source.value() === 'box';
    state.editor.setReadOnly(!active);
    state.$box.style.opacity = active ? '1' : '0.4';
    allowExample(state);
};

// One editor is shared by all the analyses of the session, and jamovi hands the options of
// each one to `update`, with its id: every analysis keeps its own Ace session.
// ES: Un solo editor lo comparten todos los análisis de la sesión, y jamovi entrega las
// opciones de cada uno a `update`, con su id: cada análisis tiene su propia sesión de Ace.
const showSession = function(state, ui, id) {
    if (state.timer !== undefined && state.ui !== ui)
        save(state);
    state.ui = ui;
    let text = readOption(ui);
    let session = state.sessions[id];
    if (session === undefined) {
        session = ace.createEditSession(text, 'ace/mode/text');
        session.setUseWrapMode(true);
        state.sessions[id] = session;
    }
    else if (session.getValue() !== text && !session.nlTooLong && !state.editor.isFocused()) {
        session.setValue(text);
    }
    if (state.editor.getSession() !== session)
        state.editor.setSession(session);
    state.editor.resize();
    state.togglePlaceholder();
    showSize(state, room.fit(session.getValue(), dictionaryText(ui)));
    followSource(state);
};

const events = {

    creating: safely('creating', function(ui) {
        // The elements of Ace are absolutely positioned, so the control needs a width of its own
        // or jamovi's grid shrinks it to nothing (ItemSemanticLab, jamovi 28.11).
        // ES: Los elementos de Ace tienen posición absoluta: sin un ancho propio, la cuadrícula
        // de jamovi encoge el control hasta casi nada (ItemSemanticLab, jamovi 28.11).
        let $contents = ui.interviewsEditor.el;
        Object.assign($contents.style, {
            width: '100%', minWidth: '280px', boxSizing: 'border-box', display: 'flex', flexDirection: 'column' });
        let add = function($parent, name, style) {
            let $el = document.createElement('div');
            $el.className = name;
            Object.assign($el.style, style);
            $parent.appendChild($el);
            return $el;
        };
        let $box = add($contents, 'nl-editor-box', {
            position: 'relative', width: '100%', minWidth: '280px', height: '320px', overflow: 'hidden' });
        add($box, 'nl-editor', {
            position: 'absolute', top: '0', left: '0', right: '0', bottom: '0',
            border: '1px solid #AAAAAA', fontSize: '13px' });
        add($box, 'nl-placeholder', {
            position: 'absolute', top: '4px', left: '56px', right: '40px', color: '#767676',
            fontFamily: "Consolas, 'Courier New', monospace", fontSize: '13px', lineHeight: '1.4',
            whiteSpace: 'pre-wrap', pointerEvents: 'none', zIndex: '5' }).textContent = PLACEHOLDER;
        // The width of these lines never counts for the grid, and they wrap: a `Label` of jamovi
        // is always one line, and a long one was cut at the edge of the panel.
        // ES: El ancho de estas líneas no cuenta para la cuadrícula, y saltan de línea: un `Label`
        // de jamovi es siempre una sola línea, y uno largo se cortaba en el borde del panel.
        let line = { width: '0', minWidth: '100%', whiteSpace: 'normal', boxSizing: 'border-box' };
        add($contents, 'nl-size', { ...line, fontSize: '11px', minHeight: '16px', margin: '2px 0' })
            .setAttribute('role', 'status');
        // What is pasted travels with the file: it is said where it is pasted.
        // ES: Lo pegado viaja con el archivo: se dice donde se pega.
        add($contents, 'nl-privacy', { ...line, margin: '0 0 6px 0' }).textContent =
            _('The interviews are saved inside the .omv file, and whoever receives it can read them. Use codes, not names.');
    }),

    creatingDictionary: safely('creatingDictionary', dictionary.creating),

    loaded: safely('loaded', function(ui) {
        if (dictionary.has(ui))
            safely('dictionary', () => dictionary.loaded(ui, () => this.state && save(this.state)))();
        let $contents = ui.interviewsEditor.el;
        let state = {
            ui: ui, sessions: {}, timer: undefined,
            $box: $contents.querySelector('.nl-editor-box'),
            $size: $contents.querySelector('.nl-size') };
        let $placeholder = $contents.querySelector('.nl-placeholder');
        let editor = ace.edit($contents.querySelector('.nl-editor'));
        state.editor = editor;
        editor.$blockScrolling = Infinity;
        editor.setShowPrintMargin(false);
        editor.setHighlightActiveLine(false);
        // Tab leaves the box instead of writing a tab: the panel is used with the keyboard too.
        // ES: El tabulador sale de la caja en vez de escribirse: el panel también se usa con el
        // teclado.
        editor.commands.bindKey('Tab', null);
        editor.commands.bindKey('Shift-Tab', null);
        state.togglePlaceholder = () => {
            $placeholder.style.display = editor.getValue().length === 0 ? 'block' : 'none';
        };
        editor.on('change', state.togglePlaceholder);
        editor.on('input', () => {
            if (!editor.isFocused())
                return;
            clearTimeout(state.timer);
            state.timer = setTimeout(() => save(state), PAUSE);
        });
        editor.on('paste', () => setTimeout(() => save(state), 0));
        editor.on('blur', () => save(state));
        this.state = state;
        window.nlInterviews = state.sessions;
        // jamovi calls `update` only when the panel changes to another analysis, not when the user
        // comes back to the same one after pasting the interviews elsewhere.
        // ES: jamovi llama a `update` solo cuando el panel cambia a otro análisis, no cuando el
        // usuario vuelve al mismo después de pegar las entrevistas en otro sitio.
        for (let name of ['mouseenter', 'focusin'])
            document.documentElement.addEventListener(name, () => allowExample(state));
        let first = this.pending || { ui: ui, id: 'first' };
        showSession(state, first.ui, first.id);
    }),

    update: safely('update', function(ui, event) {
        let id = (event !== undefined && event !== null && event.id !== undefined) ? event.id : 'first';
        // Pending interviews are written before the box of the dictionary changes its text.
        // ES: Las entrevistas pendientes se escriben antes de que la caja del diccionario cambie su texto.
        if (this.state !== undefined && this.state.timer !== undefined && this.state.ui !== ui)
            save(this.state);
        if (dictionary.has(ui) && this.state !== undefined)
            safely('dictionary', () => dictionary.show(ui))();
        if (this.state === undefined)
            this.pending = { ui: ui, id: id };
        else
            showSession(this.state, ui, id);
    }),

    onSourceChanged: safely('onSourceChanged', function(ui) {
        if (this.state !== undefined)
            followSource(this.state);
    }),

    onInsertExample: safely('onInsertExample', function(ui) {
        let state = this.state;
        if (state === undefined || ui.insertExample.value() !== true || state.editor.getValue().trim() !== '')
            return;
        let language = ui.language.value();
        // Single Case takes sessions with their phase, and not interviews.
        // ES: Caso único usa sesiones con su fase, y no entrevistas.
        if (ui.phase !== undefined) {
            fill(state, examples['sessions_' + language] || examples.sessions_es);
            if (!(ui.categoryWords.value() || '').trim()) {
                let example = exampleCategory[language] || exampleCategory.es;
                ui.categoryName.setValue(example.name);
                ui.categoryWords.setValue(example.words);
            }
            return;
        }
        fill(state, examples[language] || examples.es);
        // The words of the user are never replaced.
        // ES: Las palabras del usuario nunca se sustituyen.
        if (ui.constructs !== undefined && (ui.constructs.value() || []).every((one) => !one || !(one.words || '').trim()))
            ui.constructs.setValue(exampleConstructs[language] || exampleConstructs.es);
        if (dictionary.has(ui))
            dictionary.insertExample(ui);
    }),

    onInsertDictionary: safely('onInsertDictionary', function(ui) {
        if (ui.insertDictionary.value() === true)
            dictionary.insertExample(ui);
    }),

    onCopyInterviews: safely('onCopyInterviews', function(ui) {
        let state = this.state;
        if (state === undefined || ui.copyInterviews.value() !== true || state.editor.getValue().trim() !== '')
            return;
        let others = otherInterviews(state);
        if (others.length > 0)
            fill(state, others[0].text);
    })
};

module.exports = events;
