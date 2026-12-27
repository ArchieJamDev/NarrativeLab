// The room of the boxes (jamovi/js/room.js): node --test tests/js/
// ES: El sitio de las cajas.
'use strict';

const test = require('node:test');
const assert = require('node:assert');
const room = require('../../jamovi/js/room');

const kb = (n) => 'a'.repeat(n * 1024);

test('boxes that fit together are sent whole', () => {
    let out = room.fit(kb(700), kb(150));
    assert.strictEqual(out.interviews.length, 700 * 1024);
    assert.strictEqual(out.dictionary.length, 150 * 1024);
    assert.strictEqual(out.over, false);
});

test('800 KB of interviews and 250 KB of dictionary do not fit: no interviews are sent', () => {
    let out = room.fit(kb(800), kb(250));
    assert.strictEqual(out.over, true);
    assert.strictEqual(out.interviews, '');
    assert.strictEqual(out.excess, 150 * 1024);
    assert.ok(room.bytes(out.interviews) + room.bytes(out.dictionary) <= room.TOTAL);
});

test('each box alone over its limit is not sent', () => {
    assert.strictEqual(room.fit(kb(901), '').interviews, '');
    let out = room.fit(kb(100), kb(301));
    assert.strictEqual(out.dictionary, '');
    assert.strictEqual(out.interviews.length, 100 * 1024);
});

test('bytes are counted, not letters', () => {
    assert.strictEqual(room.fit('ñ'.repeat(461 * 1024), '').over, true);
});

test('what shrinks is written first', () => {
    let out = room.ordered([{ name: 'dictionary', before: '', after: kb(250) }, { name: 'transcripts', before: kb(800), after: '' }]);
    assert.deepStrictEqual(out.map((one) => one.name), ['transcripts', 'dictionary']);
});
