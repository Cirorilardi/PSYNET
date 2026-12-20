'use strict';

const assert = require('assert');
const events = require('../jamovi/js/psynet');

function migrate(raw, run, reentrant = false) {
    const calls = [];
    const ui = {};
    for (const [name, initial] of [['nBoot', raw], ['runBootstrap', run]]) {
        let value = initial;
        ui[name] = {
            value: () => value,
            setValue: next => {
                calls.push([name, next]);
                value = next;
                if (reentrant)
                    events.update(ui);
            }
        };
    }
    events.loaded(ui);
    const first = calls.slice();
    events.update(ui);
    assert.deepStrictEqual(calls, first, 'Repeated updates must not migrate again');
    return { count: ui.nBoot.value(), run: ui.runBootstrap.value(), calls };
}

const cases = [
    ['', 1000], [' ', 1000], ['0', 1000], ['-1', 1000], ['1.5', 1000], ['40 ', 1000],
    ['40\n', 1000], ['1e3', 1000], ['2147483648', 1000], ['invalid', 1000],
    ['1', 1], ['40', 40], ['1000', 1000], ['2147483647', 2147483647]
];
let passed = 0;
for (const [raw, count] of cases) {
    for (const run of [false, true]) {
        for (const reentrant of [false, true]) {
            assert.deepStrictEqual(migrate(raw, run, reentrant), {
                count, run: false,
                calls: [...(run ? [['runBootstrap', false]] : []), ['nBoot', count]]
            });
            passed++;
        }
    }
}
for (const raw of [1, 40, 1000]) {
    for (const run of [false, true]) {
        assert.deepStrictEqual(migrate(raw, run, true), { count: raw, run, calls: [] });
        passed++;
    }
}
process.stdout.write(`Bootstrap count migration: ${passed} cases passed.\n`);
