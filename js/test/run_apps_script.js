// Runs lpaport.js + Example.gs in a context without module/require,
// imitating Google Apps Script with a fake SpreadsheetApp.
'use strict';
const fs = require('fs');
const path = require('path');
const vm = require('vm');
const assert = require('assert');

const fx = path.join(__dirname, '..', '..', 'conformance', 'eei_d6');
const model = fs.readFileSync(path.join(fx, 'model.json'), 'utf8');
const cases = JSON.parse(fs.readFileSync(path.join(fx, 'cases.json'), 'utf8'));
const dims = JSON.parse(model).dims;

const sheets = {};
const rows = [dims].concat(cases.cases.slice(0, 5).map((c) => dims.map((k) => c.input[k])));
rows.push(dims.map(() => ''));
sheets.scores = { getDataRange: () => ({ getValues: () => rows.map((r) => r.slice()) }) };
const makeSheet = () => ({
  out: null,
  clearContents() {},
  getRange(r, c, nr, nc) { const s = this; return { setValues(v) { assert.strictEqual(v.length, nr); assert.strictEqual(v[0].length, nc); s.out = v; } }; },
});
const ctx = {
  SpreadsheetApp: { getActiveSpreadsheet: () => ({
    getSheetByName: (n) => sheets[n] || null,
    insertSheet: (n) => (sheets[n] = makeSheet()),
  }) },
};
vm.createContext(ctx);
vm.runInContext(fs.readFileSync(path.join(__dirname, '..', 'lpaport.js'), 'utf8'), ctx, { filename: 'lpaport.gs' });
vm.runInContext('var LPAPORT_MODEL = ' + model + ';', ctx, { filename: 'Model.gs' });
vm.runInContext(fs.readFileSync(path.join(__dirname, '..', 'apps-script', 'Example.gs'), 'utf8'), ctx, { filename: 'Example.gs' });

assert.strictEqual(typeof ctx.module, 'undefined');
const c0 = cases.cases[0];
assert.strictEqual(vm.runInContext('determineProfile(' + JSON.stringify(c0.input) + ').profile', ctx), c0.expected.profile);
const sel = vm.runInContext('LPAPORT_PROFILE(' + JSON.stringify([dims.map((k) => c0.input[k])]) + ')', ctx);
assert.strictEqual(sel[0][0], c0.expected.profile);
vm.runInContext('scoreAllRows()', ctx);
const out = sheets.profiles.out;
assert.strictEqual(out.length, 7);
for (let i = 0; i < 5; i++) assert.strictEqual(out[i + 1][2], cases.cases[i].expected.profile);
assert.strictEqual(out[6][1], 'incomplete');
// Model with a preprocessing recipe: sheet holds raw tiers.
const fx2 = path.join(__dirname, '..', '..', 'conformance', 'two_tier_raw');
const model2 = fs.readFileSync(path.join(fx2, 'model.json'), 'utf8');
const raw = JSON.parse(model2).preprocess.inputs.map((i) => i.name);
rows.length = 0;
rows.push(raw, raw.map(() => 1), raw.map((_, i) => (i === 0 ? 7 : 1)));
delete sheets.profiles;
vm.runInContext('LPAPORT_MODEL = ' + model2 + '; _profileModel = null; scoreAllRows()', ctx);
const out2 = sheets.profiles.out;
assert.strictEqual(out2[1][1], 'ok');
assert.strictEqual(out2[2][1], 'invalid');
assert.strictEqual(out2[1].length, 10 + raw.length + 6);
console.log('PASS  Apps Script simulation (determineProfile, LPAPORT_PROFILE, scoreAllRows)');
