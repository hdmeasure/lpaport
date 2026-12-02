// Conformance and behaviour tests for lpaport.js. Usage: node test/run.js [fixture dir]
'use strict';
const fs = require('fs');
const path = require('path');
const assert = require('assert');
const LpaPort = require('../lpaport.js');

const builtIn = path.join(__dirname, '..', '..', 'conformance');
const root = process.argv[2] || builtIn;
const read = (p) => fs.readFileSync(p, 'utf8');
let ok = true;

for (const name of fs.readdirSync(root).sort()) {
  const dir = path.join(root, name);
  if (!fs.existsSync(path.join(dir, 'model.json'))) continue;
  const model = LpaPort.load(read(path.join(dir, 'model.json')));
  const r = LpaPort.conform(model, read(path.join(dir, 'cases.json')));
  const pass = r.passed === r.total;
  ok = ok && pass;
  console.log(`${pass ? 'PASS' : 'FAIL'}  ${name.padEnd(14)} ${r.passed}/${r.total}  max diff ${r.maxDiff.toExponential(2)}`);
  if (!pass) console.log(r.failures.slice(0, 5));
}

// Behaviour checks on one fixture.
const raw = JSON.parse(read(path.join(builtIn, 'eei_d6', 'model.json')));
const m = LpaPort.load(raw);
const x = { dim1: 1, dim2: 2, dim3: 1.5, dim4: 0.5, dim5: 2.2, dim6: 1 };
const byName = m.score(x);
const byArray = m.score(m.dims.map((k) => x[k]));
const shuffled = m.score(Object.fromEntries(Object.entries(x).reverse()));
assert.deepStrictEqual(byName.posterior, byArray.posterior);
assert.deepStrictEqual(byName.posterior, shuffled.posterior);
assert.strictEqual(m.score({ ...x, dim3: null }).status, 'incomplete');
assert.strictEqual(m.score({ ...x, dim3: '' }).status, 'incomplete');
assert.strictEqual(m.score({ ...x, dim3: 'abc' }).status, 'incomplete');
assert.strictEqual(m.score({ ...x, dim3: '1.5' }).confidence, byName.confidence);
assert.throws(() => m.score({ dim1: 1 }), /lacks dimension/);
const far = m.score(m.dims.map(() => 1e3));
assert.ok(Number.isFinite(far.confidence) && far.out_of_range && far.atypical);
const bad = JSON.parse(JSON.stringify(raw));
bad.model.classes[0].log_det += 0.5;
assert.throws(() => LpaPort.load(bad), /self-check failed/);
const v2 = JSON.parse(JSON.stringify(raw));
v2.lpaport = '2.0';
assert.throws(() => LpaPort.load(v2), /not supported/);
for (const blank of ['  ', true, [], 'Infinity', '0x1']) {
  assert.strictEqual(m.score({ ...x, dim3: blank }).status, 'incomplete', String(blank));
}

// Preprocessing behaviour.
const t = LpaPort.load(read(path.join(builtIn, 'two_tier_raw', 'model.json')));
const ans = Object.fromEntries(t.rawInputs.map((n) => [n, 1]));
const full = t.score(ans);
assert.strictEqual(full.status, 'ok');
assert.strictEqual(full.scores.PROBLEM, 4);
assert.deepStrictEqual(t.scoreDims(full.scores).posterior, full.posterior);
assert.deepStrictEqual(t.score(t.rawInputs.map(() => 1)).posterior, full.posterior);
assert.strictEqual(t.score({ ...ans, I1_answer: null }).scores.PROBLEM < 4, true);
assert.strictEqual(t.score({ ...ans, I1_answer: 2 }).status, 'invalid');
assert.strictEqual(t.score({ ...ans, I1_answer: 'A' }).note, 'invalid: I1_answer');
assert.throws(() => t.score({ wrong: 1 }), /none of the raw variables/);
const q = LpaPort.load(read(path.join(builtIn, 'recode_standardize', 'model.json')));
assert.strictEqual(q.score({ a: 2, b: 3, c: 1, age: ' ' }).note, 'missing: age');
assert.strictEqual(q.score({ a: 9, b: 3, c: 1, age: 20 }).status, 'invalid');
console.log('PASS  behaviour checks');

process.exit(ok ? 0 : 1);
