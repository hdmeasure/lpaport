/*
 * lpaport.js — scorer for portable latent profile models (schema 1.x).
 *
 * No dependencies. Runs in browsers, Node.js, and Google Apps Script (V8).
 * Model files are written by the R package 'lpaport' (lpa_export()).
 *
 *   const model = LpaPort.load(json);          // object or JSON string
 *   const r = model.score({ dim1: 2.3, dim2: 1.8, dim3: 3.1 });
 *   r.profile, r.label, r.confidence, r.borderline, r.posterior, ...
 *
 * If the model carries a preprocessing recipe, score() takes the raw
 * responses (e.g. item tiers) and r.scores holds the dimension scores;
 * scoreDims() accepts dimension scores directly.
 *
 * License: MIT.
 */
var LpaPort = (function () {
  'use strict';

  var VERSION = '0.1.0';
  var SCHEMA_MAJOR = '1';
  var LOG_2PI = Math.log(2 * Math.PI);
  var SELFCHECK_TOLERANCE = 1e-8;

  function fail(msg) {
    throw new Error('lpaport: ' + msg);
  }

  function isNumberArray(a, n) {
    if (!Array.isArray(a) || a.length !== n) return false;
    for (var i = 0; i < n; i++) if (typeof a[i] !== 'number' || !isFinite(a[i])) return false;
    return true;
  }

  // ---- loading and validation ---------------------------------------------

  function normalize(raw) {
    if (typeof raw === 'string') raw = JSON.parse(raw);
    if (!raw || typeof raw.lpaport !== 'string') fail("missing 'lpaport' version field");
    if (raw.lpaport.split('.')[0] !== SCHEMA_MAJOR) {
      fail('schema version ' + raw.lpaport + ' is not supported');
    }
    var dims = raw.dims;
    if (!Array.isArray(dims) || dims.length < 1) fail('no dimensions');
    var d = dims.length;
    var m = raw.model;
    if (!m || m.type !== 'gaussian_mixture') fail("model type must be 'gaussian_mixture'");
    var form = m.covariance_form;
    if (form !== 'diagonal' && form !== 'full') fail("unknown covariance_form '" + form + "'");
    if (!Array.isArray(m.classes) || m.classes.length < 1) fail('no classes');

    var classes = m.classes.map(function (k, j) {
      if (k.profile !== j + 1) fail('classes must be listed in profile order');
      if (!isNumberArray(k.mean, d)) fail('class ' + k.profile + ' has an invalid mean');
      var inv;
      if (form === 'diagonal') {
        if (!isNumberArray(k.inv_sd, d)) fail('class ' + k.profile + ' has an invalid inv_sd');
        inv = k.inv_sd.slice();
      } else {
        if (!Array.isArray(k.inv_chol) || k.inv_chol.length !== d) fail('class ' + k.profile + ' has an invalid inv_chol');
        inv = k.inv_chol.map(function (row) {
          if (!isNumberArray(row, d)) fail('class ' + k.profile + ' has an invalid inv_chol row');
          return row.slice();
        });
      }
      if (!(k.proportion > 0)) fail('class ' + k.profile + ' has a non-positive proportion');
      return {
        mean: k.mean.slice(),
        inv: inv,
        // constant part of the log-density, computed once
        logConst: Math.log(k.proportion) - 0.5 * (d * LOG_2PI + k.log_det)
      };
    });

    var noise = null;
    if (m.noise) noise = { logConst: Math.log(m.noise.proportion) + m.noise.log_density };

    var labels = (raw.profiles || []).map(function (p) { return String(p.label); });
    var descriptions = (raw.profiles || []).map(function (p) {
      return p.description === undefined ? null : p.description;
    });
    var threshold = raw.decision && raw.decision.borderline_threshold;
    if (!(threshold > 0 && threshold < 1)) fail('invalid borderline_threshold');

    return {
      version: raw.lpaport,
      meta: raw.meta || {},
      dims: dims.slice(),
      d: d,
      G: classes.length,
      form: form,
      classes: classes,
      noise: noise,
      labels: labels,
      descriptions: descriptions,
      threshold: threshold,
      region: raw.region || null,
      selfcheck: raw.selfcheck || [],
      recipe: raw.preprocess ? normalizeRecipe(raw.preprocess, dims) : null
    };
  }

  // ---- preprocessing ---------------------------------------------------------

  var NUMBER_PATTERN = /^[+-]?([0-9]+(\.[0-9]*)?|\.[0-9]+)([eE][+-]?[0-9]+)?$/;

  // Same rules as the R and Python scorers.
  // Returns {state: 'value' | 'missing' | 'invalid', v}.
  function parseValue(v) {
    if (v === null || v === undefined) return { state: 'missing' };
    if (typeof v === 'number') {
      if (v !== v) return { state: 'missing' };
      return isFinite(v) ? { state: 'value', v: v } : { state: 'invalid' };
    }
    if (typeof v === 'string') {
      var t = v.replace(/^[ \t\r\n]+|[ \t\r\n]+$/g, '');
      if (t === '') return { state: 'missing' };
      if (NUMBER_PATTERN.test(t) && isFinite(Number(t))) return { state: 'value', v: Number(t) };
    }
    return { state: 'invalid' };
  }

  function has(obj, key) {
    return Object.prototype.hasOwnProperty.call(obj, key);
  }

  function normalizeRecipe(p, dims) {
    if (!Array.isArray(p.inputs) || !p.inputs.length || !Array.isArray(p.steps)) {
      fail('invalid preprocessing recipe');
    }
    var defined = Object.create(null);
    var inputs = p.inputs.map(function (i) {
      if (typeof i.name !== 'string' || defined[i.name]) fail('invalid or duplicated recipe input');
      defined[i.name] = true;
      return i;
    });
    var steps = p.steps.map(function (st) {
      var src;
      if (st.op === 'combine' || st.op === 'weighted_mean') src = st.inputs;
      else if (st.op === 'recode' || st.op === 'standardize') src = [st.input];
      else fail("unknown preprocessing step '" + st.op + "'");
      if (!Array.isArray(src) || !src.length) fail("step '" + st.output + "' has no inputs");
      src.forEach(function (n) { if (!defined[n]) fail("step '" + st.output + "' reads undefined variable '" + n + "'"); });
      if (typeof st.output !== 'string' || defined[st.output]) fail('invalid or redefined step output');
      var table = null, total = 0;
      if (st.op === 'combine') {
        if (!Array.isArray(st.table)) fail('invalid lookup table');
        st.table.forEach(function (r) { if (!isNumberArray(r, src.length + 1)) fail('invalid lookup table row'); });
        table = st.table;
      } else if (st.op === 'recode') {
        if (!Array.isArray(st.from) || !isNumberArray(st.to, st.from.length)) fail('invalid recode step');
        table = st.from.map(function (f, i) { return [f, st.to[i]]; });
      } else if (st.op === 'weighted_mean') {
        if (!isNumberArray(st.weights, src.length)) fail('invalid weights');
        st.weights.forEach(function (w) { total += w; });
        if (total === 0) fail('weights sum to zero');
      } else if (!(st.scale > 0) || typeof st.center !== 'number') {
        fail('invalid standardize step');
      }
      defined[st.output] = true;
      return { op: st.op, output: st.output, src: src, table: table, weights: st.weights,
               total: total, center: st.center, scale: st.scale };
    });
    dims.forEach(function (n) { if (!defined[n]) fail("recipe does not produce dimension '" + n + "'"); });
    return { inputs: inputs, steps: steps, selfcheck: p.selfcheck || [] };
  }

  // raw: object keyed by input name, or array in the order of the recipe inputs.
  function applyRecipe(M, raw) {
    var R = M.recipe;
    if (Array.isArray(raw)) {
      if (raw.length !== R.inputs.length) fail('expected ' + R.inputs.length + ' raw values, got ' + raw.length);
      var o = {};
      R.inputs.forEach(function (inp, i) { o[inp.name] = raw[i]; });
      raw = o;
    } else if (!raw || typeof raw !== 'object') {
      fail('raw input must be an object keyed by variable name, or an array');
    }
    if (!R.inputs.some(function (inp) { return has(raw, inp.name); })) {
      fail('input contains none of the raw variables of this model');
    }
    var env = Object.create(null), bad = [], gap = [];
    R.inputs.forEach(function (inp) {
      var p = parseValue(has(raw, inp.name) ? raw[inp.name] : undefined);
      var v = null;
      if (p.state === 'value') {
        var allowed = (!inp.values || inp.values.indexOf(p.v) >= 0) &&
          (inp.min === undefined || p.v >= inp.min) && (inp.max === undefined || p.v <= inp.max);
        if (allowed) v = p.v; else bad.push(inp.name);
      } else if (p.state === 'invalid') {
        bad.push(inp.name);
      } else if (inp.missing !== undefined) {
        v = inp.missing;
      } else {
        gap.push(inp.name);
      }
      env[inp.name] = v;
    });
    R.steps.forEach(function (st) {
      var x = st.src.map(function (n) { return env[n]; });
      var y = null;
      if (x.every(function (v) { return v !== null; })) {
        if (st.op === 'weighted_mean') {
          var sum = 0;
          for (var i = 0; i < x.length; i++) sum += st.weights[i] * x[i];
          y = sum / st.total;
        } else if (st.op === 'standardize') {
          y = (x[0] - st.center) / st.scale;
        } else {
          var row = null;
          for (var r = 0; r < st.table.length && row === null; r++) {
            if (x.every(function (v, j) { return st.table[r][j] === v; })) row = st.table[r];
          }
          if (row === null) bad.push('no rule for ' + st.output);
          else y = row[row.length - 1];
        }
      }
      env[st.output] = y;
    });
    if (bad.length) return { status: 'invalid', note: 'invalid: ' + bad.join(', '), x: null };
    if (gap.length) return { status: 'incomplete', note: 'missing: ' + gap.join(', '), x: null };
    return { status: 'ok', note: null, x: M.dims.map(function (n) { return env[n]; }) };
  }

  // ---- arithmetic -----------------------------------------------------------

  // x: array of d finite numbers, in model dimension order.
  function core(M, x) {
    var d = M.d, G = M.G;
    var logdens = new Array(G), quad = new Array(G);
    for (var k = 0; k < G; k++) {
      var c = M.classes[k], q = 0, i, r, s;
      if (M.form === 'diagonal') {
        for (i = 0; i < d; i++) {
          s = (x[i] - c.mean[i]) * c.inv[i];
          q += s * s;
        }
      } else {
        for (r = 0; r < d; r++) {
          s = 0;
          var row = c.inv[r];
          for (i = 0; i <= r; i++) s += row[i] * (x[i] - c.mean[i]); // lower triangular
          q += s * s;
        }
      }
      quad[k] = q;
      logdens[k] = c.logConst - 0.5 * q;
    }
    var all = M.noise ? logdens.concat([M.noise.logConst]) : logdens;
    var mx = -Infinity;
    for (k = 0; k < all.length; k++) if (all[k] > mx) mx = all[k];
    var w = all.map(function (v) { return Math.exp(v - mx); });
    var tot = 0;
    for (k = 0; k < w.length; k++) tot += w[k];
    var p = w.map(function (v) { return v / tot; });
    return {
      posterior: p.slice(0, G),
      noise: M.noise ? p[G] : null,
      quad: quad
    };
  }

  function decide(M, x, res) {
    var post = res.posterior, G = M.G, best = 0, k;
    for (k = 1; k < G; k++) if (post[k] > post[best]) best = k;
    var profile = best + 1;
    var confidence = post[best];
    if (res.noise !== null && res.noise > post[best]) {
      profile = 0;
      confidence = res.noise;
    }
    var borderline = confidence < M.threshold;
    var second = null;
    if (borderline && G > 1) {
      if (profile === 0) {
        second = best + 1;
      } else {
        var r2 = -1;
        for (k = 0; k < G; k++) {
          if (k === best) continue;
          if (r2 < 0 || post[k] > post[r2]) r2 = k;
        }
        second = r2 + 1;
      }
    }
    var outOfRange = null, atypical = null;
    if (M.region) {
      outOfRange = false;
      for (var i = 0; i < M.d; i++) {
        if (x[i] < M.region.min[i] || x[i] > M.region.max[i]) { outOfRange = true; break; }
      }
      atypical = res.quad[best] > M.region.mahalanobis2_max;
    }
    return {
      status: 'ok',
      profile: profile,
      label: profile === 0 ? 'noise' : M.labels[profile - 1],
      description: profile === 0 ? null : M.descriptions[profile - 1],
      confidence: confidence,
      borderline: borderline,
      second_profile: second,
      out_of_range: outOfRange,
      atypical: atypical,
      posterior: post,
      noise: res.noise
    };
  }

  function toVector(M, input) {
    var raw;
    if (Array.isArray(input)) {
      if (input.length !== M.d) fail('expected ' + M.d + ' values, got ' + input.length);
      raw = input;
    } else if (input && typeof input === 'object') {
      raw = M.dims.map(function (name) {
        if (!(name in input)) fail("input lacks dimension '" + name + "'");
        return input[name];
      });
    } else if (M.d === 1 && typeof input === 'number') {
      raw = [input];
    } else {
      fail('input must be an array or an object keyed by dimension name');
    }
    var x = new Array(M.d);
    for (var i = 0; i < M.d; i++) {
      var v = raw[i];
      var p = parseValue(v);
      if (p.state !== 'value') return null;
      x[i] = p.v;
    }
    return x;
  }

  function unscored(status, note) {
    return {
      status: status, profile: null, label: null, description: null,
      confidence: null, borderline: null, second_profile: null,
      out_of_range: null, atypical: null, posterior: null, noise: null,
      scores: null, note: note
    };
  }

  function scoreVector(M, x) {
    var r = decide(M, x, core(M, x));
    r.scores = {};
    M.dims.forEach(function (n, i) { r.scores[n] = x[i]; });
    r.note = null;
    return r;
  }

  function selfcheck(M) {
    if (!M.selfcheck.length) return { pass: false, maxDiff: Infinity };
    var maxDiff = 0;
    M.selfcheck.forEach(function (s) {
      var res = core(M, s.input);
      for (var k = 0; k < M.G; k++) {
        maxDiff = Math.max(maxDiff, Math.abs(res.posterior[k] - s.posterior[k]));
      }
      if (M.noise) maxDiff = Math.max(maxDiff, Math.abs(res.noise - s.noise));
    });
    if (M.recipe) {
      M.recipe.selfcheck.forEach(function (s) {
        var r = applyRecipe(M, s.raw);
        if (r.status !== s.status) maxDiff = Infinity;
        else if (r.status === 'ok') {
          for (var i = 0; i < M.d; i++) maxDiff = Math.max(maxDiff, Math.abs(r.x[i] - s.dims[i]));
        }
      });
    }
    return { pass: isFinite(maxDiff) && maxDiff <= SELFCHECK_TOLERANCE, maxDiff: maxDiff };
  }

  // ---- public model object -------------------------------------------------

  function Model(M) {
    this.dims = M.dims;
    this.G = M.G;
    this.labels = M.labels;
    this.threshold = M.threshold;
    this.meta = M.meta;
    this.rawInputs = M.recipe ? M.recipe.inputs.map(function (i) { return i.name; }) : null;
    this._m = M;
  }

  // Classify from dimension scores.
  Model.prototype.scoreDims = function (input) {
    var x = toVector(this._m, input);
    if (x === null) return unscored('incomplete', null);
    return scoreVector(this._m, x);
  };

  // Classify from raw responses if the model has a recipe, else from scores.
  Model.prototype.score = function (input) {
    if (!this._m.recipe) return this.scoreDims(input);
    var pre = applyRecipe(this._m, input);
    if (pre.status !== 'ok') return unscored(pre.status, pre.note);
    return scoreVector(this._m, pre.x);
  };

  Model.prototype.scoreMany = function (rows) {
    var self = this;
    return rows.map(function (r) { return self.score(r); });
  };

  Model.prototype.selfcheck = function () {
    return selfcheck(this._m);
  };

  function load(json, options) {
    var verify = !(options && options.verify === false);
    var M = normalize(json);
    if (verify) {
      var chk = selfcheck(M);
      if (!chk.pass) {
        fail('model self-check failed (max difference ' + chk.maxDiff +
             '); the file is corrupted or was edited by hand');
      }
    }
    return new Model(M);
  }

  // ---- conformance ---------------------------------------------------------

  function conform(model, cases) {
    if (typeof cases === 'string') cases = JSON.parse(cases);
    var tol = cases.tolerance;
    var failures = [], maxDiff = 0, total = 0;

    function compare(r, e) {
      var diff = 0, k;
      for (k = 0; k < model.G; k++) diff = Math.max(diff, Math.abs(r.posterior[k] - e.posterior[k]));
      if (e.noise !== null && e.noise !== undefined) diff = Math.max(diff, Math.abs(r.noise - e.noise));
      var same = r.profile === e.profile && r.borderline === e.borderline &&
        r.second_profile === (e.second_profile === undefined ? null : e.second_profile) &&
        (e.out_of_range === undefined || r.out_of_range === e.out_of_range) &&
        (e.atypical === undefined || r.atypical === e.atypical);
      return { diff: diff, same: same };
    }

    function record(id, diff, same) {
      total++;
      maxDiff = Math.max(maxDiff, diff);
      if (!(diff <= tol) || !same) failures.push({ id: id, maxDiff: diff, decisionsMatch: same });
    }

    cases.cases.forEach(function (cs) {
      var c = compare(model.scoreDims(cs.input), cs.expected);
      record(cs.id, c.diff, c.same);
    });
    (cases.raw_cases || []).forEach(function (cs) {
      var r = model.score(cs.raw), e = cs.expected;
      if (r.status !== e.status) return record(cs.id, Infinity, false);
      if (e.status !== 'ok') return record(cs.id, 0, r.profile === null);
      var c = compare(r, e);
      model.dims.forEach(function (n, i) { c.diff = Math.max(c.diff, Math.abs(r.scores[n] - e.dims[i])); });
      record(cs.id, c.diff, c.same);
    });
    return { total: total, passed: total - failures.length, maxDiff: maxDiff,
             tolerance: tol, failures: failures };
  }

  return { VERSION: VERSION, load: load, conform: conform };
})();

if (typeof module !== 'undefined' && module.exports) module.exports = LpaPort;
