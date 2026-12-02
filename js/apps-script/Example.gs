/**
 * Using lpaport.js in Google Apps Script.
 *
 * Layout of the Apps Script project:
 *   lpaport.gs   a verbatim copy of lpaport.js
 *   Model.gs     var LPAPORT_MODEL = { ...contents of model.json... };
 *   Example.gs   this file
 *
 * The model is loaded once per execution and reused. If loading fails (the
 * file is corrupted or was edited by hand), every function stops with an
 * error, so no profile is ever produced from a wrong model.
 */

var _profileModel = null;

function profileModel_() {
  if (_profileModel === null) _profileModel = LpaPort.load(LPAPORT_MODEL);
  return _profileModel;
}

/**
 * Classifies one respondent.
 * @param {Object} data  object keyed by dimension name, or by raw variable name
 *                       if the model carries a preprocessing recipe
 * @return {Object} profile, label, confidence, borderline, second_profile, ...
 */
function determineProfile(data) {
  return profileModel_().score(data);
}

/**
 * Custom Google Sheets function:  =LPAPORT_PROFILE(B2:G2)
 * Columns must follow the order of model.dims, or of model.rawInputs if the
 * model carries a preprocessing recipe.
 * Returns one row per respondent: profile, label, confidence, borderline.
 * @customfunction
 */
function LPAPORT_PROFILE(range) {
  var rows = Array.isArray(range[0]) ? range : [range];
  return rows.map(function (row) {
    var r = profileModel_().score(row);
    if (r.status !== 'ok') return ['', r.status, '', ''];
    return [r.profile, r.label, r.confidence, r.borderline];
  });
}

/**
 * Scores every row of the sheet "scores" (row 1 holds dimension names, or raw
 * variable names if the model carries a preprocessing recipe) and writes the
 * results to the sheet "profiles". Dimension scores are stored with the
 * result, not only the label, so records can be re-scored after recalibration.
 */
function scoreAllRows() {
  var ss = SpreadsheetApp.getActiveSpreadsheet();
  var data = ss.getSheetByName('scores').getDataRange().getValues();
  var header = data.shift();
  var m = profileModel_();
  var raw = m.rawInputs !== null;
  var out = [['model_version', 'status', 'profile', 'label', 'confidence', 'borderline',
              'second_profile', 'out_of_range', 'atypical', 'note']
              .concat(header, raw ? m.dims : [])];
  data.forEach(function (row) {
    var obj = {};
    header.forEach(function (k, i) { obj[k] = row[i]; });
    var r = m.score(obj);
    var dimScores = raw ? m.dims.map(function (d) { return r.scores ? r.scores[d] : ''; }) : [];
    out.push([m.meta.model_version, r.status, r.profile, r.label, r.confidence,
              r.borderline, r.second_profile, r.out_of_range, r.atypical, r.note]
              .concat(row, dimScores));
  });
  var sh = ss.getSheetByName('profiles') || ss.insertSheet('profiles');
  sh.clearContents();
  sh.getRange(1, 1, out.length, out[0].length).setValues(out);
}
