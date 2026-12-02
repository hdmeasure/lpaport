# lpaport (JavaScript)

Dependency-free scorer for latent profile (Gaussian mixture) models exported
from R with [lpaport](https://github.com/hdmeasure/lpaport). Works in
browsers, Node.js, and Google Apps Script.

```js
const LpaPort = require('lpaport');
const model = LpaPort.load(modelJson);   // object or JSON string
const r = model.score({ dim1: 2.3, dim2: 1.8, dim3: 3.1 });
console.log(r.profile, r.label, r.confidence, r.borderline);
```

Loading runs the self-check embedded in the file and throws if it fails.
`LpaPort.conform(model, cases)` runs the conformance cases written by
`lpa_test_cases()` in R. An Apps Script example is in the repository under
`js/apps-script/`.

License: MIT.
