# lpaport (Python)

Pure-Python scorer (no dependencies) for latent profile (Gaussian mixture)
models exported from R with [lpaport](https://github.com/hdmeasure/lpaport).

```python
import lpaport

model = lpaport.load("model.json")
r = model.score({"dim1": 2.3, "dim2": 1.8, "dim3": 3.1})
print(r["profile"], r["label"], r["confidence"], r["borderline"])
```

Command line:

```bash
python -m lpaport conform model.json cases.json
```

Loading runs the self-check embedded in the file and raises if it fails.

License: MIT.
