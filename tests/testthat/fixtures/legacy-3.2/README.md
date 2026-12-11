# Pmetrics 3.2 objects

Objects saved by Pmetrics 3.2.7 (commit ef474a14, the last release before
INPUT/OUTEQ became exact labels). They carry 3.2 method bodies and the
`input_N`/`outeq_N` labels 3.2 sent to the backend, so the tests in
`test-legacy-3.2-objects.R` exercise the real upgrade path.

To regenerate, install Pmetrics at that commit into a separate library and run:

```bash
LIB32=/path/to/lib OUT=tests/testthat/fixtures/legacy-3.2 Rscript tests/testthat/fixtures/legacy-3.2/make-fixtures.R
```
