# clinical 0.2

* Fix incorrect intersections caused by counting duplicate values across
  concatenated inputs. Intersections now use successive `base::intersect()`
  calls, preserving base semantics for types, missing values and empty results.
* Compatibility: results are no longer always character vectors or `NULL`;
  their types and ordering now follow base R on the installed R version.
* Fix continuous summaries for sparse and constant data and respect the requested
  range in the Total column.
* Align appended clinical analyses by group column names, accept character and
  logical categories, and correctly validate formatted clinical tables.
* Add `write_excel(ma, path)` and the `writexl` dependency to save clinical
  summary objects directly to Excel.
* When exact Fisher testing exceeds computational limits, warn and retry with
  100,000 Monte Carlo simulations. Preserve explicit exact/simulation requests
  and forward analysis options through `add_analysis()`.
