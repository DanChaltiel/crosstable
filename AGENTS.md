# Development guidelines

## Code style

- Use `=` for assignments and `%>%` for pipelines.
- Prefer tidyverse functions unless base R is simpler. Prefer `.by` to
  `group_by()` when applicable.
- Prefer `glue()` to [`paste()`](https://rdrr.io/r/base/paste.html) and
  [`paste0()`](https://rdrr.io/r/base/paste.html). Do not use
  [`sprintf()`](https://rdrr.io/r/base/sprintf.html).
- Avoid explicit integer literals such as `1L` unless required.
- Introduce meaningful intermediate variables when they improve
  readability, especially for complex logical conditions.
- Avoid redundant type conversions and unnecessary intermediate objects.
- Comment non-obvious decisions and major logical steps rather than
  self-explanatory operations.
- Review commented-out code and remove it only if obsolete.
- Prefer Markdown in Roxygen documentation.
- In `NEWS.md`, reference the issue when available, otherwise the pull
  request. Avoid redundant references.

## Design and scope

- Favor simple, readable solutions over premature abstractions,
  optimizations, or excessive defensive programming.
- Avoid speculative support for marginal use cases, particularly when it
  introduces dependencies or complexity.
- Keep changes focused. Discuss unrelated improvements rather than
  including them in the current PR.
- Preserve existing behavior, API, and statistical conventions unless
  changing them is explicitly within scope.

## NSE and data masking

- Prefer bare column names for static references when the intended
  schema is known and lookup is unambiguous.
- Use
  [`utils::globalVariables()`](https://rdrr.io/r/utils/globalVariables.html)
  for verified NSE false positives. Keep declarations close to the
  relevant code where practical and be cautious with generic names.
- Use `.env$var` for external variables when data-mask collisions are
  possible.
- Prefer `.data[[var]]` to `!!sym(var)` for dynamic column lookup.
- Use `.data$col` selectively when strict column lookup matters, not
  systematically.
- Use [`all_of()`](https://tidyselect.r-lib.org/reference/all_of.html)
  or [`any_of()`](https://tidyselect.r-lib.org/reference/all_of.html) as
  appropriate for dynamic tidyselect selections.

## Tests and validation

- Add focused regression tests, keeping test complexity and coverage of
  edge cases proportionate to the actual risk.
- For statistical calculations, test numerical results against
  independent reference values rather than relying solely on snapshots.
- Never update snapshots merely to make tests pass. Investigate and
  explain differences; snapshot changes must be reviewed and approved by
  the maintainer.
- Run targeted tests during development and broader package checks
  before merging.
