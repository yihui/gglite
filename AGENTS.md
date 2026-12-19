# gglite

An R package providing a ggplot2-style interface to AntV G2.

## Testing and rendering

- Tests are in `tests/testit/test-*.R` and use `testit`. Load `library(gglite)`
  before testing; testit exposes internal functions, so do not use `:::`.
- Do not add trivial tests that merely restate constants or implementation;
  prioritize meaningful user-visible behavior and regressions.
- Wrap conditions in `{}` and `()` and use `%==%` for strict equality.
- Use `has_error()` with a matching error message, and `has_match()` with `I()`
  for fixed strings or `!` for negative matches.
- Render Rmd and R examples with `litedown::fuse()`, not rmarkdown. The
  `yihui/litedown/site` action uses `litedown::fuse()` for the site.
- For G2 behavior, inspect the local `G2/src/` and `G2/site/` first. Consult
  remote sources only if the checkout lacks the material or newer upstream
  behavior is needed.

## Code and documentation

- **DRY:** Reuse or extract shared logic instead of duplicating expressions,
  patterns, or blocks.
- Keep feature and bug-fix code changes minimal without compromising
  correctness. Documentation, comments, and commit messages should be as clear
  and complete as needed, not artificially brief.
- Use `=` for assignment, single-quoted strings, two-space indentation, and
  compact single-expression `if` statements. Omit `else NULL` and use
  `return()` rather than `return(NULL)`.
- Wrap long function arguments after the opening `(`; aim for 80 columns.
  Keep pipe chains on one line when they fit.
- In JavaScript use `const` and arrow functions; use `type="module"` for inline
  scripts and `defer` for external scripts.
- Use US spelling. In roxygen, omit `@title`, `@description`, and `@details`;
  prefer runnable examples over `\dontrun{}`.
- In Rmd and Rd examples, reuse a base chart for variations and keep related
  examples together. Never hard-wrap entries in `NEWS.md`.
- The API does not use NSE. Prefer formulas in examples: `g2(mtcars, hp ~ mpg)`,
  `g2(mtcars, ~ mpg)`, or
  `g2(iris, Sepal.Length ~ Sepal.Width, color = ~ Species)`. Character column
  names are also supported.
- Omit explicit marks when `auto_mark()` can infer the desired mark.

## Before committing or pushing

Obtain the user's explicit approval unless they have authorized it in advance.
Write clear, descriptive commit messages that explain what changed and why
when the reason is not obvious; avoid vague summaries.

- Run `roxygen2::roxygenize()` after changing roxygen documentation.
- Before creating a branch, fetch the remote and branch from the latest
  intended upstream base (for example, `origin/v5` for a G2 PR).
- Never force-push unless the user explicitly authorizes it.
- Before pushing to a branch or PR, merge the latest `main` and resolve any
  conflicts.
- Bump the patch version in DESCRIPTION once per PR.
- Update `NEWS.md` except for v0.1. Its first heading denotes the next CRAN
  release and has the form `# gglite x.y`, not `x.y.0`.
