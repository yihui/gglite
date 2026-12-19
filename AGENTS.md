## Repository Overview

This is an R package that provides a lightweight interface to the AntV G2
JavaScript visualization library with a ggplot2-style API. It supports rendering
in R Markdown, litedown, Shiny, and standalone HTML previews.

**Project Type**: R package **Languages**: R, JavaScript (via CDN)

## Build and Test Instructions

Build the R package:

``` bash
R CMD build .
```

Install it with:

``` bash
R CMD INSTALL *_*.tar.gz
```

### Testing Conventions

-   Tests are in `tests/testit/test-*.R`
-   Use `testit` package for assertions
-   Wrap test conditions in `{}` and `()`, and use `%==%` for strict equality
-   Use `has_error()` instead of `tryCatch()` for error testing, and specify a
    matching error message to verify the intended error
-   Use `has_match()` instead of `grepl()` for string matching in tests; use
    `I()` for fixed strings and `!` for negative matches
-   Load the package with `library(gglite)` before testing
-   Never use `:::` to access internal functions in tests; testit exposes
    internal functions automatically, so call them directly
-   Add focused tests for new or fixed behavior

### Rendering Examples to HTML

Render `examples/*.Rmd` files with **litedown**, not rmarkdown.

To render an Rmd file to HTML (e.g., for inspection or headless browser
testing):

``` bash
Rscript -e 'litedown::fuse("path/to/foo.Rmd")'
# output: path/to/foo.html
```

Similarly, for an R script that generates a g2 plot, you can render it to HTML
via:

``` bash
Rscript -e 'litedown::fuse("path/to/foo.R")'
# output: path/to/foo.html
```

The GitHub Pages site is built by the `yihui/litedown/site` action, which calls
`litedown::fuse()` for every Rmd in the repo.

### G2 Reference

The AntV G2 repository is checked out locally under `G2/`. For G2 behavior
questions, inspect `G2/src/` and `G2/site/` first; these local files are the
source of truth. Do not fetch G2 source or documentation from GitHub when the
needed material is available in this checkout. Consult remote sources only when
the local checkout lacks the relevant material or a newer upstream version is
specifically needed.

-   **G2 source repository**: <https://github.com/antvis/G2>
-   **G2 documentation site**: <https://g2.antv.antgroup.com>

## Project Structure

### CI/CD Configuration

**GitHub Actions** (`.github/workflows/`):

-   `R-CMD-check.yaml` - Runs R CMD check on multiple platforms
-   `litedown-site.yml` - Builds and deploys the package site via litedown
-   `test-quarto-jupyter.yml` - Tests Quarto/Jupyter integration

## Important Conventions

### R Code Style

1.  **Assignment**: Use `=` instead of `<-` for assignment
2.  **Strings**: Use single quotes for strings (e.g., `'text'`)
3.  **Indentation**: Use 2 spaces (not 4 spaces or tabs)
4.  **Compact code**: Avoid `{}` for single-expression if statements; prefer
    compact forms when possible
5.  **Roxygen documentation**: Don't use `@description` or `@details` explicitly
    — just write the description text directly after the title. Don't use
    `@title` either.
6.  **Examples**: Avoid `\dontrun{}` unless absolutely necessary. Prefer
    runnable examples that can be tested automatically.
7.  **Function definitions**: For functions with many arguments, break the line
    right after the opening `(`, indent arguments by 2 spaces, and try to wrap
    them at 80-char width.
8.  **Re-wrap code**: Always re-wrap the code after making changes to maintain
    consistent formatting and line length.
9.  **JavaScript in R**: Use `const` and arrow functions (`=>`) in JS,
    `type="module"` for inline scripts, `defer` for external scripts.
10. **Implicit NULL**: Don't write `if (cond) foo else NULL`; the `else NULL` is
    unnecessary since R's `if` without `else` already returns `NULL`.
11. **Return NULL**: Never write `return(NULL)`; use `return()` instead since R
    functions return `NULL` by default when no value is given.
12. **US spelling**: Use US spelling throughout all documentation, code
    comments, and example text (e.g., "color" not "colour", "center" not
    "centre", "summarize" not "summarise").
13. **DRY (Don't Repeat Yourself)**: Never duplicate code. When the same logic
    appears more than once, factor it into a shared helper function. This
    applies to expressions, patterns, and multi-line blocks alike.
14. **Example plot reuse**: In Rmd and Rd examples, define a base chart object
    (e.g., `p = g2(df, y ~ x) |> mark_line()`) once and reuse it with `p |>` for
    subsequent variations. Group related examples together so readers can
    compare them without scrolling past unrelated chart types. Never interrupt a
    series of bar-chart examples with a scatter-plot example.
15. **Short pipes on one line**: When a pipe chain fits within 80 characters,
    keep it on a single line. Only break after `|>` when the full expression
    would exceed 80 characters. For example, write
    `p |> slider_x() |> slider_y()` rather than splitting across three lines.

### Variables and Formula Interface

gglite does **NOT** use non-standard evaluation (NSE). Variables can be
specified either as character strings (`x = 'mpg'`) or via the formula interface
(`y ~ x`). **Prefer the formula interface** in examples and documentation
because it is more concise and readable:

``` r
# Preferred: formula interface
g2(mtcars, hp ~ mpg)

# Also valid: character strings
g2(mtcars, x = 'mpg', y = 'hp')
```

For single-variable distributions, omit the LHS:

``` r
g2(mtcars, ~ mpg)   # histogram
```

The formula interface also works for other aesthetic channels by passing a
one-sided formula as a named argument:

``` r
g2(iris, Sepal.Length ~ Sepal.Width, color = ~ Species)
g2(mtcars, hp ~ mpg, color = ~ cyl, size = ~ wt)
g2(iris, Sepal.Length ~ Sepal.Width, shape = ~ Species)
```

**Drop explicit marks that can be automatically inferred.** gglite's
`auto_mark()` detects the appropriate mark from the data types. Only specify a
mark explicitly when you need a non-default one:

``` r
# Preferred: auto-inferred scatter plot
g2(mtcars, hp ~ mpg)

# Only do this when you need something non-default
g2(mtcars, hp ~ mpg) |> mark_line()
```

### Before Committing or Pushing

Obtain the user's explicit approval unless they have authorized it in advance.
Write clear, descriptive commit messages that explain what changed and why
when the reason is not obvious; avoid vague summaries.
For each PR:

1.  **Always re-roxygenize**: Run `roxygen2::roxygenize()` after changing any
    roxygen documentation to update man files
2.  **Merge latest main before pushing**: Before pushing to a branch or PR,
    merge the latest `main` branch. If there are merge
    conflicts, resolve them before pushing.
3.  **Bump version in PRs**: Bump the patch version number in DESCRIPTION once
    per PR (on the first commit or when you first make changes), not on every
    commit to the PR
4.  **Update NEWS.md**: Document changes in `NEWS.md`, except for v0.1. Its
    first heading represents the next CRAN release and has the form
    `# gglite x.y` (not `x.y.0`).

## Package API

The main entry point is `g2()` which creates a chart object, then pipe operators
(`|>`) chain mark, scale, coordinate, interaction, theme, and component
functions:

``` r
g2(mtcars, hp ~ mpg) |>
  scale_x(type = 'log') |>
  theme_dark() |>
  title_('Motor Trend Cars')
```
