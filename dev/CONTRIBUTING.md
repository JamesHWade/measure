# Contributing to measure

This outlines how to propose a change to measure. For more detailed info
about contributing to this, and other tidyverse packages, please see the
[**development contributing guide**](https://rstd.io/tidy-contrib).

## Fixing typos

You can fix typos, spelling mistakes, or grammatical errors in the
documentation directly using the GitHub web interface, as long as the
changes are made in the *source* file. This generally means you’ll need
to edit [roxygen2
comments](https://roxygen2.r-lib.org/articles/roxygen2.html) in an `.R`,
not a `.Rd` file. You can find the `.R` file that generates the `.Rd` by
reading the comment in the first line.

## Bigger changes

We keep the project backlog in [GitHub
Issues](https://github.com/JamesHWade/measure/issues). For a bigger
change, search for an existing issue or open one to discuss the proposal
before starting work. If you’ve found a bug, please file an issue that
illustrates the bug with a minimal
[reprex](https://www.tidyverse.org/help/#reprex) (this will also help
you write a unit test, if needed).

### Pull request process

- Fork the package and clone onto your computer. If you haven’t done
  this before, we recommend using
  `usethis::create_from_github("JamesHWade/measure", fork = TRUE)`.

- Install all development dependencies with
  `devtools::install_dev_deps()`, and then make sure the package passes
  R CMD check by running `devtools::check()`. If R CMD check doesn’t
  pass cleanly, it’s a good idea to ask for help before continuing.

- Create a Git branch for your pull request (PR). We recommend using
  `usethis::pr_init("brief-description-of-change")`.

- Make your changes, commit to git, and then create a PR by running
  `usethis::pr_push()`, and following the prompts in your browser. The
  title of your PR should briefly describe the change. The body of your
  PR should contain `Fixes #issue-number`.

- For user-facing changes, add a bullet to the top of `NEWS.md`
  (i.e. just below the first header). Follow the style described in
  <https://style.tidyverse.org/news.html>.

### Code style

- Follow the tidyverse [style guide](https://style.tidyverse.org). The
  [R quality
  checks](https://github.com/JamesHWade/measure/blob/main/.github/workflows/quality.yaml)
  run `air format --check .` and `jarl check .` on every pull request.
  Run both commands from the repository root before pushing. If Air
  flags a file, run `air format path/to/file.R` and review the diff.

- We use [roxygen2](https://cran.r-project.org/package=roxygen2), with
  [Markdown
  syntax](https://cran.r-project.org/web/packages/roxygen2/vignettes/rd-formatting.html),
  for documentation.

- We use [testthat](https://cran.r-project.org/package=testthat) for
  unit tests. Contributions with test cases included are easier to
  accept.

### Show the measurements

Give readers a look at the signal before you ask them to interpret a
number. For example, show the area under a peak next to the integration
result. To explain what a preprocessing step changes, plot the same
sample before and after and use common axes where the units allow it.

Draw the figure from the data in the example. Label the axes with units,
identify simulations and predictions, and leave gaps where readings are
missing. Tell readers what to look for in the plot. Set `fig.alt` in the
knitr chunk and check the rendered page for legible labels and lines.

## Code of Conduct

Please note that the measure project is released with a [Contributor
Code of
Conduct](https://jameshwade.github.io/measure/dev/CODE_OF_CONDUCT.md).
By contributing to this project you agree to abide by its terms.
