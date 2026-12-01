# Contributing to WeedR

Thank you for your interest in contributing to WeedR! This project exists to make reproducible weed-science data analysis accessible to everyone, and contributions from the community make it stronger.

## Ways to contribute

- **Report a problem** — found a bug in a script, an error in a guide, or a dataset issue? Open an Issue.
- **Suggest an improvement** — clearer wording, a better example, a missing analysis step.
- **Add a dataset** — real or realistic weed-science data (with a data dictionary) that others can learn from.
- **Improve a function** — make the helpers in `/scripts/` more robust or more general.
- **Add a new module** — extend the curriculum (see ideas below).
- **Translate** — help make WeedR accessible in other languages.

## How to contribute code or content

1. **Fork** this repository to your own GitHub account.
2. **Create a branch** for your change (`git checkout -b my-improvement`).
3. **Make your change.** Keep R scripts clearly commented in the WeedR style — every step explained in plain language for learners.
4. **Test that scripts run** end to end in a clean R session before submitting.
5. **Open a Pull Request** describing what you changed and why.

## Style guidelines

- **Comment generously.** WeedR is a teaching resource first. Assume the reader is new to R.
- **Use real or realistic data.** Avoid `mtcars` and toy examples — use weed-science contexts.
- **Keep code in `/scripts/` reusable** (documented arguments, no hard-coded paths).
- **Licence:** code contributions are under MIT; content and data contributions are under CC BY 4.0. By contributing you agree to release your work under these licences.

## Ideas for future modules

- Weed-community ordination and diversity analysis with `vegan`
- Meta-analysis of herbicide-efficacy trials with `metafor`
- Spatial weed mapping with `sf` and `terra`
- Mixed-effects dose-response across multiple sites with `nlme`

## Code of conduct

All contributors are expected to follow the [R Consortium / R Community Code of Conduct](https://www.r-consortium.org/about/code-of-conduct). Be kind, be constructive, and assume good faith.

## Questions?

Open an Issue or contact the maintainer, Dr. Asad Asaduzzaman, Charles Sturt University.
