# AGENTS.md

Guidance for AI coding agents (GitHub Copilot, Copilot CLI, and similar tools)
working on the ShapeToolKit R package. Read this file before making changes.

## Project Overview
- ShapeToolKit is an R package for morphometric shape analysis (EFA, PCA,
  morphospace gap detection, stability analysis) with a Shiny app.
- The app source of truth is `inst/app/app.R`, launched by `run_shape_app()`.
  Do not reintroduce a root-level `app.R`.
- Branch for the ongoing overhaul: `clean-up`.
- `CLEANUP_PROJECT.md` (buildignored) is the master plan and work log. When you
  finish a clean-up task, tick its checkbox and add a row to its work log.

## Goal
- Treat the package as `R CMD check` first: 0 errors, 0 warnings, 0 notes.
- Prefer changes that keep namespace loading, examples, and documentation clean.
- Make the smallest safe edit that fixes the issue, then verify it before
  broad refactors. Avoid unrelated changes.

## Source Of Truth
- Roxygen comments in `R/` are the source of truth for `NAMESPACE` and `man/`.
- Do not hand-edit `NAMESPACE` or `man/*.Rd`. Regenerate them with
  `devtools::document()`.
- After changing roxygen, regenerate documentation and check the diff for
  unrelated churn.

## Namespace And Imports
- Keep runtime dependencies in `DESCRIPTION` `Imports`. Use `Suggests` only for
  test-only, vignette-only, or optional code paths.
- Optional packages (`av`, `webshot2`, `chromote`, `alphahull`, `readODS`, ...)
  must be guarded with `requireNamespace()`. When missing, report the install
  command with `warning()` or a UI message.
- Base-R functions from stats, graphics, grDevices, and utils are imported with
  `@importFrom` tags in the `R/HaugShape-package.R` namespace block. Do not
  suppress R CMD check globals with `globalVariables()`.
- Use `.data$col` for data-masked column references in dplyr code.
- When adding an S3 method, import the generic from its host package.

## Dependency Installation
- Never install packages silently. Do not call `install.packages()` from app
  modules or package code. Check availability, then show the install command or
  use the opt-in prompt in `R/package_install_prompt.R`.
- Do not add load-time side effects or global assignments.

## Check Safety
- Package code must load cleanly with only its stated dependencies.
- Keep examples self-contained and runnable in a clean check environment, using
  data shipped with the package. Use `\dontrun{}` or `\donttest{}` only when
  truly necessary.
- Do not reference placeholder objects that exist only in a developer workspace.

## ASCII And Documentation
- Use ASCII in source code, roxygen, examples, messages, and labels unless a
  Unicode character is essential.
- Avoid en dashes, em dashes, multiplication signs, Unicode minus signs, and
  math symbols. Prefer `0-1`, `x`, `+/-`, and `1-gap`.
- Update directly related documentation: roxygen, vignettes, README, and a
  `NEWS.md` entry for user-visible changes.

## Gap Detection Rules
- Keep `R/gap_detection.R` free of non-ASCII text in roxygen and messages.
- The 2D `detect_morphospace_gaps()` defaults to `hull_type = "convex"`.
  `"alpha"` requires the suggested package `alphahull` and falls back to a
  convex hull with a warning when it is missing.
- Keep `detect_morphospace_gaps()` examples self-contained and check-safe.

## Tests
- Put behavioral coverage in `tests/testthat`, not in ad hoc scripts.
- Add tests only for behavior your change introduces or fixes: a few focused
  cases that would fail without the change, covering edge cases. Do not write
  tests that only check defaults, constants, exports, or language behavior.
- Update or add tests when changing validation, dependency handling, example
  assumptions, or output structure.
- Keep standalone smoke-test scripts lightweight; they do not replace tests.

## Repository Hygiene
- Do not add scratch scripts, `.Rhistory`, check logs, or `Rplots.pdf` to the
  repository. Use `.gitignore` and `.Rbuildignore` for generated files.
- Do not commit secrets or machine-specific paths.
- Keep the package root limited to standard package files plus buildignored
  project documents.

## Environment (Windows)
- In PowerShell, `R` resolves to the `Invoke-History` alias. Call R by its full
  path, for example `"C:\Program Files\R\R-4.5.1\bin\x64\Rscript.exe"`.
- Run tests with `Rscript -e "devtools::test()"`. For one file, use
  `devtools::test(filter = "gap-detection$")`.
- Build the tarball outside the repository, and run `R CMD check` on it from a
  temp directory, so generated files stay out of the repo.
- Pandoc may be unavailable, so vignette builds can produce warnings. Use
  `--no-vignettes --no-build-vignettes` for quick checks.

## Workflow
1. Read the relevant code and `CLEANUP_PROJECT.md` before changing anything.
2. Make the code change first, then regenerate docs with `devtools::document()`.
3. Run the smallest useful validation, then broaden only if needed.
4. Verify load errors and examples before spending time on broader warnings.
5. Preserve existing style and public APIs unless the fix requires a deliberate
   change.
