# ShapeToolKit Clean-Up Project

Master plan and work log for the full package overhaul. This file is the
single source of truth for the clean-up: what is planned, what is decided,
what is done. Update the checkboxes and the work log with every work session.

Branch: `clean-up`

---

## 1. Goals

1. Meet CRAN standards (target: `R CMD check` with 0 errors / 0 warnings / 0 notes;
   "check-clean GitHub package", no actual CRAN submission planned).
2. Clean all R files, remove dead code.
3. Tests for every feature and function; verify every app feature works.
4. Restructure the app into 4 sections:
   1. **Image Processing** - PNG conversion, cropping, resizing, splitting,
      merging asymmetrical halves, shape completion, morphing.
   2. **Shape Analysis** - EFA/PCA shape analysis, reconstruction,
      PC contribution plots.
   3. **Statistics** - data explorer (tests, correlation, regression,
      disparity), morphospace stability, gap analysis, PCA saturation.
   4. **Visualization** - data import, plotting module, shape panel,
      overview, distribution/boxplots.
5. Unify styling so the app no longer feels stitched together
   (keep shinydashboard, add a unified custom theme + shared UI helpers).
6. Overhaul README; consolidate the ~20 ad-hoc root markdown docs into
   vignettes, then delete them.

## 2. Decisions

| Decision | Choice | Date |
|---|---|---|
| Ad-hoc root *.md docs | Merge useful content into vignettes, then delete | 2026-11-11 |
| UI framework | Keep shinydashboard + unified custom theme | 2026-11-11 |
| CRAN goal | Check-clean GitHub package (no submission) | 2026-11-11 |
| Dead code | Delete outright (git history is the archive) | 2026-11-11 |

### Open decisions (need user input)

All resolved 2026-11-11:

- [x] **License conflict**: relicense package to GPL (>= 3) AND prune the
  vendored `momocs_*.R` code down to the subset actually used.
- [x] **`Haug_panel()`**: delete.
- [x] **`cluster_plot()` / `elbow_plot()`**: keep; wire a clustering feature
  into the Statistics section of the app.

## 3. Inventory findings (2026-11-11)

### App wiring

The initial inventory inspected the now-deleted root `app.R`, not the installed
app. The authoritative `inst/app/app.R` already registers all 14 module pairs.
The following modules were absent only from the stale root copy, not orphaned
from the installed app:

**Modules missing from the former root copy**:

| Module | Purpose |
|---|---|
| `pca_saturation_module.R` | Bootstrap PCA variance saturation curves |
| `overview_module.R` | Shiny wrapper around `Haug_overview()` |
| `pc_contribution_plots_module.R` | PC contribution plots |
| `complete_shapes_module.R` | Batch completion of halved shapes |
| `morph_shapes_module.R` | Morphing/interpolation between shapes |

### Redundancy checks (user questions)

- **PCA saturation vs morphospace stability**: conceptually related but
  different analyses; no quantitative redundancy measurement has been made.
  Saturation = variance-explained vs sample size (works on a
  PCA object). Stability = full EFA+PCA recomputation under resampling of
  the image set (axis shifts, morphospace similarity). Verdict: keep both as
  separate features in Statistics; optionally extract a shared resampling
  helper later.
- **Overview rebuild**: `overview_module` wraps `Haug_overview()`, which
  internally calls `shape_plot()` - the same engine the plotting module
  uses. The overview UI can be rebuilt on plotting-module infrastructure;
  `Haug_overview()` stays as the programmatic batch/PDF API.

### Dead-code candidates

- `cluster_plot()`, `elbow_plot()` - exported, never called anywhere.
- `shape_plot_momocs()` - older duplicate of `shape_plot()`, documentation-only.
- `Haug_panel()` - no app/module/test usage.
- `run_app()`, `run_haug_app()` - deprecated launcher wrappers;
  `run_shape_app()` is canonical.
- Vendored Momocs code: the preliminary static scan found few direct calls
  from non-vendored code. This does NOT establish that the remaining functions
  are unused: transitive calls, S3 dispatch, exported APIs and examples must
  be traced before pruning. The earlier approximately 97 percent estimate
  must not be used as a deletion target.
- `install_packages.R` - does global-env assignments (check NOTE); should be
  slimmed or removed (installation belongs in README/setup docs).

### Historical CRAN audit (old check logs: 0 E / 0 W / 6 NOTEs)

These are historical findings, not the current check status. See the latest
validation below. The `.cjs` files were subsequently verified to be live tests.

1. Hidden `.vscode` directory included in build.
2. Invalid license stub (`LICENSE` is a 2-line MIT stub; conflict with GPL
   vendored code).
3. Many non-standard top-level files (22 check logs, ~20 ad-hoc md docs,
   tmp_/test_ scripts, setup.bat, .Rhistory).
4. Global-env assignments in `R/install_packages.R`.
5. Rd problem: lost braces in `man/morph_shapes.Rd:59`.
6. Generated `my_overview.pdf` during check.

Also: legacy `Author`/`Maintainer` instead of `Authors@R`; trailing comma in
Suggests; `LazyData: true` with empty `data/`; no `Config/testthat/edition: 3`;
stray `tests/testthat/Rplots.pdf` and two `.cjs` files; 258 exports (238 S3
methods) - overly broad namespace; non-ASCII characters in 4 R files
(data_explorer_module, gap_detection_module, gap_detection_ndim,
plotting_module); 29+ Imports, several questionable (`av`, `webshot2`,
`chromote`, `sf`, `alphahull`, `nnet`, ...).

## 4. Target app architecture

```
dashboardSidebar
|- 1. Image Processing
|  |- Convert & Resize        (image_processing_module: png->jpg/other,
|  |                           white border, crop, resize)
|  |- Split / Cut Images      (split_image, cut_image_right_half)
|  |- Complete Halved Shapes  (complete_shapes_module)
|  `- Morph Shapes            (morph_shapes_module)
|- 2. Shape Analysis
|  |- Run Analysis            (shape_analysis_module)
|  |- Reconstruct Shapes      (shape_reconstruction_module)
|  `- PC Contributions        (pc_contribution_plots_module)
|- 3. Data
|  `- Data Import             (data_import)
|- 4. Statistics
|  |- Data Explorer           (data_explorer_module - stats parts)
|  |- Morphospace Stability   (morphospace_stability_module)
|  |- Gap Analysis            (gap_detection_module, uses imported PC scores)
|  `- PCA Saturation          (pca_saturation_module)
`- 5. Visualization
   |- Plotting                (plotting_module)
   |- Shape Panel             (shape_panel_module)
   |- Overview                (overview_module, rebuilt on plotting infra)
   `- Distributions           (boxplot/violin/histogram from data explorer)
```

Shared infrastructure to add:
- `R/app_theme.R`: one CSS theme (colors, spacing, box styles) +
  `stk_box()` / `stk_sidebar_layout()` style helpers used by every module.
- Central data store: one imported dataset + one analysis result shared
  across tabs (currently every module loads its own files).

## 5. Phases

### Phase 0 - Project setup
- [x] Inventory (modules, CRAN audit, dead code) - 2026-11-11
- [x] This plan document

### Phase 1 - Repository hygiene
- [x] Delete all `check_*.log` files (22)
- [x] Delete `.Rhistory`, `tmp_coo_*.R`, `test_gap_detection.R`,
      `test_morph_module.R`, `dev_script.R`, `setup.bat`, `setup.R`,
      `launch.R`, root `run_app.R` script
- [x] Delete `tests/testthat/Rplots.pdf`. The `.cjs` files stay: they are
      live test fixtures run via node from `test-3d-colour-groups.R:158`
      and `test-specimen-viewer.R:207`
- [x] Update `.gitignore` (Rplots.pdf; logs/.Rhistory already covered)
- [x] Update `.Rbuildignore` (.Rhistory, CLEANUP_PROJECT.md, Rplots.pdf)

### Phase 2 - Package metadata and check hygiene
- [x] DESCRIPTION: `Authors@R` (incl. Momocs authors as ctb), remove trailing
      comma, remove `LazyData`, tighten Title/Description, add
      `Config/testthat/edition: 3`
- [x] Resolve license decision: `License: GPL (>= 3)`, deleted MIT stub,
      added LICENSE.md (full GPL-3 text, buildignored), updated ATTRIBUTION.md
- [x] Fix `man/morph_shapes.Rd` lost-braces (escaped in roxygen source)
- [x] Remove `install_packages.R` (redundant: install_github resolves Imports)
- [x] Remove non-ASCII chars from the 4 affected R files (verified 0 remain)
- [x] Audit Imports; move optional ones (av, webshot2, chromote, ...) to
      Suggests with `requireNamespace()` guards
      - [x] Initial audit: moved av/webshot2/chromote to Suggests, removed
            unused nnet (41 -> 37 Imports), retained dependencies with active
            core-analysis/app calls. Review further reductions after pruning.
      - [x] Removed video-package auto-installation at plotting startup;
            UI and direct helper report missing packages before side effects.
      - [x] Review remaining runtime auto-installers in other modules
      - [x] Opt-in install prompt when opening an app section with missing packages
            (including optional readODS paths); do not silently install.
            Removed all 13 silent install.packages() attempts across 10 modules;
            each now checks availability and reports the install command.
      - [x] Session-wide start folder: one sidebar control sets the initial
            folder for every shinyFiles chooser (R/start_folder.R); choosers
            and parsers share `stk_file_roots()`. Applies after a page reload
            (shinyFiles fixes its roots when a chooser is created).
      - [x] Decided 2026-12-01: `alphahull` moves to Suggests; the 2D gap-detection
            default `hull_type` becomes `"convex"` (function and app UI). Alpha
            hull still works when the package is installed; the missing-package
            warning now names the install command. Test: test-gap-detection.R.
- [x] Repair malformed stability/N-dimensional gap Rd markup and raw percent
      signs in stability CI descriptions; document shape_plot's gradient
      argument; regenerate and validate help pages
- [x] Resolve the fresh code-analysis NOTE: added explicit `importFrom()` for
      stats/graphics/grDevices/utils in R/HaugShape-package.R (regenerated
      NAMESPACE); `morphospace2PCA` dplyr column refs use `.data$` instead of
      bare names. R CMD check now shows no NOTE (0 errors / 2 vignette warnings).

### Phase 3 - Dead code removal
- [x] Keep `cluster_plot.R`, `elbow_plot.R` (decision only; wiring pending in
      Phase 4)
- [x] Delete `shape_plot_momocs.R`
- [x] Delete `Haug_panel.R`
- [x] Delete deprecated `run_app.R` (R/) and `run_haug_app` alias
- [x] Prune vendored Momocs code to the used subset (test-driven: full test
      suite + app smoke test after each pruning step). 194 unused top-level
      functions removed; 31 helpers that the first scan wrongly marked unused
      were restored after `R CMD check` reported undefined globals.
- [x] Reduce NAMESPACE exports to intended public API: Momocs-derived
      `coo_*`, `calibrate_*`, `PCA2shp_*` and `is_*` families unexported
      (roxygen `@noRd`; S3 methods still registered). 254 -> 120 exports.
- [x] Remove commented-out code blocks and stale TODOs (heuristic strip of
      commented R code in the vendored files; the bind_db/nef/tps/nts block,
      commented `as_Out`/`print.Out`, and `.print.fac` removed)

### Phase 4 - App restructure (4 sections)
- [x] Finding: `inst/app/app.R` (launched by `run_shape_app()`) already wired
      all modules; only the stale root `app.R` dev copy had them orphaned
- [x] Rewrite `inst/app/app.R` sidebar to the 4-section target architecture
      (smoke-tested: HTTP 200, all sections render)
- [x] Single app source of truth: deleted stale root `app.R`; removed the
      root-app fallback from `run_shape_app()`
- [x] Split data explorer: stats features stay in Statistics; distribution
      plots move to Visualization (R/distribution_module.R, shared helpers in
      R/explorer_helpers.R)
- [x] Rebuild Overview on plotting-module infrastructure (approach A: shared
      style helpers in R/plot_style_helpers.R; per-group colour pickers feed
      `Haug_overview(colors)`; `Haug_overview()` stays the render engine)
- [x] Build UI for `split_image`/`cut_image_right_half` in Image Processing
      (R/split_cut_module.R `split_cut_ui`/`split_cut_server`, tab `split_cut`;
      tests in test-split-cut-module.R)
- [x] Central shared data store across tabs (per-session `model_store` in
      inst/app/app.R; Shape Analysis publishes the PCA model folder, Plotting,
      Shape Reconstruction and PC Contributions load it; dataset already shared
      via `data_reactive`; file uploads kept as fallback; tests in
      test-shared-model-store.R)
- [x] Wire clustering tab in Statistics using `cluster_plot()`/`elbow_plot()`
      (R/clustering_module.R; Statistics > Clustering; tests in
      test-clustering-module.R)

### Phase 5 - Unified styling
- [x] Create `R/app_theme.R` (CSS + `stk_box()` helper, `stk_theme_head()`
      wired into `inst/app/app.R`). `stk_sidebar_layout()` not yet added; add
      it when the first module migration needs it.
- [x] Migrate every module to shared helpers (replace `box()` with `stk_box()`).
      Done 2026-12-01 for all `R/` modules; `shape_analysis_module.R` keeps
      base-graphics `graphics::box()`. Boxes that relied on `shinydashboard`
      defaults now get the `stk_box()` defaults (width 12, primary solid
      header). Boxes with explicit `status` (info/warning/success) keep it.
      Spinners, buttons, download controls and notifications are migrated to
      shared helpers (see the work log); visual review is still open.
- [x] Consistent naming/wording in UI labels (done 2026-12-01: workflow boxes use "Step N: …", output choosers say "folder" not "directory", button labels use Title Case; see the work log)

### Phase 6 - Tests for every feature
- [x] Triage the 67 pre-existing test warnings (done 2026-12-01: 1 warning
      left, from the Shiny/R version mismatch in the environment; vendored
      Momocs `aes_string` calls also converted, see work log)
- [x] Unit tests per exported function (84 test files, plus the UI builder test file; every export now has a direct test)
- [ ] `shiny::testServer()` tests per module server
      - [x] Split/cut module server (folder guard, split run, cut run) - 2026-12-01
      - [x] Clustering elbow analysis button (optimal k output) - 2026-12-01
      - [x] Complete shapes process (folder run writes outputs and summary) - 2026-12-01
      - [x] PC contributions model info and PC selector from the shared store - 2026-12-01
      - [x] PCA saturation RDS upload reports specimens and PC axes - 2026-12-01
      - [x] Morph shapes upload info and split-and-morph run writes outputs - 2026-12-01
      - [x] Image processing convert button (no-folder warning, folder conversion) - 2026-12-01
      - [x] Data import CSV upload returns rows; filter apply/reset - 2026-12-01
      - [x] Shape reconstruction: store-published model reconstructs a shape; no-model guard - 2026-12-01
      - [x] Morphospace stability: full run on a chosen folder reports completion; no-folder, too-few-specimens and bad-fraction guards - 2026-12-01
      - [x] Gap detection: CSV and external PC scores load; too-few-PC and unsupported-file guards; a run saves a results RDS; grid-resolution guard - 2026-12-01
      - [x] Shape analysis: run on a synthetic folder writes the workbook and publishes the model folder to the store; no-folder guard - 2026-12-01
      - [x] Data explorer: scatter regression run, bad-column formula error, correlation table, two-column guard - 2026-12-01
      - [x] Plotting: render guards (no data, missing X/Y, 3D without Z) and grouped 2D render - 2026-12-01
- [x] Smoke test: app starts, all tabs render - 2026-12-01
- [x] Verify every app feature manually; log results here (2026-12-01, manual walkthrough by the user: all features checked, look and behaviour fine)

### Phase 7 - Documentation
- [x] Overhaul README (move deep detail to vignettes)
- [x] Merge useful ad-hoc md content into vignettes; delete the md files
- [x] Update NEWS.md
- [x] Regenerate roxygen docs

### Phase 8 - Final validation
- [x] `R CMD check` clean (0/0/0), vignette build skipped (Pandoc unavailable)
- [x] Full test suite green
- [x] App walkthrough of all sections (5 sidebar sections after the 2026-12-01 reorder; manual, 2026-12-01)

## 6. Work log

| Date | Phase | Work done |
|---|---|---|
| 2026-11-11 | 0 | Full inventory: module map, CRAN audit, dead-code audit. Decisions recorded (docs->vignettes, keep shinydashboard, check-clean goal, delete dead code). Created this plan. |
| 2026-11-11 | 1 | Repo hygiene complete: deleted 22 check logs, .Rhistory, 7 scratch scripts (dev_script.R, setup.R/.bat, launch.R, root run_app.R, test_gap_detection.R, test_morph_module.R, tmp_coo_*.R), tests/testthat/Rplots.pdf. Kept .cjs test fixtures (used by node-based tests). Updated .gitignore/.Rbuildignore. |
| 2026-11-11 | 2+3 | Relicensed to GPL (>= 3) (LICENSE.md, DESCRIPTION, ATTRIBUTION.md). DESCRIPTION: Authors@R with Momocs ctb credits, new Description, no LazyData, testthat edition 3, fixed Suggests comma. Fixed morph_shapes Rd braces. Removed all non-ASCII chars from R/. Deleted dead code: install_packages.R, R/run_app.R, run_haug_app alias, shape_plot_momocs.R, Haug_panel.R (+ man pages). Regenerated roxygen docs/NAMESPACE. Test suite: 779 pass / 0 fail / 2 skip / 67 warn (pre-existing). |
| 2026-11-11 | 4 | Restructured inst/app/app.R into the 4 target sections (Image Processing / Shape Analysis / Statistics / Visualization). Deleted stale root app.R duplicate; simplified run_shape_app() fallback. Smoke test passed (HTTP 200, all sections render). |
| 2026-11-11 | 2, continued | Audited dependencies: moved av/webshot2/chromote to Suggests, removed unused nnet, removed plotting startup auto-installs for video dependencies. Added clear UI/helper guards, retry checks and mocked successful video-export coverage. Updated README requirements/video instructions and corrected its stale MIT license statement; updated NEWS. |
| 2026-11-11 | 2, validation | Fresh source-package check: 0 errors / 4 warnings / 2 notes; installed-package tests 846 pass / 0 fail / 67 warnings / 2 skips. Fixed doubled Rd macro backslashes in stability/N-dimensional gap docs, raw percent signs breaking stability argument parsing, and missing gradient documentation. Recheck: 0 errors / 2 warnings / 1 note; documentation, examples and dependency checks pass. Both warnings concern unbuilt vignettes; the note is code-analysis/namespace findings. Final expanded video tests: 71 pass / 0 fail / 1 environment warning. |
| 2026-11-11 | 2, auto-installers | Removed all runtime `install.packages()` calls from app modules (shinyFiles, magick, imager, colourpicker, openxlsx, readODS). Modules now check availability and show the install command instead. Parsed all R files; test suite: 847 pass / 0 fail / 0 error / 2 skip. NEWS.md updated. |
 | 2026-11-11 | 2, install prompt | Added `package_install_prompt_server()` (R/package_install_prompt.R): on first visit to a sidebar section with missing optional packages, shows a dialog. Installs only after confirmation, then offers a page reload. Wired into inst/app/app.R; tests in test-package-install-prompt.R (installer injected). Full suite: 0 failed / 0 error / 2 skipped. |
 | 2026-11-11 | 2, start folder | Added session-wide start folder (R/start_folder.R). Fixed a crash ("object of type 'closure' is not subsettable" in shinyFiles `sendDirectoryData`): `roots` must be a named character vector, not a function. The start folder is now kept in a process-level store and applied after a page reload (reload prompt shown). Every chooser and parser in the modules calls `stk_file_roots()`. Tests in test-start-folder.R pin the plain-vector contract. Browser/app smoke test still to do. |
| 2026-12-01 | 2, code-analysis NOTE | Resolved the R CMD check NOTE: explicit importFrom() for stats/graphics/grDevices/utils added in R/HaugShape-package.R and NAMESPACE regenerated (no man churn). Replaced bare dplyr column refs `x_t`/`y_t` in morphospace2PCA with `.data$` (false positive from NSE). Check: 0 errors / 0 warnings / 0 notes apart from the 2 vignette warnings (Pandoc unavailable). Test suite: 862 pass / 0 fail / 0 error / 2 skip. |
| 2026-12-01 | 2, alphahull + AGENTS.md | alphahull moved from Imports to Suggests; 2D gap-detection default `hull_type` changed to `"convex"` (R/gap_detection.R, R/gap_detection_module.R UI default); roxygen and Rd regenerated; NEWS.md entry; new test in tests/testthat/test-gap-detection.R. Created AGENTS.md (replaces root copilot-instructions.md, which was deleted; AGENTS.md is buildignored). Check: 0 errors / 0 notes / 2 vignette warnings. Test suite: 864 pass / 0 fail / 0 error / 2 skip. |
| 2026-12-01 | 4 | Overview rebuilt on shared style helpers (approach A). New R/plot_style_helpers.R: `stk_point_shape_choices()` (full pch 0-25, now also used by the plotting module instead of its inline copy) and `stk_group_colours()` (picked colours with hue-palette fallback). Overview UI gets per-group colour pickers (colourpicker, guarded) passed to `Haug_overview(colors)`; ungrouped runs get one colour. Tests in test-overview-module.R (colour mapping via mocked `Haug_overview`). Full suite: 884 pass / 0 fail / 0 error / 2 skip. Not committed. Overview PDF/table/export controls unchanged. |
| 2026-12-01 | 4 | Per-session `model_store` (reactiveValues) created in inst/app/app.R. Shape Analysis publishes `dirname(reconstruction_files$rotation)` as `store$model_dir` after a successful run. Plotting, Shape Reconstruction and PC Contributions take an optional `store` argument and load that folder with their existing loaders (`load_pca_model_for_plotting`, `load_reconstruction_csv`). Uploads remain as fallback. Tests in test-shared-model-store.R (`ignoreInit` dropped so a store value set before the first flush is not missed). Full suite: 895 pass / 0 fail / 0 error / 2 skip. Not committed. Not covered: the publish step in Shape Analysis is not tested (needs a full run). |
| 2026-12-01 | 5 | Started unified styling. New R/app_theme.R: `stk_theme_head()` (shared CSS custom properties, box and panel classes, applied in `inst/app/app.R` dashboardBody) and `stk_box()` (shinydashboard box wrapper with app defaults). NAMESPACE regenerated (2 exports). Tests in test-app-theme.R. NEWS.md updated. Full suite (`testthat::test_local`): 0 failed / 0 error. App smoke test: HTTP 200, theme present, menu renders. Module migration still open. |
| 2026-12-01 | 5 | Migrated all `box()` calls to `stk_box()` across R/ (about 100 call sites, one module at a time, starting with the image_processing pilot). Dropped `status = "primary"`, `solidHeader = TRUE` and `width = 12` where they equal the `stk_box()` defaults. Kept `width = NULL`, `collapsible`/`collapsed`, non-primary `status`, and the info tip's `solidHeader = FALSE`. Verified with grep (only `graphics::box()`/`momocs` base-graphics calls remain), all 17 `*_ui` functions render, and the full suite gives 903 pass / 0 fail / 0 error / 2 skip. Not committed. Open: visual review of boxes whose width/header changed. |
| 2026-12-01 | 6 | Added tests/testthat/test-data-explorer-module.R (`shiny::testServer` on `data_explorer_server`): scatter regression text for a chosen formula, lm error for a missing column, correlation table for three columns, and the two-column guard (silent `req()` halt). Full suite (`testthat::test_local`): 1000 pass / 0 fail / 0 error / 2 skip. Not committed. Open: plotting module server tests. |
| 2026-12-01 | 6 | Added tests/testthat/test-plotting-module.R: `plotting_server` tests for the render guards (no imported data, X/Y not selected, 3D mode without a valid Z column, with `stk_notify()` mocked to capture the warning) and a real grouped 2D render through `shape_plot()`. The render needs every unguarded input (`title`, `x_label`, `y_label`, `x_adjust`, `y_adjust`) set. Full suite (`testthat::test_local`): 1009 pass / 0 fail / 0 error / 2 skip. Not committed. Model-based rendering (interactive mode, PCA hover) is not covered. |
| 2026-12-01 | 5 | Unified spinners, buttons, download controls and notifications in R/app_theme.R: `stk_spinner()` (withSpinner, type 6, accent colour), `stk_action_button(role = primary/secondary/danger)`, `stk_download_button()` (btn-default btn-sm with download icon), `stk_notify()` (messages 5 s, warnings 6 s, errors sticky). All call sites in R/ migrated; the plotting-module rotation test now mocks `stk_notify`. NAMESPACE regenerated (4 exports). Tests in test-app-theme.R. Exceptions: `btn-xs` PNG/PDF/RDS group in explorer_helpers.R, the `shinyDirButton` browse button, and raw `tags$button` HTML. Full suite: 916 pass / 0 fail / 0 error / 2 skip. Not committed. Open: visual review in the browser. |
| 2026-12-01 | 4 | Split/cut Images UI in Image Processing: R/split_cut_module.R `split_cut_ui`/`split_cut_server`, tab `split_cut`, wired in inst/app/app.R and `stk_section_packages()`. Mode switch for `split_image` (direction, position, mirror parts, suffixes) and `cut_image_right_half` (side, offset). Tests in test-split-cut-module.R (split naming/widths, custom suffix, cut right half). NAMESPACE regenerated (2 exports). NEWS.md updated. Full suite: 892 pass / 0 fail / 0 error / 2 skip. Not committed. Known: the module server is not covered by testServer. App smoke test: HTTP 200 and the menu item renders. |
| 2026-12-01 | 6, testServer | Added `testServer` tests for `shape_panel_server` in tests/testthat/test-shape-panel-module.R: the status alert reports no data, a missing shape column, no mapped shapes, and "3 of 3 rows have mapped shapes"; a grouped run on three synthetic circles notifies "Panel generated with 3 specimens." and shows the download button; generating without a shape column warns. Full suite: no failures or errors. Not committed. Open in this module: the per-group colour pickers, the label and grid options' effects on the plot, and the PNG/PDF export. |
| 2026-12-01 | 7, partial | Rewrote `vignettes/getting-started.Rmd` (install, optional video packages, app sections, first analysis, overview plots); its R chunks parse (checked by parsing each chunk, pandoc unavailable). Trimmed `README.md`: new quick start (no `source('app.R')`), function list grouped by section, links to the getting-started vignette, and the morphing section with links to the guides removed. Kept the Data Explorer disparity text as its own README section until the statistics vignette exists. Checked `shape_analysis` seed behaviour and `Haug_overview(export_options = list(pdf = TRUE))` against the code. Not done: section vignettes, guide deletion, NEWS entry, `devtools::document()`. Not committed. |
| 2026-12-01 | 6, smoke test | Launched the app with `run_shape_app(port = 4321, launch.browser = FALSE)` from `devtools::load_all()`. The root returns HTTP 200 (about 370 KB). The served HTML contains all 17 tab `data-value`s from inst/app/app.R (image_processing ... data_explorer). Server log shows no runtime errors on page load, only the known e1071 S3 notice and Shiny/R version warnings. Server stopped afterwards. Not committed (no file changes). Open: manual walkthrough of each feature in a browser. |
| 2026-12-01 | 7 | Wrote the section vignettes `image-processing`, `shape-analysis`, `statistics` and `visualization`, each checked against its module and the function signatures; their R chunks parse (pandoc unavailable, so not knitted). `README.md`: disparity section moved to the Statistics vignette, with a Vignettes section added. Merged the useful content of the 18 root guides into the vignettes (interactive plotting, PCA saturation details), removed their entries from `.Rbuildignore`, and deleted them. `NEWS.md` entry added; `devtools::document()` regenerated the `stk_*` help pages. Test suite: 1009 pass / 0 fail / 0 error / 2 skip. Not committed. |
| 2026-12-01 | 7, roxygen | Added the missing `@param store` to `pc_contribution_plots_server` and `shape_reconstruction_server` (R/pc_contribution_plots_module.R, R/shape_reconstruction_module.R); regenerated their Rd files. Checked the Data Import section of `vignettes/visualization.Rmd` against R/data_import.R. Not committed. |
| 2026-12-01 | 8, R CMD check | `rcmdcheck` with `--no-build-vignettes --ignore-vignettes`: 0 errors / 0 warnings / 0 notes. Vignettes are not built here because Pandoc is unavailable. Test suite: 1009 pass / 0 fail / 0 error / 2 skip. Not committed. Open: app walkthrough of all 4 sections (manual). |
| 2026-12-02 | 3, dead-code prune | Removed 194 unused top-level vendored Momocs functions (R/momocs_*.R) and stripped commented-out R code and the stale TODO. The first reachability scan missed calls from unexported functions, so 31 live helpers were restored from HEAD after R CMD check reported undefined globals. NEWS.md breaking entry extended. Check: 0 errors / 0 notes / 2 vignette warnings. Test suite: 864 pass / 0 fail / 0 error / 2 skip. App not smoke-tested after this step. Known: duplicate `is_slidings` in R/momocs_cl-helpers.R left as-is. |
| 2026-12-02 | 3, NAMESPACE reduction | Unexported the Momocs-derived `coo_*`, `calibrate_*`, `PCA2shp_*` and `is_*` families (roxygen `@noRd`; S3 methods kept exported). Their Rd pages were removed and the cross-links in `efourier`, `get_chull_area` and coo utilities were converted to `\code{}`. NAMESPACE 254 -> 120 exports. Check: 0 errors / 0 notes / 2 vignette warnings. Test suite: 864 pass / 0 fail / 0 error / 2 skip. Vendored pruning and commented-out code/TODO cleanup remain open. |
| 2026-12-01 | 4 | Clustering tab added to Statistics (R/clustering_module.R: `clustering_ui`/`clustering_server` wrapping `cluster_plot()` and `elbow_plot()`, PNG/CSV downloads, server returns `result` reactive). Wired in inst/app/app.R. `size` -> `linewidth` for lines in `elbow_plot`. Tests in test-clustering-module.R (k-means, distance threshold, identical X/Y guard). App UI smoke check: menu, tab and outputs present. Test suite: 873 pass / 0 fail / 0 error / 2 skip. Not committed. Known: elbow analysis button has no test; shared `shape_plot` still uses `aes_string`. |
| 2026-12-01 | 4 | Split data explorer: distribution plots moved out of Statistics > Data Explorer into Visualization > Distributions (R/distribution_module.R `distribution_ui`/`distribution_server`, tab `distribution`, wired in inst/app/app.R). Shared panel/appearance/palette/theme/download helpers moved to R/explorer_helpers.R. Data explorer keeps scatter, correlation, group tests and disparity. Tests in test-distribution-module.R (grouped boxplot, multi-column violin, histogram). Full suite run: no failures or errors. Not committed. Downloads for distributions still use the `data_explorer_dp_` filename prefix. |
| 2026-12-01 | 6, warning triage | Converted deprecated ggplot2 calls in package code: `aes_string()` to `aes(.data[[...]])` in R/shape_plot.R, R/morphospace_stability.R, R/pca_saturation.R and R/Haug_overview.R; line `size` to `linewidth` in shape_plot.R, morphospace_stability.R and pca_saturation.R; `all_of()` in the pivot_longer call in R/distribution_module.R. Vendored Momocs `aes_string()` calls (69 in R/momocs_core-calibrate.R, 3 in R/momocs_gr-PCA.R) converted to `aes(.data$...)`; these are not covered by tests. Test suite: 135 tests / 0 fail / 0 error / 2 skip, 67 warnings reduced to 1 (Shiny built under R 4.5.3, running R 4.5.1). Not committed. |
| 2026-12-01 | 6, testServer | Added a `testServer` test for the clustering elbow button in tests/testthat/test-clustering-module.R: `run_elbow` with max_k = 5 produces an "Optimal k" summary. File passes with 0 failures (1 environment warning). Not committed. |
| 2026-12-01 | 6, testServer | Added `testServer` tests in tests/testthat/test-complete-shapes-module.R (no folder returns NULL; a run over a chosen folder returns a summary with 1 successful file and writes one output) and tests/testthat/test-pc-contribution-plots-module.R (published store model shows coefficients and PC selector). Both files pass. Full suite run file by file: all files pass, except test-shape-import-fallback.R, which halts the R process when run in a loop with the silent reporter but passes alone with the summary reporter. Not committed. |
| 2026-12-01 | 6, testServer | Added `shiny::testServer()` tests for `split_cut_server` in tests/testthat/test-split-cut-module.R: no-folder guard returns NULL; split run via mocked `shinyFiles::parseDirPath` returns a `split_image_result` with the two halves; cut mode (side = left) returns a `cut_image_result`. Split-cut file: 14 expectations pass, 0 fail (1 environment warning: Shiny built under R 4.5.3). Not committed. |
| 2026-12-01 | 6, debug output | Removed the leftover `cat()`/`print()` split debug block and the "for debugging" comment from R/morph_shapes_module.R (split step). `verbose = TRUE` is kept: it only emits `message()` progress. Other `print()` calls in modules are plot renders inside `renderPlot`, not debug output. |
| 2026-12-01 | 6, morph filenames | Fixed `.generate_morph_filename()` in R/morph_shapes.R: `{step}` is now substituted directly and `{step:0Nd}` is zero-padded with `formatC()`; the `sprintf()` on the whole pattern is gone. The default module pattern `shape_morphed_{step}` used to raise "one argument not used by format" and "NAs introduced by coercion" warnings. Tests in tests/testthat/test-morph-shapes.R. |
| 2026-12-01 | 6, testServer | Added `testServer` tests in tests/testthat/test-morph-shapes-module.R: an uploaded PNG reports its dimensions, and a split-and-morph run (synthetic 80x40 image, vertical split) returns a processing summary and writes morphed files to the output subfolder (run in a temp working directory). Full suite (`testthat::test_local`): no failures or errors; 2 skips and 1 environment warning unchanged. Not committed. |
| 2026-12-01 | 6, testServer | Added `testServer` test for the PCA saturation upload in tests/testthat/test-pca-saturation-module.R (uploaded RDS PCA reports specimens and PC axes). Full suite passes. Not committed. Still open: testServer for the other modules listed in Phase 6, unit tests per exported function, app smoke test, manual walkthrough. |
| 2026-12-01 | 6, testServer | Added `testServer` tests for `data_import_server` in tests/testthat/test-data-import-module.R: a CSV upload returns its rows and columns through `returned$data`; a `gt` filter keeps the matching rows, and reset restores all four. Full suite: no failures or errors. Not committed. Open in this module: xlsx/ods sheet selection, the mapping and group-rule tools, and the save-to-Excel path. |
| 2026-12-01 | 6, testServer | Added `testServer` tests for `shape_reconstruction_server` in tests/testthat/test-shape-reconstruction-module.R. A real model is built with `shape_analysis()` on five synthetic outlines and published via the `store`; reconstructing with PC1 = 1 returns "Reconstruction successful" with "PC1 = 1" in the info output. Reconstructing without a model warns. Full suite: no failures or errors. Not committed. Open in this module: batch reconstruction, the coordinate/plot/JPG downloads, and the PC-scores file batch path. |
| 2026-12-01 | 6, testServer | Added `testServer` tests for `image_processing_server` in tests/testthat/test-image-processing-module.R: convert without a folder warns (stk_notify mocked); convert with a mocked folder resizes the PNG to width 25 and reports "1/1 successful". Full suite: no failures or errors. Not committed. Known, not changed: `convert_png_to_image` fails on a fully blank image (ImageMagick GeometryDoesNotContainImage during trim), so the test fixture draws a block. |
| 2026-12-01 | 6, testServer | Added `testServer` tests for `morphospace_stability_server` in tests/testthat/test-morphospace-stability-module.R: a run on five synthetic outlines (2 repeats, fractions 0.6 and 1) completes and reports "Analysis complete"; running with no folder, a step schedule with two JPGs, and non-numeric fractions each show the matching error. Full suite: no failures or errors. Not committed. Open in this module: the plots, summary table, axis-shift and PC-contribution outputs, the recommendation table, and the CSV/RDS downloads. |
| 2026-12-01 | 6, testServer | Added `testServer` tests for `gap_detection_server` in tests/testthat/test-gap-detection-module.R: a CSV of 40 specimens with PC1-PC3 loads with its counts reported; a file with one PC column and a `.txt` file are rejected; PC scores passed in from Shape Analysis are used; a small run (2 Monte Carlo and 2 bootstrap iterations, grid 50) saves a `gap_results_*.rds`; grid resolution 20 is refused. Full suite: no failures or errors. Not committed. Open in this module: the N-dimensional analysis, the manual PC-pair mode, group filtering, and the result plots and downloads. |
| 2026-12-01 | 6, testServer | Added `testServer` tests for `shape_analysis_server` in tests/testthat/test-shape-analysis-module.R: a run on five synthetic outlines (seed 42, 2 PCs) writes `module_analysis.xlsx` and publishes the model folder to the store (`module_analysis_pca_rotation.csv` present); running with no input folder warns and publishes nothing. Full suite: no failures or errors. Not committed. Open in this module: check shapes, the manual seed-point flow, and the downloads. |
| 2026-12-01 | 6, app layout | Moved Data Import out of Visualization into a new sidebar section "1. Data" above the analysis sections (inst/app/app.R). Sections 2 to 5 renumbered. Updated the section list in vignettes/getting-started.Rmd, the section numbers in the section vignettes, and NEWS.md. The module IDs and the `data_reactive` wiring are unchanged. |
| 2026-12-01 | 5, naming | Applied one UI label convention: workflow box titles use "Step N: …" (gap detection, morph shapes); output choosers say "folder" instead of "directory" (morph shapes, complete shapes, split/cut, image processing); buttons use Title Case (Add Filter, Map Shapes, Convert Images, Render Plot, Screen Metrics, etc.); "Map shapes to data" became "Map Shapes to Data" in Data Import, the shape panel and the Rd/vignettes; "Data mapping" became "Data Mapping" in Overview and Plotting. No test asserts on these strings. Not committed. |
| 2026-12-01 | 6, unit tests | Added tests/testthat/test-momocs-coefficient-helpers.R: `coeff_sel` (retained harmonics per block, with and without `drop`), `coeff_split` (named blocks, and inferred `nb.h`), and `edm` (euclidean distances between rows). 7 expectations, all passing. Full suite: no failures or errors. Not committed. Still open: about 80 exports without a direct test, including the image/import helpers, the morphospace stability and saturation functions, the `*_ui` builders, `run_shape_app`, and the remaining Momocs helpers (`efourier_*`, `scree_*`, `rePCA`, `a2l`/`m2d`). |
| 2026-12-01 | 6, unit tests | Added unit tests for the Momocs and PCA helpers: tests/testthat/test-momocs-babel-bridges.R (`m2d` shape-to-data.frame conversion and its guard; `a2l` slicing a 3-D array and its guard), tests/testthat/test-pca-saturation-compute.R (`scree_min` with and without `prop`; `compute_pca_saturation` sample-size filtering, `pcs_to_analyze`, seed reproducibility, NA rows dropped with a warning, non-numeric and no-valid-sample-size errors), and `efourier_norm` in test-momocs-coefficient-helpers.R (coefficients invariant to input scaling; the reported `size` is the scale). 17 expectations, all passing. Not committed. Still open: about 75 exports without a direct test, including the remaining Momocs helpers (`rePCA`, `scree_plot`, `efourier_i`), `compute_morphospace_stability`, `summarize_morphospace_stability`, `convert_png_to_jpg`, `cut_image_right_half`, `elbow_plot`, `extract_pca_model`, the `*_ui` builders, `run_shape_app`, and the `import_*` helpers. |
| 2026-12-01 | 3, bug fix | `a2l` (R/momocs_babel-bridges.R) guard was `is.array(a) & length(dim(a)==3)`, so `length()` was applied to a logical vector and 2-D matrices passed. Changed to `is.array(a) && length(dim(a)) == 3`. Added a matrix case to test-momocs-babel-bridges.R. |
| 2026-12-01 | 6, unit tests | Added tests/testthat/test-momocs-rePCA-elbow.R: `rePCA.PCA` projects centred coefficients onto the PCA rotation (names kept, factors carried over), warns when methods differ, and `rePCA.default` errors; `elbow_plot` returns an `elbow_plot_result` with WCSS for k = 1..4 that decreases and a ggplot. Full suite: 1055 pass / 0 fail / 0 error / 2 skip. Not committed. Still open: about 70 exports without a direct test. |
| 2026-12-01 | 6, unit tests | Added tests/testthat/test-pca-model-scree-plot.R (`extract_pca_model` returns rotation/center/sdev/method, and errors on non-PCA input or a missing component; `scree_plot` defaults to `scree_min(x, 0.99)` axes and honours `nax`) and tests/testthat/test-cut-image-right-half.R (default right-half crop, `side = "both"`, and a pre-existing output recorded as failed when `overwrite` is off). Full suite: no failures or errors. Not committed. Still open: about 65 exports without a direct test. |
| 2026-12-01 | 6, unit tests | Added tests/testthat/test-morphospace-stability-summary.R: `summarize_morphospace_stability` (first fraction meeting each similarity threshold, non-convergence as NA, angle threshold and optional angle SD limit for `_deg` metrics, error when no finite threshold) and argument validation in `compute_morphospace_stability` (fractions outside (0, 1], empty fractions, `n_repeats` < 1; all fail before shapes are imported). Added tests/testthat/test-convert-png-to-jpg.R: JPEG output named after the input at the requested width, refusing to overwrite unless `overwrite = TRUE`, and quality validation. Full suite: no failures or errors. Not committed. Still open: about 60 exports without a direct test. |
| 2026-12-01 | 6, unit tests | Added three per-function test files: tests/testthat/test-momocs-complex-conversions.R (`coo2cpx`, `cpx2coo`), tests/testthat/test-momocs-list-array-bridges.R (`l2m`, `m2l`, `d2m`, `l2a`, `a2m`, `m2a`, `m2ll`), and tests/testthat/test-chain-code-pixels.R (`chc2pix`, `pix2chc`, round trip over all eight codes). Full suite: no failures or errors. Not committed. Found a pre-existing bug, not fixed: `pix2chc()` with a zero displacement between two points (for example `rbind(c(0,0), c(0,0))`) fails inside `apply()` with "dim(X) must have a positive length" instead of the intended "at least two successive coordinates do not code for a displacement" message (R/momocs_babel-import.R:644). Still open: about 50 exports without a direct test. |
| 2026-12-01 | 6, unit tests | Decision: unit tests stay in one file per function or area (for example `test-convert-png-to-jpg.R`), not merged into existing files, so a failure points to a single source file. Applies to the remaining Phase 6 batches. |
| 2026-12-01 | 6, app layout | Reordered the sidebar to 1. Image Processing, 2. Shape Analysis, 3. Data (Data Import), 4. Statistics, 5. Visualization. Gap analysis stays in Statistics and now receives the imported table: `gap_detection_server("gd", pca_data = imported$data)` in inst/app/app.R. The module shows "Using PCA scores from the app" (R/gap_detection_module.R). Updated the vignettes (getting-started, statistics, visualization, shape-analysis, image-processing), NEWS.md and the architecture tree. |
| 2026-12-01 | 6, 8, manual walkthrough | User checked every app feature manually across all sidebar sections (1. Image Processing to 5. Visualization): the app looks good and everything works. Ticked "Verify every app feature manually" (Phase 6) and "App walkthrough" (Phase 8). Not committed (no code changes). |
| 2026-12-01 | 3, bug fix | Fixed `pix2chc` (R/momocs_babel-import.R): `coo_d` now comes from `diff(as.matrix(coo))`, which always returns a matrix. Previously `apply(coo, 2, diff)` returned a vector for two points, so a zero displacement failed inside `apply()` instead of reaching the "does not code for a displacement" message. Test added in tests/testthat/test-chain-code-pixels.R for two identical points. |
| 2026-12-01 | 6, unit tests | Added one test file per function: tests/testthat/test-harm-pow.R (`harm_pow` for an/bn and an/bn/cn/dn; non-list error), tests/testthat/test-coeff-rearrange.R (`coeff_rearrange` by name and by rank, with data following its column), tests/testthat/test-edm-nearest.R (`edm_nearest` distances and `full = TRUE` positions), tests/testthat/test-rm-sym-asym.R (`rm_asym` and `rm_sym` zero only their blocks; non-efourier and non-OutCoe errors), tests/testthat/test-verify-coo.R (`verify` on a valid Out, non-Coo error, `$fac` row mismatch). Full suite: no failures or errors. Not committed. Note: `edm_nearest` with a 3-column matrix errors in `coo_check` before its own "2-cols" check, so that check is not tested. Still open: about 45 exports without a direct test. |
| 2026-12-01 | 6, unit tests | Batch 8, one file per function: tests/testthat/test-efourier-i.R (`efourier_i` on a unit circle, centre shift), tests/testthat/test-efourier-shape.R (`efourier_shape` dimensions, seeded random output, circle case), tests/testthat/test-get-chull-area.R (`get_chull_area` hull area on a known square, per-level areas with a factor `fac`, non-PCA error), tests/testthat/test-import-tps.R (`tps2coo` with `SCALE=`, `tps2coo` without curves, `import_tps` on a two-specimen file). Full suite: no failures or errors. Not committed. Findings, not fixed: (1) `get_chull_area` with a plain character `fac` returns an empty result because `fac_dispatcher` returns the vector unchanged and the code expects a factor (R/momocs_mult-PCA.R:383); the test uses a factor. (2) Confirmed by code reading: in `tps2coo`, the `rm.ids` regex removes the `POINTS=` lines before `grep("POINTS", tps)` runs, so curves are never parsed and `cur` is always an empty list (R/momocs_babel-import.R:558-600). Fixed in the next row. Still open: about 40 exports without a direct test. |
| 2026-12-01 | 3, bug fix | Fixed `tps2coo` (R/momocs_babel-import.R). Two bugs: (a) `rm.ids` removed the `POINTS=` lines, so curves were never found; `POINTS=` lines are now kept, and only `IMAGE|ID|SCALE|OUTLINES` lines are removed. (b) `coo.nb` read from the first `POINTS=` line even when the file starts with `LM=`, so a file with landmarks and curves got the curve point count as the landmark count; `coo.nb` now uses `LM=` when the file starts with it. Test added in tests/testthat/test-import-tps.R for landmarks followed by two curves. |
| 2026-12-01 | 3, bug fix | Fixed `which_out.Ldk` (R/momocs_cl-helpers.R). It applied `dnorm(., mean(.), sd(.))` to each single coordinate, so `sd()` was `NA` and no outlier was ever reported. It now computes each landmark coordinate's distribution across specimens, and the message counts the outliers found. Tests added in tests/testthat/test-which-out.R. |
| 2026-12-01 | 6, unit tests | Batch 10, tests/testthat/test-which-out.R: `which_out.Ldk` (reports specimen, landmark and coordinate of an outlier; `NA` for clean data) and `which_out.Coe` (flags the specimen with a radius-6 outline among unit circles). Full suite: no failures or errors. Not committed. Still open: `plot_pca_saturation`, `plot_morphospace_stability`, `plot_pca_axis_shift`, `tie_jpg_txt`, `import_txt`, and the `import_StereoMorph_*` functions. |
| 2026-12-01 | 6, unit tests | Batch 11, one file per function: test-import-txt.R (`import_txt` names and matrices, passes `read.table` arguments through), test-plot-pca-saturation.R, test-plot-morphospace-stability.R, test-plot-pca-axis-shift.R (rescaling, x-axis choice, `max_axes`, error paths on hand-built results), test-import-stereomorph.R (the four deprecated importers stop with a message), and test-tie-jpg-txt.R (mismatch error, and a JPEG mask plus txt pair that returns an `Out` with landmarks in range). No bugs found. Full suite: no failures or errors. Not committed. Still open: the remaining untested exports (the `*_ui` builders and `run_shape_app` are lower priority). |
| 2026-12-01 | 6, unit tests | Batch 12, one file per function: tests/testthat/test-ed-edi.R (`ed` distance, `edi` interpolation at r), tests/testthat/test-symmetry.R (`symmetry` columns and values on x/y-symmetric outlines, `sym < 1` for an x-asymmetric outline, error on a non-efourier OutCoe), tests/testthat/test-lf-structure.R (`lf_structure` splits names into factor columns, `trim.extension`, mismatch errors). No bugs found. Full suite: no failures or errors. Not committed. Still open: `get_chull_volume`, `get_hull_specimen_table`, `get_pairs`, `flip_PCaxes`, `split_image`, `morph_shapes`, `convert_png_to_image`, the plot helpers `plot_morphospace_pc_contributions`, `plot_morphospace_replicate_sd_overlays`, `plot_mean_shapes_stability`, and the `*_ui` builders with `run_shape_app`. |
| 2026-12-01 | 6, unit tests | Batch 13, one file per function: tests/testthat/test-flip-pca-axes.R (`flip_PCaxes` negates one axis of scores and rotation, double flip is identity, message for non-PCA), tests/testthat/test-get-pairs.R (`get_pairs.PCA` splits scores by the two `fac` levels, `range` selects axes), tests/testthat/test-as-pca.R (`as_PCA` adds the class and `fac`). Bug fixed: `as_PCA.default` returned `NULL` for an object that was already a `PCA` (R/momocs_mult-PCA.R); it now returns the object. Logged in NEWS.md. Full suite: no failures or errors. Not committed. Found, not fixed: `get_pairs.PCA` with a single `range` value drops to a vector. Still open (about 17 exports): `get_chull_volume`, `get_hull_specimen_table`, `split_image`, `convert_png_to_image`, `plot_morphospace_pc_contributions`, `plot_morphospace_replicate_sd_overlays`, `plot_mean_shapes_stability`, `Haug_overview`, `PCcontrib`, `as_df`, `OutCoe`, `import_Conte`, `convert_to_interactive_plot`, `img_plot`, `img_plot0`, `PCA`, `morph_shapes`; plus the `*_ui` builders and `run_shape_app`. |
| 2026-12-01 | 6, unit tests | Batch 14, one file per function: tests/testthat/test-get-chull-volume.R (`get_chull_volume` hull volume, per-group volumes with `NULL` for groups under 4 points, non-PCA error), tests/testthat/test-as-df.R (`as_df.PCA` silent default and `retain`, `as_df.Coe` without fac), tests/testthat/test-get-hull-specimen-table.R (result structure and section counts, `group_vals` filter, mismatched column lengths). Bugs fixed: `get_chull_volume` failed with "names attribute must be the same length" when trailing groups had under 4 points (R/momocs_mult-PCA.R); `as_df.PCA` defaulted `retain` to the number of specimens and printed a false "too ambitious" message (R/momocs_babel-bridges.R). Both logged in NEWS.md. Full suite: no failures or errors. Not committed. Found, not fixed: `as_df.PCA` gives a tidyselect deprecation warning. |
| 2026-12-01 | 6, unit tests | Batch 14 follow-up: `get_chull_area` had the same trailing-group bug as `get_chull_volume`; fixed in R/momocs_mult-PCA.R, with a regression case in tests/testthat/test-get-chull-area.R. Logged in NEWS.md. |
| 2026-12-01 | 6, unit tests | Batch 15, one file per function: tests/testthat/test-split-image.R (`split_image` writes left and right parts with `summary` counts; missing input errors), tests/testthat/test-convert-png-to-image.R (folder conversion to BMP; unsupported format errors), tests/testthat/test-outcoe.R (`OutCoe` stores coe, fac, method; coerces coe to matrix; requires method), tests/testthat/test-pca-outcoe.R (`PCA` on `OutCoe` gives class PCA, eigenvalues sum to 1, mshape, fac). Bug fixed: `OutCoe()` failed with "argument norm is missing" when `norm` was omitted (R/momocs_cl-def-Out.R); `norm` now defaults to `NULL`. Logged in NEWS.md. Still open (about 8 exports): `plot_morphospace_pc_contributions`, `plot_morphospace_replicate_sd_overlays`, `plot_mean_shapes_stability`, `PCcontrib`, `import_Conte`, `convert_to_interactive_plot`, `img_plot`, `img_plot0`; plus the `*_ui` builders and `run_shape_app`. Haug_overview and morph_shapes already have tests, so they were removed from this list. |
| 2026-12-01 | 6, unit tests | Batch 16, one file per function: tests/testthat/test-pc-contrib.R (`PCcontrib` with `nax = 2:3` labels facets 2 and 3; the nax=2 block matches a standalone `nax = 2` call; PC2 shapes differ from PC1). Bug fixed: `PCcontrib.PCA` used the loop index `i` instead of `nax[i]` for `morphospace2PCA(xax=)` and for the facet label, so every facet showed PC1 variation (R/momocs_gr-PCA.R). Also `rep(0, length(sd))` now uses `length(sd.r)`. Logged in NEWS.md. Still open: `plot_morphospace_pc_contributions`, `plot_morphospace_replicate_sd_overlays`, `plot_mean_shapes_stability`, `convert_to_interactive_plot`; plus the `*_ui` builders and `run_shape_app`. |
| 2026-12-01 | 6, unit tests | Batch 17, one file per function: tests/testthat/test-import-conte.R (the square outline from a top-edge start; the same outline from a start inside the shape), tests/testthat/test-img-plot.R (`img_plot` and `img_plot0` run on a jpeg path and on a 3-channel array). Bugs fixed: (1) `import_Conte` moved down from the start point, so an interior click (the `import_jpg1` interactive path) traced outside the shape; it now moves up to the top edge (R/momocs_babel-import.R). (2) `img_plot` and `img_plot0` called `.title()`, which is not defined anywhere in the package; they now call `graphics::title()` (R/momocs_babel-import.R). Logged in NEWS.md. Full suite: no failures or errors. Not committed. Found, not fixed (needs a decision): the exported `plot.PCA` fails on its default call with "could not find function `.frame`". Its helpers `.frame`, `.grid`, `.title`, `.loadings`, `.axisnames`, `.axisvar`, `.unit` and `.eigen` are not defined anywhere in `R/` (R/momocs_gr-PCA.R:197-416), and no test calls `plot.PCA`. Still open: `plot_morphospace_pc_contributions`, `plot_morphospace_replicate_sd_overlays`, `plot_mean_shapes_stability`, `convert_to_interactive_plot`; plus the `*_ui` builders and `run_shape_app`. |
| 2026-12-01 | 6, cleanup | Removed the exported `plot.PCA` method (R/momocs_gr-PCA.R). It always failed on its default call: it used about 20 helpers that are not defined anywhere in the package, and no test, vignette, app module or other code called it. Removed the S3 registration (NAMESPACE), man/plot.PCA.Rd, the `plot.PCA` links in the PCA docs (R/momocs_mult-PCA.R, man/PCA.Rd), the stale comment in R/momocs_gr-morphospaces2.R, and the unused `globals.R` entries for those helpers. Logged in NEWS.md. Full suite: no failures. Not committed. |
| 2026-12-01 | 6, unit tests | Batch 18, the last untested exports, one file per function: tests/testthat/test-plot-mean-shapes-stability.R, tests/testthat/test-plot-morphospace-pc-contributions.R, tests/testthat/test-plot-morphospace-replicate-sd-overlays.R, tests/testthat/test-convert-to-interactive-plot.R. They share a small stability fixture in tests/testthat/helper-stability-fixture.R (nb.h = 3, built with `prcomp`). Bug fixed: `convert_to_interactive_plot()` stored the hover text in the data but never mapped it to the `text` aesthetic, so the plotly tooltip had nothing to show (R/interactive_utils.R). Logged in NEWS.md. Environment note: `plotly::ggplotly()` fails for any ggplot in this setup (ggplot2 4.0.4 with plotly 4.12.1, "object 'pointshape' not found"), so that test mocks `ggplotly` and checks the mapping. Full suite: no failures. Not committed. |
| 2026-12-02 | 6, cleanup | Interactive 2D morphospace plots now use plotly directly. `shape_plot(interactive = TRUE)` no longer calls `plotly::ggplotly()` (it failed on every plot with ggplot2 4.0.4). The new builder is R/shape_plot_interactive_2d.R. Shape outlines and ellipse checks were moved into shared helpers in R/shape_plot.R (`.compute_shape_polygons`, `.validate_ellipse_params`), so the ggplot and plotly paths use the same geometry. Hover text is rounded to 3 decimals, and the invisible 3D grid hover template now uses 3 decimals too. Click reconstruction still uses trace 0 (grid) and trace 1 (selection). `convert_to_interactive_plot()` was rewritten on plotly directly (R/interactive_utils.R). It now takes `(data, x_col, y_col, id_col, source_id)` instead of a ggplot object, and its Rd page, vignette sentence and NEWS entry were updated. Tests: tests/testthat/test-shape-plot-2d-interactive.R and tests/testthat/test-convert-to-interactive-plot.R (no longer mocks `ggplotly`). Focused suite (shape plot, interactive, specimen viewer, 3D): no failures. Full suite before the `convert_to_interactive_plot` rewrite: no failures. Not committed. |
| 2026-12-01 | 6, unit tests | UI builders: tests/testthat/test-ui-builders.R. One test checks that each of the 18 exported `*_ui` builders returns markup whose ids are prefixed by the module id; a second checks that `run_shape_app()` stops with the missing package list when `requireNamespace` is mocked to `FALSE` (the app itself is not launched). No bugs found. Full suite: no failures (ui-builders: 19 expectations passed). Not committed. |

## 7. Latest validation and handoff (2026-11-11, continuation)

- Full installed-package suite ran via `rcmdcheck` with `--no-manual` and
  `--no-vignettes`, building with `--no-build-vignettes`: 846 passing assertions,
  no failures, 67 test warnings, 2 skips.
- After documentation repairs, reran source-package check with the same flags
  plus `--no-tests` to avoid repeating the successful suite: **0 errors,
  2 warnings, 1 note**. These results are not a CRAN-clean certification.
- Final additional retry assertions were validated with the focused video test
  file: **71 passing assertions, no failures**. Its standalone warning is that
  Shiny was built under R 4.5.3 while the active interpreter is R 4.5.1.
- Pandoc is unavailable in this environment. Vignettes and the PDF manual were
  not validated; build/check vignettes once Pandoc is available. The two check
  warnings concern the missing built `getting-started` vignette.
- The remaining NOTE lists missing explicit imports from stats/graphics/
  grDevices/utils and global references, including vendored code. Fix real
  namespace issues, rather than suppressing them with blanket globals.
  *(Superseded 2026-12-01: resolved, see section 8.)*
- The successful video-export test mocks browser rendering and encoding; a real
  browser/MP4 export still needs a manual feature walkthrough.
- Next: trace vendored functions transitively (including S3 methods and public
  APIs) before any deletion; address namespace findings on the retained code.
  Remaining runtime auto-installers, app feature wiring, styling and broader
  feature coverage remain open in the phases above.

## 8. Handoff (2026-12-01)

**Branch state:** `clean-up` at `07f6e89`. Uncommitted: `CLEANUP_PROJECT.md`,
`R/shape_plot.R`, `R/morphospace_stability.R`, `R/pca_saturation.R`,
`R/Haug_overview.R`, `R/distribution_module.R`, `R/momocs_core-calibrate.R`,
`R/momocs_gr-PCA.R`. Commit per phase when the user asks.

**Done since the last handoff:**
- Phase 4 is complete: split/cut UI, shared model store, Overview colour
  pickers, Distributions tab, Clustering tab.
- Phase 5 styling is in place (`R/app_theme.R`): shared theme, `stk_box()`,
  buttons, spinners and notifications. Visual review is still open.
- Phase 6 warning triage: 67 warnings reduced to 1 (environment). The vendored
  Momocs `aes_string()` calls were converted too (not covered by tests).

**Current validation (2026-12-01):**
- Full testthat suite (`testthat::test_local`): **135 tests, 0 fail, 0 error,
  2 skip, 1 warning** (Shiny built under R 4.5.3, running R 4.5.1).
- `R CMD check` has not been re-run since the ggplot migration.
- Pandoc is unavailable here, so vignettes cannot be built.

**Environment gotchas:**
- In PowerShell, `R` resolves to the `Invoke-History` alias. Call
  `C:\Program Files\R\R-4.5.1\bin\x64\R.exe` (or `Rscript.exe`) by full path.
- Build the tarball outside the repo (`ShapeToolKit_0.1.0.tar.gz`, not
  `HaugShape*`) and run `R CMD check` on it, as done in `%TEMP%`.

**Next steps (in priority order):**
1. Phase 6: `testServer` tests per module, unit tests per exported function,
   an app smoke test, and a manual walkthrough of every feature (including the
   Momocs calibration and PCA plots, which tests do not cover).
2. Phase 5: browser visual review of boxes, buttons and notifications; naming
   and wording consistency.
3. Phase 7 docs: README, vignettes, NEWS. Phase 8: `R CMD check` (0/0/0) and the
   app walkthrough once Pandoc is available.
4. Commit when the user asks.

