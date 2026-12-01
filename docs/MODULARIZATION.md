# Modularization of ShinyGO 0.86

**Status: done** on branch `modularize_v860`, to be merged into `v860` (the
branch the live 0.86.0 is deployed from).

## What changed

Every tab with server code is now a Shiny module, and the code that was in
`server.R` (2,535 lines), `global.R` (1,957) and `ui.R` (1,005) is split into
files in `R/`. After: `server.R` 583, `global.R` 154, `ui.R` 66.

| File | Holds |
|---|---|
| `server.R` | What the tabs share: sidebar, gene ID conversion, enrichment results; calls each module |
| `global.R` | Packages and plain settings |
| `ui.R` | Page layout; calls each tab's UI |
| `R/app_data.R` | `load_app_data()`: database location and startup data, kept in `.app` |
| `R/app_sidebar.R` | Sidebar UI |
| `R/mod_01_enrichment.R` ... `R/mod_11_about.R` | One module per tab (`mod_<tab>_ui()` / `mod_<tab>_server()`) |
| `R/mod_download_images.R` | Figure download pop-up, used by several tabs |
| `R/fct_enrichment.R`, `R/fct_id_conversion.R`, `R/fct_plots.R` | Calculations and plotting, no Shiny reactivity |
| `R/utils_species.R` | Species lookups in `.app$orgInfo` |
| `R/utils_kegg_pathview.R` | KEGG diagrams (adapted from pathview), unchanged |

Along the way: dead code removed (including the disabled promoter feature),
repeated code moved into functions, every file given a header describing it,
and these bugs fixed:

- The static genome plot, static network and STRING PPI network never drew in
  their pop-ups (on the live site too). Also fixed: they overflowed the pop-up.
- A background gene list from the wrong species crashed the session.
- Clearing the height in a figure download gave a 30-inch figure.
- The startup observer for the default species crashed the app when that
  species' database file was missing.
- The Groups download was named `GO_Gropus.csv`.

## How it was checked

- **Tests** in `tests/testthat/`: enrichment results and ID conversion
  (`test-enrichment.R`), and a headless run of the app (`test-app.R`) that
  records every tab's results for a yeast gene list. Each step was checked
  against these snapshots. Run from the repo root:

      IDEP_DATABASE=~/data Rscript -e 'testthat::test_dir("tests/testthat")'

  They need the yeast database in `IDEP_DATABASE` (they skip without it) and,
  for `test-app.R`, Chrome.
- **Moved code** was checked to be identical to the original, apart from the
  intended changes (such as reading `input$x` from a reactive passed in).
- **Things the tests can't see** (downloads, pop-ups, plot images) were
  compared with the previous commit in a headless browser, and checked by hand
  in a browser. All checks pass on Shiny 1.13.0 and on 1.11.1, the version on
  the live server.

## Deliberate exceptions

These inputs keep their plain IDs inside modules, because shared code in
`server.R` or another tab reads them: the "Sort by" menu (`SortPathways`), the
"Plot theme" menu (`ggplot2_theme`), and the download pop-up's Genes-column
choice (`genesColumnID`). The conditional panels that check `input.goButton`
and `input.selectGO` are not namespaced for the same reason. Each module's
header explains its exceptions.

## Known issues and follow-ups (separate small PRs)

- **shinyBS pop-ups**: `bsModal()` doesn't work properly with current Shiny.
  The pop-ups that show plots now work through a small workaround in `ui.R`.
  The real fix is replacing `bsModal()` with Shiny's `modalDialog()`
  (GitHub issue).
- **STRING tab**: depends on string-db.org being reachable, so the tests don't
  cover it; checked by hand. The app asks for STRING version 12.0; the current
  version is 12.5. Updating is a decision for the lab, as results may change.
- **Move the "Sort by" and "Plot theme" menus to the sidebar?** Each affects
  several tabs. A layout decision for the lab.
- **`utils_kegg_pathview.R` vs iDEP's copy**: this work didn't change the
  file (it was only moved into `R/`). It differs from iDEP's copy (iDEP:
  `R/utils_kegg_pathview.R`, 2,069 lines vs 1,341) because of earlier,
  separate changes in each app, not fundamental differences: 8 of ShinyGO's
  13 functions have the same code in both. iDEP has 4 extra functions
  (compound-ID conversion and a graph-style KEGG view, about 430 lines), and 5
  shared functions differ by small edits, including ShinyGO's fix for KEGG
  highlighting in non-Entrez species (#91). If the two apps should share one
  copy, decide which one before either changes further.
- **Tests only run locally**: they need the species database, which is not in
  the repo, so there is no CI.

