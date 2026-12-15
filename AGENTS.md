# AGENTS.md — httk-dev project memory

## Project layout

- `httk/` — the httk R package source (v3.0.1). Scripts/vignettes load the
  **working copy**, not the CRAN release, via
  `devtools::load_all("~/httk-dev/httk")`.
  - `httk/R/` — package functions (e.g. `get_cheminfo.R`, `get_fup.R`,
    `get_clint.R`, `parameterize_model` dispatchers).
  - `httk/tests/testthat/` — testthat test suite (`test_cheminfo*.R`, etc.).
  - `httk/data/`, `httk/data-raw/` — package data, including
    `chem.physical_and_invitro.data` (the core chemical database: a **list**
    of five tables — `chemicals`, `synonyms`, `chemprop`, `refs`, and
    `invitrotk` — joined by internal `chem_id`/`chem_id_fk`, replacing the
    pre-v3.0.0 single wide data.frame). Prefer the accessor functions
    (`get_chem_id()`, `get_cheminfo()`, `get_physchem_param()`,
    `get_invitroPK_param()`) over touching the five tables directly; when you
    must join them yourself, use dplyr (see "httkexamples vignette
    refactor" below for the join patterns and common pitfalls).
  - `httk/NEWS.md` — user-facing changelog.
- `httkexamples/` — companion package of vignettes demonstrating httk usage
  (loaded via `devtools::load_all("~/httk-dev/httkexamples")`). Vignettes
  were originally written for httk v2.7.4 against the old wide
  `chem.physical_and_invitro.data` table and are being updated one at a time
  for v3.0.1 compatibility (see "httkexamples vignette refactor" below).
  - `httkexamples/vignettes/V*.Rmd` — one vignette per paper, named
    `V<letter>_<FirstAuthorYear>.Rmd` (e.g. `Vg_Wambaugh2019.Rmd`).
  - `httkexamples/data/` — data objects the vignettes load via
    `httkexamples::<object>` (migrated from `httk/data` during the v3
    refactor so vignette-specific data no longer lives in the httk package).
  - `httkexamples/NEWS.md` — changelog for httkexamples specifically.
- `scripts/` — analysis/production scripts that build HTTK database/dashboard
  outputs using the package. Key scripts:
  - `httk-for-database.R` — builds the full HTTK prediction database
    (`HTTK-database-CssunitsuM.txt[.gz]`). Loads QSPR predictions (Dawson
    2021, Sipes 2017, Pradeep 2020, Honda 2025) and ROCKS+ inventory data via
    `add_chemtable()` before building predictions — this substantially
    grows chemical coverage versus what `get_cheminfo()` would show against
    the package's built-in data alone. Takes ~10+ minutes to run end-to-end
    for test-subset runs; much longer for the full default chemical list.
  - `httk-for-dashboard.R` — builds CCD dashboard outputs
    (`Dashboard-HTTK-CssunitsmgpL.txt`).
  - `make_ivive_table.R` — defines `make.ivive.table()`, the per-chemical
    worker function called by `httk-for-database.R` (and
    `httk-for-dashboard.R`) to build one chemical's rows of predictions
    across all models/parameters/routes.
  - `load_rocks_inventory.R` — loads ROCKS+ inventory data; requires the
    `PIPELINES_CONN_STR` env var to connect to Postgres (otherwise only
    warns and skips).
  - `httk-chemical-counts.R` — small helper for chemical-count summaries.
- `load_rocks_inventory.R` is sourced from within `httk-for-database.R`.

## Known gotchas / conventions

- **Model names must be lowercased before indexing `model.list`.**
  `model.list` (defined in the package) is keyed by lowercase model names
  (e.g. `"pbtk"`, not `"PBTK"`). Passing a mixed-case model name into
  `model.list[[model]]` directly (instead of `model.list[[tolower(model)]]`)
  silently returns `NULL` and causes filtering steps to silently no-op. This
  bug was found and fixed in `get_cheminfo()`'s class-exclude,
  physchem-exclude, exclude-fup-zero, and required-parameter filtering
  steps. `scripts/httk-for-database.R`'s `MODELS.LIST` is defined in mixed
  case (`c("3compartmentss", "PBTK", "sumclearancesplus",
  "pfas1compartment", "dermal_1subcomp")`), so this bug class is easy to
  reintroduce — always lowercase `model` before indexing `model.list`.
- **`get_cheminfo()` caches results** in a `good.chem.cache` environment
  kept in `globalenv()` (not `parent.frame()`), so that
  `add_chemtable()`, `reset_httk()`, `get_2023pfasinfo()`, `check_model()`,
  and `.onAttach()` all invalidate the same cache. The cache key includes
  species, model, `default.to.human`, `median.only`, `physchem.exclude`,
  `class.exclude`, and `fup.ci.cutoff` (all lowercased where applicable) —
  if you add a new filtering argument to `get_cheminfo()`, add it to the
  cache key too, or stale results will leak across calls with different
  argument values.
- **`default.to.human` default is `FALSE`** (per explicit user decision).
  When `TRUE`, `get_cheminfo()` backfills missing species-specific
  Clint/Funbound.plasma/etc. values with human data on a per-chemical,
  per-parameter basis, which can substantially increase the chemical count
  for non-human species.
- Argument names use dots (`default.to.human`, `median.only`,
  `physchem.exclude`); function names use snake_case
  (`get_cheminfo`, `parameterize_model`).
- R CMD CHECK appeasement pattern: data-masked column names used
  unquoted inside a data.table/dplyr pipeline are assigned to `NULL` at
  the top of the function body (see top of `get_cheminfo()`).
- Scripts begin with a `#R CMD BATCH --vanilla <script>.R` comment showing
  how to invoke them, and typically start with `rm(list = ls())`.
- Monte Carlo reproducibility: `RANDOM.SEED <- 123456`, `NUM.SAMPLES <- 1e4`
  are set once per chemical/per Monte Carlo call via `set.seed(RANDOM.SEED)`
  inside `make.ivive.table()` — every chemical draws from the same random
  stream (by design, for reproducibility), so samples are correlated across
  chemicals rather than independent.
- `scripts/raw-output.RData` holds the full, unfiltered `output.list` (one
  data frame per chemical) produced by `httk-for-database.R` before
  `try-error` results are dropped and the list is combined into
  `output.table`. Useful for debugging per-chemical issues without
  rerunning the whole pipeline.

## httkexamples vignette refactor (v2.7.4 → v3.0.1)

When updating a `httkexamples/vignettes/V*.Rmd` for v3.0.1 compatibility:

- Search the vignette for `chem.physical_and_invitro.data`, `get_cheminfo`,
  `get_chem_id`, `get_physchem_param`, `get_invitroPK_param` first — most
  vignettes only need changes where they touch
  `chem.physical_and_invitro.data` directly (e.g. `subset(...)`,
  `df$DTXSID==x` lookups, or reading `Human.Clint`/`Human.Funbound.plasma`/
  `Compound`/`MW`/`logP` columns as if it were still one wide data.frame).
  Several vignettes (e.g. `Va_Pearce2017`, `Ve_Frank2019`,
  `Vf_Honda2019`, `Vh_Linakis2020`) needed **no data-access changes at all**
  because they only called `get_cheminfo()`/model-fitting functions already
  updated for v3. `Vh_Linakis2020.Rmd`'s only touchpoint was
  `get_cheminfo(model="gas_pbtk", ...)`; its other chemical data
  (`metabolism_data_Linakis2020`, `concentration_data_Linakis2020`) already
  lived in `httkexamples::`, not `chem.physical_and_invitro.data`. Rendered
  successfully end-to-end (70 chunks) with only its HTTK Version note updated.
- Common replacement patterns:
  - `subset(chem.physical_and_invitro.data, DTXSID==x)$MW` →
    `get_physchem_param("MW", dtxsid=x)` (wrap in `try()` per-chemical since
    unlike the old wide table, a missing value now **errors** rather than
    silently returning `NA`).
  - `subset(chem.physical_and_invitro.data, Human.Funbound.plasma==0)$CAS` →
    filter `chem.physical_and_invitro.data$invitrotk` on
    `parameter=="Funbound.plasma", species=="Human"` and numeric
    `value`, joined to `chemicals` for `CASRN`.
  - `subset(chem.physical_and_invitro.data, regexpr("Wetmore",
    Human.Clint.Reference)!=-1)` (identifying chemicals by *source
    reference* of a parameter) → join `invitrotk` (filtered to the
    parameter/species of interest) to `refs` (filter `reference` by
    regex) to get `chem_id_fk`s, then to `chemicals` for CAS/DTXSID.
  - `chem.physical_and_invitro.data$DTXSID==x` single-value lookup for
    `Compound` name → build a `chemicals`+`synonyms` join once (vectorized),
    not per-row; `get_cheminfo(info=c("CAS","Compound"))` also works for a
    cheap CAS→Compound lookup.
  - `add_chemtable()` still accepts/returns the same five-table list
    structure (its `current.table` argument name was kept for API
    compatibility) — vignettes that back up/restore
    `chem.physical_and_invitro.data` around an `add_chemtable()` call (to
    temporarily load custom data, e.g. `Vg_Wambaugh2019.Rmd`'s Figure 5)
    don't need changes to that pattern itself.
  - `httkexamples:::Wetmore.data` does not exist — `Wetmore.data` is an
    **internal/unexported object in `httk`**, not httkexamples. Use
    `httk:::Wetmore.data` (confirmed `httk::Wetmore.data` errors since it
    isn't in `httk`'s `NAMESPACE`; it's used internally by
    `get_lit_cheminfo()`, `get_lit_css()`, `get_lit_oral_equiv()`).
- `calc_elimination_rate()`'s default `model` argument changed from
  `"3compartmentss"` (pre-refactor) to `"sumclearances"` at some point during
  development. Vignettes/functions that call `calc_elimination_rate()` with
  `parameters=` built by `parameterize_steadystate()`/`parameterize_schmitt()`
  (which only supply the `"3compartmentss"`/`"schmitt"` parameter set) must
  now pass `model="3compartmentss"` explicitly, or the call fails with
  "Missing parameters: Kblood2air, logHenry, Qalvc..." — this is unrelated to
  the five-table data refactor, just an API default drift the refactor
  happened to surface.
- Render the whole vignette after edits (not just the edited chunks) with
  pandoc on `PATH` (pandoc isn't on `PATH` for plain `Rscript` in this
  environment; prepend e.g.
  `/opt/quarto/1.11.9/bin/tools/x86_64` or
  `/usr/lib/rstudio-server/bin/quarto/bin/tools/x86_64`):
  ```
  export PATH="/opt/quarto/1.11.9/bin/tools/x86_64:$PATH"
  Rscript -e 'devtools::load_all("httk", quiet=TRUE);
    devtools::load_all("httkexamples", quiet=TRUE);
    rmarkdown::render("httkexamples/vignettes/V*.Rmd",
      output_dir="<scratch dir>", output_file="V*.html")'
  ```
  Downstream chunks can fail for reasons unrelated to the five-table
  refactor (e.g. stricter `get_cheminfo()` filtering now excluding a
  chemical a later chunk assumed was present, or a single chemical's edge-
  case data causing `quantile()`/model-fitting to choke on a stray `NA`) —
  wrap individual per-chemical computations in `try()`/`tryCatch()` with
  `NA` fallback and use `na.rm=TRUE` in downstream aggregations rather than
  letting one bad chemical halt the whole render, matching the vignettes'
  existing style of skipping unusable chemicals.
- Two real bugs in `httk/R/get_physchem_param.R`'s **vectorized** (length>1
  identifier) code path were found and fixed while doing this refactor work
  (see `httk/tests/testthat/test_get_physchem_param_vectorized_bugs.R` for
  regression tests): (1) the result vector for single-parameter requests was
  hardcoded `NA_real_`, silently coercing non-numeric parameters
  (`pKa_Donor`, `pKa_Accept`, `Chemical.Class`) to `NA` whenever more than one
  chemical was requested at once; (2) it always passed non-NULL
  (NA-padded) identifier vectors into `get_chem_id()`, tripping
  `get_chem_id()`'s scalar-only "all three identifiers simultaneously
  supplied" fast path and silently returning all-`NA` results for every
  chemical. When writing regression tests for physchem values (MW, logP,
  pKa, etc.), check type/length/non-missingness rather than pinning exact
  values — these shift across httk versions as the underlying QSAR/data
  sources are updated.
- **Physico-chemical property values are not stable across httk versions.**
  Properties served by `get_physchem_param()` (MW, logP, logHenry, logWSol,
  MP, logPwa, logMA, etc.) are frequently backed by QSAR predictions (e.g.
  OPERA, or the in silico methods loaded via `load_sipes2017()`,
  `load_pradeep2020()`, `load_dawson2021()`, `load_honda2023()`), not fixed
  measured constants. When the underlying QSAR models or curated data
  sources are updated in a new httk release, previously-returned values for
  the same chemical/parameter can change (sometimes a chemical's
  availability for a given `model` in `get_cheminfo()` changes too, as seen
  with Betamipron/DTXSID0045626 gaining/losing sufficient parameters for
  `3compartmentss`/`sumclearances` across versions). Do not treat a changed
  physchem value, or a chemical moving in/out of a model's supported set, as
  a correctness bug by default -- check whether it's an expected consequence
  of an updated QSAR/data version first. This is the same reason exact-value
  regression tests for physchem properties are discouraged (see above).

## get_physchem_param() / get_invitroPK_param() missing-value behavior

- `get_physchem_param()` restores the v2.7.4 behavior for missing values: a
  chemical missing a requested parameter returns `NA` (with a `warning()`,
  suppressible via `suppress.messages`) **only** if that parameter is in the
  internal `ACCEPTABLE.NA.PARAMS` vector (`logMA`, `pKa_Donor`, `pKa_Accept`,
  `Chemical.Class`); for any other parameter (e.g. `MW`, `logP`, `logHenry`,
  `logWSol`, `MP`, `logPwa`) a missing value `stop()`s instead. This applies
  in both the scalar and vectorized code paths.
  - The NA-acceptable list exists because a missing database value is
    sometimes an *expected*, handled case rather than a data gap: for
    example when `logMA` (log10 membrane affinity) is `NA`, `calc_ma()` is
    used elsewhere in the model parameterization functions to predict it
    from other physico-chemical properties.
  - `get_invitroPK_param()` has the equivalent `suppress.messages` argument
    but (unlike `get_physchem_param()`) always `stop()`s on a missing
    chemical/species/parameter combination — there is no NA-acceptable list
    for it, since species-specific in vitro PK values don't have an
    equivalent downstream fallback prediction.
  - Regression tests for this live in
    `httk/tests/testthat/test_get_physchem_param_na_vs_error.R` (or similar;
    check this file before assuming it doesn't exist) — they lock in that a
    parameter in `ACCEPTABLE.NA.PARAMS` (e.g. `logMA` for Abamectin,
    CAS 71751-41-2) returns `NA` with a warning, while a parameter not in
    that list (e.g. `MP`) errors for a chemical missing that value.

## Vb_Ring2017 expansion (adding content from old/vignettes/Ring_2017_*)

`httkexamples/vignettes/Vb_Ring2017.Rmd` was expanded from a
population-generation-only vignette into a fuller reproduction of the Ring
et al. (2017) paper's key analyses, by porting content from 7 old,
never-distributed companion vignettes at
`old/vignettes/Ring_2017_vignette*.Rmd` (01: subpopulations [already fully
absorbed into Vb], 02: per-subpopulation Css evaluation, 03: paper Figure 1
[pairwise physiological-parameter correlations], 04: paper Figure 2
[predicted vs. literature median Css], 05a/05b: Howgate/Johnson *in vivo*
variability comparison [paper Figure 3], 06: AER heatmaps). The manuscript
text at `old/vignettes/RIng2017Manuscript.txt` was used to understand the
methods/equations behind each figure.

- **Old companion vignettes reference raw data files that don't exist
  anywhere in the repo** (`data/httkpop_*.Rdata`, `Obach2008`, `Wetmore2012`,
  `howgate`, `johnson`, raw ToxCast AC50/NHANES exposure tables), but
  **equivalent data objects already ship in httkexamples**:
  `httkexamples::Obach2008`, `httkexamples::Wetmore2012`,
  `httkexamples::howgate`, `httkexamples::johnson`,
  `httkexamples::pc.data`, `httkexamples::onlyp` (all in
  `httkexamples/data/vignettes.RData`), plus
  `httkexamples::wambaugh2019.tox21` (a pre-summarized per-chemical ToxCast
  AC50-percentile table, substituting for the old vignette's hand-built
  `ac50pct`) and `httkexamples::wambaugh2019.seem3`/`.nhanes` (in
  `httkexamples/data/wambaugh2019.RData`). Before assuming literature/study
  comparison data referenced by an old or draft vignette is missing, check
  `httkexamples/data/*.RData` contents (`e <- new.env(); load(file,
  envir=e); ls(e)`) — it is often already bundled under a different file
  name than the vignette expects.
- **`calc_mc_css(..., httkpop.dt=<population>, samples=nrow(population),
  return.samples=TRUE)` is the modern one-call replacement** for the entire
  old per-chemical Monte Carlo chain (`draw_fup_clint()`, `convert_httk()`,
  `get_httk_params()`, `parameterize_schmitt()`,
  `predict_partitioning_schmitt()`, `calc_analytic_css()` with manual
  Funbound.plasma→Funbound.blood conversion) — none of those old functions
  are exported by current httk. Passing a pre-generated `httkpop_generate()`
  population table via `httkpop.dt` makes `calc_mc_css()` do the
  biological-to-model-parameter conversion and Monte Carlo sampling
  internally; `return.samples=TRUE` returns the raw per-individual Css
  vector (for custom quantiles/bodyweight-adjustment/variability stats)
  instead of just the pre-specified `which.quantile` summary.
- **`get_cheminfo(info=c(...))`'s multi-column requests return `MW` (and
  other numeric columns) as `character`**, not numeric — must
  `as.numeric()` before arithmetic (e.g. unit-converting literature Css by
  molecular weight), or you get a silent/obscure "non-numeric argument to
  binary operator" error. This is the same `get_physchem_param()`
  character-coercion gotcha noted elsewhere in this file, but via
  `get_cheminfo()` instead.
- **Restrict expensive per-chemical Monte Carlo loops in vignettes to only
  the chemicals that matter for the plot/analysis**, rather than looping
  the full `get_cheminfo()` chemical list (~1,000+ chemicals): e.g. for the
  predicted-vs-literature Css comparison, computing
  `intersect(chemlist, litCss.dt$CAS)` first and looping only over that
  (~300 chemicals) cut vignette build time dramatically with no loss of
  content (chemicals outside that intersection never appear in the
  plot/regression anyway).
- **Debugging workflow for iterating on new vignette chunks without a full
  `rmarkdown::render()` each time**: extract chunk code with a small
  Python regex over the `.Rmd` (``` ```{r ...}\n(.*?)``` ```), then
  `devtools::load_all()` + `library()` the same packages the vignette uses
  and paste/run chunks interactively. Watch for two render-only traps this
  surfaced: (1) reducing `nsamp` for a faster debug run without also
  scaling hardcoded `gendernum` lists (e.g. `list(Male=0, Female=1000)`)
  breaks `httkpop_generate()` with "elements of gendernum must sum to
  nsamp" inside parallel workers, whose errors are only visible in the
  `outfile=` log, not the main render log; (2) `parallel::clusterMap()`
  workers each get their own `tempdir()`, but since `output.dir <-
  file.path(tempdir(), "data")` is computed once in the *main* session
  before `makeCluster()` and passed into workers via `MoreArgs`, this is
  fine in practice — the apparent "file not found" errors chasing this
  were actually caused by the `gendernum`/`nsamp` mismatch above silently
  failing a subset of workers, not a tempdir mismatch.
- Full vignette was verified with **two separate renders**: one with
  `execute.vignette` forced to `TRUE` (full execution, confirms all new
  chunks run correctly end-to-end) and one with the shipped default
  `FALSE` (confirms the fast/CRAN build path — code shown but not run —
  still renders cleanly). Both are worth doing when a vignette's
  `execute.vignette` default is `FALSE`, since the two code paths can fail
  independently (e.g. a chunk referencing a variable only defined when
  `execute.vignette` is TRUE will still try to *parse*, but not *run*,
  under FALSE).

## Testing

- Run package tests with:
  `NOT_CRAN=true Rscript -e 'devtools::load_all("httk", quiet=TRUE);
  testthat::test_file("httk/tests/testthat/test_cheminfo.R")'`
  (the `NOT_CRAN=true` env var is required — tests are gated with
  `skip_on_cran()`).
- Chemical-count assertions in `test_cheminfo.R` use `expect_gte`/`expect_gt`
  (lower bounds / relative comparisons) rather than exact `expect_equal`,
  since `chem.physical_and_invitro.data` grows over time as new chemicals
  are added — exact counts would make tests brittle.
