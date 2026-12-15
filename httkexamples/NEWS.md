# httk 0.0.3 (2026-12-11)
Confirmed and completed compatibility of all vignettes with httk v3.0.1's refactored `chem.physical_and_invitro.data` (now a list of five normalized tables -- `chemicals`, `synonyms`, `chemprop`, `refs`, `invitrotk` -- rather than a single wide data frame). All thirteen vignettes (Va through Vm) now render successfully end-to-end against httk v3.0.1. Since older versions of httk defaulted to model "3compartmentss" and new default is "sumclearances", the model argment is now explitly used more often.

## Per-vignette changes

* **Vb_Ring2017**: restored full functionality of original 2017 vignette, with much greater detail into the workings of [httk-pop](https://doi.org/10.1016/j.envint.2017.06.004)
* **Vc_Pearce2017**: added `OUTPUT.FOLDER` (set via `tempdir()`) so all files written by the vignette go to a session temp directory rather than the user's working directory.
* **Vi_Kapraun2022**: replaced four direct `chem.physical_and_invitro.data` subset/column-access sites with `get_cheminfo()` calls; fixed `httk::`-namespaced vignette data objects (`aylward2014`, `pregnonpregaucs`, `fetalpcs`, `pksim.pcs`, `wang2018`) to use `httkexamples::`; wrapped `parameterize_steadystate()`/`parameterize_fetal_pbtk()` calls in `try()`; resolved `httkexamples::wang2018` chemical-name-to-CAS lookups via `get_chem_id(chem.name=...)`; set several raw-data-reconstruction chunks to `eval=FALSE` (superseded by distributed data objects); added `OUTPUT.FOLDER`; fixed a stray/missing parenthesis bug in the `MFratio_allhttk_preds_nofup` chunk.
* **Vj_Truong2025**: changed `httk::thyroid.ac50s`/`httk::truong25.seem3` to `httkexamples::`; replaced a `View()` call (which errors in non-interactive rendering) with a plain data frame print; added explicit `model="3compartmentss"` to a `calc_half_life()` call that had silently picked up httk's new `"sumclearances"` default; wrapped `calc_half_life()` and `solve_full_pregnancy()` calls in `try()`; removed unused `library(openxlsx)`, `library(ggpubr)`, and `library(scales)` calls.
* **Vl_Meade2026**: wrapped a `get_physchem_param(param="logWSol", ...)` lookup in `try()` with NA-fallback, since `logWSol` is not in `get_physchem_param()`'s NA-acceptable parameter list and now errors (rather than returning `NA`) for chemicals missing that value; added expected-runtime notes above the two slowest chunks (`2_equivalant_dose`, a ~6,500-chemical x 2-method dermal PBTK loop, and `PCA_data`, a per-unique-chemical physchem/dermal-parameterization loop), both of which can take on the order of an hour or more.

## Other changes

* Title-mismatch warnings (`\VignetteIndexEntry{}` vs. YAML `title:`) suppressed via `options(rmarkdown.html_vignette.check_title = FALSE)` in the vignettes that previously lacked it.
* `DESCRIPTION`'s `Suggests` field updated to list all packages actually used by vignette code (added `viridisLite`, `reshape2`, `cowplot`, `data.table`, `forcats`, `magrittr`, `parallel`, `RColorBrewer`, `readxl`).

# httk 0.0.2 (2026-11-18)
Minor update to correct NOTEs and ERRORs identified by CRAN.

## Enhancements
*Vignette Vm_SchererSubmitted is now Vm_Scherer2026 based on publication of [Scherer et al.](https://doi.org/10.1021/acs.est.5c10195) "Characterizing Accuracy of Model Predictions for Chemical Concentration in High Throughput Screening Assays"
*Vignette Vl_MeadeSubmitted is now Vl_Meade2026 based on publication of [Meade et al.](https://doi.org/10.1038/s41370-026-00881-8) "Incorporating a dermal absorption route into high throughput toxicokinetic modeling"
*Vignette Vk_WambaughSubmitted is now Vk_Wambaugh2026 based on publication of [Wambaugh et al.](https://doi.org/10.1016/j.comtox.2026.100408) "Applying high throughput toxicokinetics (HTTK) to per- and polyfluoro alkyl substances (PFAS)"

## Bug fixes
*Packages are now only listed once in Suggests section of DESCRIPTION
*Line break in Meade vignette title removed

# httk 0.0.1 (2025-10-06)
Initial public (CRAN) release (October 6, 2025)
This package is intended to reduce the check time and size of the primary package for HTTK. 
It can be accessed from within [httk](https://CRAN.R-project.org/package=httk) using the command `httk::httk.vignettes()`
