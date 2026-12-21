## Submission

This is a patch update of AIscreenR to version 0.5.2. The package provides functions for conducting and evaluating title and abstract screening in systematic reviews using large language models.

The main changes since version 0.5.1 are:

* Fixed the handling of numeric evaluation labels in `rank_one_diagnostic()`, corrected its bootstrap p-value calculation, and added a warning when the degrees of freedom do not allow a test of model fit. The function now also returns the fitted guess distributions and chance-agreement baseline.
* Updated `tabscreen_ollama()` to support JSON decisions and local JSON-schema structured outputs when tool calls are missing, use native Ollama sampling options, and provide more informative request errors.
* Fixed the handling of malformed responses in `tabscreen_gpt()` when token information is disabled.
* Improved input validation in `report()` and made `screen_errors()` return the original object when there are no errors to rescreen.
* Updated the screening vignette to recommend `gpt-6-luna` with one screening per record (`reps = 1`) and removed the tutorial for the deprecated fine-tuned screening workflow.


## Test environments

* Local: Windows 11 Enterprise, R 4.6.2 (checked on 2026-12-21)
* GitHub Actions: Ubuntu (R devel, release, oldrel-1), macOS and Windows (R release). All five jobs passed on 2026-12-16, before the final metadata and documentation updates.
* win-builder: R devel, release and oldrelease
* mac-builder: R release

## R CMD check results

There was 1 NOTE on win-builder oldrelease:

  Found the following (possibly) invalid URLs:
  URL: https://orcid.org/0000-0001-9071-0724
    From: man/AIscreenR-package.Rd
    Status: 403
    Message: Forbidden
  URL: https://psycnet.apa.org/record/2026-37236-001
    From: inst/doc/Using-GPT-API-Models-For-Screening.html
    Status: 403
    Message: Forbidden

  These are the correct URLs. The HTTP 403 responses reflect access restrictions encountered by the automated checker, rather than missing pages. These links were retained; the separate local URL check passed.

## revdepcheck results

We checked 0 reverse dependencies, comparing R CMD check results across CRAN and dev versions of this package.

 * We saw 0 new problems
 * We failed to check 0 packages
