# jaspDescriptives Changelog

> **HOW TO READ AND UPDATE THIS CHANGELOG:**
> 
> This document follows a modified [Keep a Changelog](https://keepachangelog.com/) format adapted for the R/JASP ecosystem. Releases are listed in reverse chronological order (newest first).
> As an example see [jaspModuleTemplate](https://github.com/jasp-stats/jaspModuleTemplate/blob/master/NEWS.md)
> * **Adding New Changes (For Contributors):** All new commits should be logged at the very top of the file under the `# jaspModuleTemplate (development version)` header. Place your bullet point under the appropriate category (`## Added`, `## Fixed`, etc.). 
> * **Issue References:** Please reference the relevant GitHub Issue (if any) at the end of your line (e.g., `([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)`). 
> * **Format Categories:** >   * **Added:** New template features, QML examples, or build tools.
>   * **Changed:** Updates to default configurations, boilerplate code, or dependencies. 
>   * **Fixed:** Bug fixes in the build pipeline, R wrappers, or QML layouts.
>   * **Deprecated / Removed:** Outdated template components or legacy code.


---

# jaspDescriptives (development version)

* Fixed Raincloud Plots stopping with an error when a cloud had one observation, when each level of a discrete covariate had one, or, with the violins split by the covariate, when one covariate level had one; with a custom orientation and a discrete covariate, violins no longer take another cloud's side ([Issue #3123](https://github.com/jasp-stats/jasp-issues/issues/3123), [Issue #4435](https://github.com/jasp-stats/jasp-issues/issues/4435)).
* Fixed moving-average confidence bands in time-series autocorrelation plots to use only preceding positive lags. Showing zero lag no longer changes the bands at other lags.
* Time Series Descriptives autocorrelation plots offer two missing-observation choices: exclude cases listwise (default) or use the longest complete segment. Listwise exclusion adds a note explaining that retained observations are treated as consecutive steps and internal gaps are ignored; the data and other outputs are unchanged.
* Time Series Descriptives uses Time to order whole observations without adding rows for gaps. Unusable or ambiguous Time falls back to spreadsheet row order with a warning; numeric Time filters accept negative values and decimals.
* Added documentation for the boxplot jitter element in the helpfile ([PR 534](https://github.com/jasp-stats/jaspDescriptives/pull/534)).
* Added documentation for interval plots, dotplots, and pie charts in the helpfile ([PR 516](https://github.com/jasp-stats/jaspDescriptives/pull/516)).
* Update the mode footnote to be more informative and specific ([PR 498](https://github.com/jasp-stats/jaspDescriptives/pull/498)).

---

# jaspModuleTemplate 0.2.0
## Added
* Added NEWS.md
* Added workflow to remind users to update their `NEWS.md`.
* Added workflow to auto-bump version when user does not do so.

---

# jaspModuleTemplate 0.1.0

## Added
* Initial examples to showcase JASP module development

## Changed
* Use best practices for checking input ([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)).
* The main results table now defaults to displaying 95% Confidence Intervals for effect sizes.

## Fixed
* Remove deprecated dependencies from qml files ([Issue #14](https://github.com/jasp-stats/jaspModuleTemplate/issues/14)).
