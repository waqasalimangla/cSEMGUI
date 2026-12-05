# csemapp 0.3.1

* Bootstrapping, one-tailed tests (reviewer request): the test is directional. The new *Hypothesised direction* (positive / negative) setting determines the sign of the t ratio used for the p value, so an effect opposite to the hypothesised direction (p > 0.5) can never be flagged as significant. The T column now keeps its sign for one-tailed tests, and only the one-sided confidence bound in the hypothesised direction is reported (previously both limits of a two-sided 1 - 2*alpha interval were shown).
* Bootstrapping, reference distribution (reviewer request): the choice of a Student t distribution with n - 1 df for t = O / STDEV is now justified in the report note and the user guide (the bootstrap STDEV is an estimated standard error; as in SmartPLS; converges to the normal as n grows; an approximation). A new setting *Reference distribution for p values* allows the standard normal as a sensitivity check; the default is unchanged, so two-tailed results are identical to 0.3.0.
* CVPAT: with the one-tailed test the T statistic is shown with its sign (H1: PLS loss < benchmark loss, i.e. T < 0); p values and conclusions are unchanged.
* New tests for the directional one-tailed procedure and the reference distribution.

# csemapp 0.3.0

* Documentation aligned with the article: the PLSpredict & CVPAT dialog text no longer says that moderators and quadratic effects are excluded, and README now states that only PLS/PLSc model estimation is done by cSEM, while resampling, reliability, HTMT, f2, IPMA, CTA-PLS, PLSpredict and CVPAT are implemented in csemapp.
* Software versions used for the accompanying article: R 4.6.2, cSEM 0.7.1, Shiny 1.15.0 (SmartPLS 4.1.2.1 for the external comparison).
* New app version: **PLSpredict** and **CVPAT** (k-fold cross-validated prediction and
  predictive ability test) added to the Calculate menu, with their own result tabs and
  Excel downloads. They also run for models with moderators and quadratic effects (the app
  performs the structural prediction itself); for linear models the PLSpredict tab also
  shows the output of `cSEM::predict()` against a selectable benchmark.
* Moderators: the main effect M -> Y is now added whenever it is missing, also when M already predicts, or is predicted by, other constructs (previously it was only added if M appeared nowhere else in the model). It is skipped only if the reverse path Y -> M exists.
* No data set is distributed with the package: the built-in demo data option and the bundled data file were removed, and data are loaded only by CSV upload. The data set used in the accompanying article is available from the author on request.
* Documentation: help pages for every exported function, a user guide
  (`csem_gui_guide()`), a vignette and tests.
* The app script is shipped unchanged in `inst/app/app.R` and launched by `run_csem_gui()`.
* New `csem_gui_app()` returns the app as a Shiny app object for server deployment.
* Package metadata completed: author, copyright holder and repository URLs (MIT licence); `remotes::install_github()` installation route and `inst/CITATION` added.

# csemapp 0.2.0

* The cSEM GUI script is shipped unchanged in `inst/app/app.R` and launched by `run_csem_gui()`.
