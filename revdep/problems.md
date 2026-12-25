# capybara (2.1.0)

* GitHub: <https://github.com/pachadotdev/capybara>
* Email: <mailto:m.vargas.sepulveda@gmail.com>
* GitHub mirror: <https://github.com/cran/capybara>

Run `revdepcheck::revdep_details(, "capybara")` for more info

## Newly broken

*   checking tests ...
     ```
       Running ‘tinytest.R’
      ERROR
     Running the tests in ‘tests/tinytest.R’ failed.
     Last 13 lines of output:
       
       test-broom.R..................    0 tests    [0;36m1ms[0m
       
       test-confint.R................    0 tests    [0;36m1ms[0m
       
       test-control.R................    0 tests    
       test-control.R................    0 tests    [0;36m2ms[0m
       
       test-deterministic.R..........    1 tests [0;32mOK[0m [0;36m10ms[0m
       
       test-errors.R.................    0 tests    
       test-errors.R.................    0 tests    [0;36m2ms[0m
       Error: A logarithmic level cannot be multiplied, divided or raised: use its difference, such as dB instead of dBm.
       To scale a level, add a gain in decibels, or convert it first to the quantity that it measures.
       Execution halted
     ```

# dataquieR (2.8.15)

* Email: <mailto:stephan.struckmann@uni-greifswald.de>
* GitHub mirror: <https://github.com/cran/dataquieR>

Run `revdepcheck::revdep_details(, "dataquieR")` for more info

## Newly broken

*   checking S3 generic/method consistency ... WARNING
     ```
     Warning in units::valid_udunits() :
       'units::valid_udunits' is deprecated.
     Use 'valid_units' instead.
     See help("Deprecated")
     Warning in units::valid_udunits_prefixes() :
       'units::valid_udunits_prefixes' is deprecated.
     Use 'valid_prefixes' instead.
     See help("Deprecated")
     See section ‘Generic functions and methods’ in the ‘Writing R
     Extensions’ manual.
     ```

*   checking for missing documentation entries ... WARNING
     ```
     Warning in units::valid_udunits() :
       'units::valid_udunits' is deprecated.
     Use 'valid_units' instead.
     See help("Deprecated")
     Warning in units::valid_udunits_prefixes() :
       'units::valid_udunits_prefixes' is deprecated.
     Use 'valid_prefixes' instead.
     See help("Deprecated")
     All user-level objects in a package should have documentation entries.
     See chapter ‘Writing R documentation files’ in the ‘Writing R
     Extensions’ manual.
     ```

*   checking for code/documentation mismatches ... WARNING
     ```
     Warning in units::valid_udunits() :
       'units::valid_udunits' is deprecated.
     Use 'valid_units' instead.
     See help("Deprecated")
     Warning in units::valid_udunits_prefixes() :
       'units::valid_udunits_prefixes' is deprecated.
     Use 'valid_prefixes' instead.
     See help("Deprecated")
     ```

*   checking dependencies in R code ... NOTE
     ```
     Warning in units::valid_udunits() :
       'units::valid_udunits' is deprecated.
     Use 'valid_units' instead.
     See help("Deprecated")
     Warning in units::valid_udunits_prefixes() :
       'units::valid_udunits_prefixes' is deprecated.
     Use 'valid_prefixes' instead.
     See help("Deprecated")
     ```

*   checking foreign function calls ... NOTE
     ```
     Warning in units::valid_udunits() :
       'units::valid_udunits' is deprecated.
     Use 'valid_units' instead.
     See help("Deprecated")
     Warning in units::valid_udunits_prefixes() :
       'units::valid_udunits_prefixes' is deprecated.
     Use 'valid_prefixes' instead.
     See help("Deprecated")
     See chapter ‘System and foreign language interfaces’ in the ‘Writing R
     Extensions’ manual.
     ```

*   checking R code for possible problems ... NOTE
     ```
     Warning in units::valid_udunits() :
       'units::valid_udunits' is deprecated.
     Use 'valid_units' instead.
     See help("Deprecated")
     Warning in units::valid_udunits_prefixes() :
       'units::valid_udunits_prefixes' is deprecated.
     Use 'valid_prefixes' instead.
     See help("Deprecated")
     ```

*   checking Rd \usage sections ... NOTE
     ```
     Warning in units::valid_udunits() :
       'units::valid_udunits' is deprecated.
     Use 'valid_units' instead.
     See help("Deprecated")
     Warning in units::valid_udunits_prefixes() :
       'units::valid_udunits_prefixes' is deprecated.
     Use 'valid_prefixes' instead.
     See help("Deprecated")
     The \usage entries for S3 methods should use the \method markup and not
     their full name.
     See chapter ‘Writing R documentation files’ in the ‘Writing R
     Extensions’ manual.
     ```

# gasanalyzer (0.4.3)

* Email: <mailto:thalecress+p@gmail.com>
* GitHub mirror: <https://github.com/cran/gasanalyzer>

Run `revdepcheck::revdep_details(, "gasanalyzer")` for more info

## Newly broken

*   checking whether package ‘gasanalyzer’ can be installed ... ERROR
     ```
     Installation failed.
     See ‘/mnt/revdep/checks/gasanalyzer/new/gasanalyzer.Rcheck/00install.out’ for details.
     ```

## Installation

### Devel

```
* installing *source* package ‘gasanalyzer’ ...
** this is package ‘gasanalyzer’ version ‘0.4.3’
** package ‘gasanalyzer’ successfully unpacked and MD5 sums checked
** using staged installation
** R
** inst
** byte-compile and prepare package for lazy loading
** help
*** installing help indices
** building package indices
...
** installing vignettes
** testing if installed package can be loaded from temporary location
Error: package or namespace load failed for ‘gasanalyzer’:
 .onLoad failed in loadNamespace() for 'gasanalyzer', details:
  call: NULL
  error: '​' cannot name a unit: it must be a single word that does not start with a digit.
Error: loading failed
Execution halted
ERROR: loading failed
* removing ‘/mnt/revdep/checks/gasanalyzer/new/gasanalyzer.Rcheck/gasanalyzer’


```
### CRAN

```
* installing *source* package ‘gasanalyzer’ ...
** this is package ‘gasanalyzer’ version ‘0.4.3’
** package ‘gasanalyzer’ successfully unpacked and MD5 sums checked
** using staged installation
** R
** inst
** byte-compile and prepare package for lazy loading
** help
*** installing help indices
** building package indices
** installing vignettes
** testing if installed package can be loaded from temporary location
** testing if installed package can be loaded from final location
** testing if installed package keeps a record of temporary installation path
* DONE (gasanalyzer)


```
# pacu (0.1.74)

* GitHub: <https://github.com/cldossantos/pacu>
* Email: <mailto:clsantos@iastate.edu>
* GitHub mirror: <https://github.com/cran/pacu>

Run `revdepcheck::revdep_details(, "pacu")` for more info

## Newly broken

*   checking running R code from vignettes ...
     ```
       ‘pacu_faq.Rmd’ using ‘UTF-8’... OK
       ‘pacu_sat.Rmd’ using ‘UTF-8’... OK
       ‘pacu_weather.Rmd’ using ‘UTF-8’... OK
       ‘pacu_ym.Rmd’ using ‘UTF-8’... failed
       ‘pacu.Rmd’ using ‘UTF-8’... OK
      ERROR
     Errors in running code in vignettes:
     when running code in ‘pacu_ym.Rmd’
       ...
     
     > ymp1 <- pa_yield(input = raw.yield, boundary = boundary, 
     +     algorithm = "simple", lbs.per.bushel = 56, unit.system = "metric", 
     +     verbose =  .... [TRUNCATED] 
     Guessing units of moisture to be %
     Guessing units of yield to be bushel/acre
     
       When sourcing ‘pacu_ym.R’:
     Error: The units measure different quantities: cannot convert bu/acre into g/m^2.
     Execution halted
     ```

# PKNCA (0.12.1)

* GitHub: <https://github.com/humanpred/pknca>
* Email: <mailto:wdenney@humanpredictions.com>
* GitHub mirror: <https://github.com/cran/PKNCA>

Run `revdepcheck::revdep_details(, "PKNCA")` for more info

## Newly broken

*   checking tests ...
     ```
       Running ‘spelling.R’
       Running ‘testthat.R’
      ERROR
     Running the tests in ‘tests/testthat.R’ failed.
     Last 13 lines of output:
         5. │   │ │ └─base::force(code)
         6. │   │ ├─base::withCallingHandlers(...)
         7. │   │ └─base::withVisible(code)
         8. │   └─rlang::eval_bare(quo_get_expr(.quo), quo_get_env(.quo))
         9. └─PKNCA::pknca_units_table(...)
        10.   ├─units::set_units(...)
        11.   └─units:::set_units.units(...)
        12.     ├─base::`units<-`(`*tmp*`, value = as_units(value, ...))
        13.     └─units:::`units<-.units`(`*tmp*`, value = as_units(value, ...))
        14.       └─units:::ud_convert_to(x, from, value)
       
       [ FAIL 1 | WARN 0 | SKIP 0 | PASS 1977 ]
       Error:
       ! Test failures.
       Execution halted
     ```

## In both

*   checking running R code from vignettes ...
     ```
     ...
       ‘v07-post-processing.Rmd’ using ‘UTF-8’... OK
       ‘v07-unit-conversion.Rmd’ using ‘UTF-8’... OK
       ‘v08-data-imputation.Rmd’ using ‘UTF-8’... OK
       ‘v20-superposition.Rmd’ using ‘UTF-8’... OK
       ‘v21-methods-for-dose-aware-interpolation-and-extrapolation.Rmd’ using ‘UTF-8’... OK
       ‘v22-time-to-steady-state.Rmd’ using ‘UTF-8’... OK
       ‘v23-auc-integration-methods.Rmd’ using ‘UTF-8’... OK
       ‘v30-training-session.Rmd’ using ‘UTF-8’... OK
       ‘v40-options-for-controlling-PKNCA.Rmd’ using ‘UTF-8’... OK
       ‘v60-PKNCA-validation.Rmd’ using ‘UTF-8’... OK
       ‘v80-writing-parameter-functions.Rmd’ using ‘UTF-8’... OK
      ERROR
     Errors in running code in vignettes:
     when running code in ‘v03-selection-of-calculation-intervals.Rmd’
       ...
     
     > library(ggplot2)
     
     > source("../tests/testthat/helper-generate_data.R")
     Warning in file(filename, "r", encoding = encoding) :
       cannot open file '../tests/testthat/helper-generate_data.R': No such file or directory
     
       When sourcing ‘v03-selection-of-calculation-intervals.R’:
     Error: cannot open the connection
     Execution halted
     ```

# quantities (0.2.4)

* GitHub: <https://github.com/r-quantities/quantities>
* Email: <mailto:iucar@fedoraproject.org>
* GitHub mirror: <https://github.com/cran/quantities>

Run `revdepcheck::revdep_details(, "quantities")` for more info

## Newly broken

*   checking examples ... ERROR
     ```
     ...
     > ### Name: parse_quantities
     > ### Title: Parse Units and Errors
     > ### Aliases: parse_quantities parse_units parse_errors
     > 
     > ### ** Examples
     > 
     > parse_quantities("(1.6021766208 +/- .0000000098) e-19 C")
     1.60217662(1)e-19 [C]
     > parse_quantities("1.6021766208(98) e-19 C")
     1.60217662(1)e-19 [C]
     > parse_units("1.6021766208 e-19 C")
     1.602177e-19 [C]
     > parse_errors("1.6021766208(98) e-19")
     1.60217662(1)e-19
     > 
     > # quantities are converted to the first unit
     > parse_quantities(c("12.34(2) m/s", "36.5(1) km/h"))
     Units: [m/s]
     Errors: 0.02000000 0.02777778
     [1] 12.34000 10.13889
     > 
     > # or kept as a list of mixed units
     > parse_quantities(c("1.02(5) g", "2.51(0.01) V", "(3.23 +/- 0.12) m"))
     Error: the values and the units have different sizes
     Execution halted
     ```

*   checking tests ...
     ```
       Running ‘testthat.R’
      ERROR
     Running the tests in ‘tests/testthat.R’ failed.
     Last 13 lines of output:
           ▆
        1. ├─quantities::set_quantities(10, "celsius", 20, mode = "standard") at test-tidyverse.R:56:3
        2. └─quantities:::set_quantities.numeric(10, "celsius", 20, mode = "standard")
        3.   ├─quantities::`quantities<-`(...)
        4.   └─quantities:::`quantities<-.numeric`(...)
        5.     └─quantities:::`quantities<-.quantities`(x, value)
        6.       ├─errors::`errors<-`(`*tmp*`, value = value[[2]])
        7.       └─quantities:::`errors<-.units`(`*tmp*`, value = value[[2]])
        8.         └─units:::Ops.units(xx, value)
        9.           └─units:::ud_ops(e1, e2, .Generic, simplify)
       
       [ FAIL 4 | WARN 0 | SKIP 2 | PASS 672 ]
       Error:
       ! Test failures.
       Execution halted
     ```

*   checking running R code from vignettes ...
     ```
       ‘introduction.Rmd’ using ‘UTF-8’... OK
       ‘parsing.Rmd’ using ‘UTF-8’... failed
      ERROR
     Errors in running code in vignettes:
     when running code in ‘parsing.Rmd’
       ...
     
     > for (name in names(d.quantities)) {
     +     message(name)
     +     d.quantities[[name]] <- parse_quantities(d.quantities[[name]])
     +     d.units[[name]] < .... [TRUNCATED] 
     quantities
     
       When sourcing ‘parsing.R’:
     Error: the values and the units have different sizes
     Execution halted
     ```

# sf (1.1-4)

* GitHub: <https://github.com/r-spatial/sf>
* Email: <mailto:edzer.pebesma@uni-muenster.de>
* GitHub mirror: <https://github.com/cran/sf>

Run `revdepcheck::revdep_details(, "sf")` for more info

## Newly broken

*   checking examples ... ERROR
     ```
     Running examples in ‘sf-Ex.R’ failed
     The error most likely occurred in:
     
     > ### Name: st_coordinates
     > ### Title: retrieve coordinates in matrix form
     > ### Aliases: st_coordinates st_coordinates.sf st_coordinates.sfg
     > ###   st_coordinates.sfc
     > 
     > ### ** Examples
     > 
     > x = st_sfc(st_point(c(1.234, 1.234)), crs = 3003) # units: m
     > st_coordinates(x)
              X     Y
     [1,] 1.234 1.234
     > 
     > st_precision(x) = 1e1
     > st_coordinates(x, round = TRUE) # round 1 decimal place
            X   Y
     [1,] 1.2 1.2
     > 
     > st_precision(x) = units::set_units(1, cm)
     Error: The units are reciprocal: cannot convert cm into 1/m. Convert 1/x instead.
     Execution halted
     ```

*   checking tests ...
     ```
     ...
       Running ‘spatstat.R’
       Comparing ‘spatstat.Rout’ to ‘spatstat.Rout.save’ ... OK
       Running ‘stars.R’
       Comparing ‘stars.Rout’ to ‘stars.Rout.save’ ... OK
       Running ‘test-by-element.R’
       Comparing ‘test-by-element.Rout’ to ‘test-by-element.Rout.save’ ... OK
       Running ‘testthat.R’
      ERROR
     Running the tests in ‘tests/testthat.R’ failed.
     Last 13 lines of output:
       Backtrace:
           ▆
        1. ├─testthat::expect_identical(...) at test-sfc.R:96:9
        2. │ └─testthat::quasi_label(enquo(expected), expected.label)
        3. │   └─rlang::eval_bare(expr, quo_get_env(quo))
        4. ├─sf::st_set_precision(x, units::set_units(100, m))
        5. └─sf:::st_set_precision.sfc(x, units::set_units(100, m))
        6.   ├─base::`units<-`(`*tmp*`, value = 1/u)
        7.   └─units:::`units<-.units`(`*tmp*`, value = 1/u)
        8.     └─units:::ud_convert_to(x, from, value)
       
       [ FAIL 1 | WARN 4 | SKIP 67 | PASS 927 ]
       Error:
       ! Test failures.
       Execution halted
     ```

# spatsoc (0.2.14)

* GitHub: <https://github.com/ropensci/spatsoc>
* Email: <mailto:robit.alec@gmail.com>
* GitHub mirror: <https://github.com/cran/spatsoc>

Run `revdepcheck::revdep_details(, "spatsoc")` for more info

## Newly broken

*   checking examples ... ERROR
     ```
     ...
       1:     1  1.4903118 [rad]   696214.3    5508342  0.5997289 [rad]
       2:     2  1.7942728 [rad]   696228.1    5508344  1.7285069 [rad]
       3:     3  0.9220273 [rad]   696760.4    5508245  0.9679820 [rad]
       4:     4 -1.7726867 [rad]   696965.7    5508380 -1.7070067 [rad]
       5:     5 -2.3533764 [rad]   696074.7    5508214 -0.8348445 [rad]
      ---                                                              
     116:     8  2.6583955 [rad]   696952.5    5508004  2.4662821 [rad]
     117:     9 -1.4177958 [rad]   697014.8    5507923 -2.9981952 [rad]
     118:    10  0.5336646 [rad]   697015.8    5507916  0.5103765 [rad]
     119:    11 -1.0819257 [rad]   697285.0    5508368 -1.1444566 [rad]
     120:    40         NA [rad]   696620.8    5508731         NA [rad]
     > 
     > # Calculate leader in terms of position along group direction
     > leader_direction_group(
     +   DT,
     +   coords = c('X', 'Y'),
     +   crs = 32736
     + )
     Error in `leader_direction_group()`:
     ! sf::st_crs(crs)$ud_unit is m, leader_direction_group requires planar coordinates in m
     Backtrace:
         ▆
      1. └─spatsoc::leader_direction_group(DT, coords = c("X", "Y"), crs = 32736)
      2.   └─rlang::abort(...)
     Execution halted
     ```

*   checking tests ...
     ```
       Running ‘testthat.R’
      ERROR
     Running the tests in ‘tests/testthat.R’ failed.
     Last 13 lines of output:
        2. │ └─testthat::quasi_label(enquo(object))
        3. │   └─rlang::eval_bare(expr, quo_get_env(quo))
        4. └─spatsoc::leader_direction_group(DT, coords = coords, crs = utm)
        5.   └─rlang::abort(...)
       ── Error ('test-leader-direction-group.R:309:1'): (code run outside of `test_that()`) ──
       Error in `leader_direction_group(expect_DT, coords = coords, return_rank = TRUE, group = group, crs = utm)`: sf::st_crs(crs)$ud_unit is m, leader_direction_group requires planar coordinates in m
       Backtrace:
           ▆
        1. └─spatsoc::leader_direction_group(...) at test-leader-direction-group.R:309:1
        2.   └─rlang::abort(...)
       
       [ FAIL 12 | WARN 0 | SKIP 0 | PASS 944 ]
       Error:
       ! Test failures.
       Execution halted
     ```

## In both

*   checking running R code from vignettes ...
     ```
     ...
     Errors in running code in vignettes:
     when running code in ‘faq.Rmd’
       ...
     
     > DT[, `:=`(c("idate", "itime"), IDateTime(datetime))]
     
     > group_polys(DT, area = FALSE, crs = utm, hrType = "mcp", 
     +     hrParams = list(grid = 60, percent = 95), id = "ID", coords = c("X", 
     +         "Y") .... [TRUNCATED] 
     
       When sourcing ‘faq.R’:
     Error: object 'utm' not found
     Execution halted
     when running code in ‘using-in-sna.Rmd’
       ...
     Generating  10  x  10  matrix
     
     > randDaily[, `:=`(population, sample(1:2, .N, replace = TRUE))]
     
     > iterYearLs <- unique(randStep[!(observed), .(iteration, 
     +     yr, population)])
     
       When sourcing ‘using-in-sna.R’:
     Error: object 'population' not found
     Execution halted
     ```

# tidystata (0.4.3)

* GitHub: <https://github.com/socimh/tidystata>
* Email: <mailto:mhshenaa@connect.ust.hk>
* GitHub mirror: <https://github.com/cran/tidystata>

Run `revdepcheck::revdep_details(, "tidystata")` for more info

## Newly broken

*   checking tests ...
     ```
       Running ‘testthat.R’
      ERROR
     Running the tests in ‘tests/testthat.R’ failed.
     Last 13 lines of output:
         'test-spearman.R:58:1', 'test-stata-parity-summ.R:4:1', 'test-std.R:47:1',
         'test-stress-matrix.R:4:1', 'test-summ.R:942:1',
         'test-tab-coverage-cross.R:4:1', 'test-tab-coverage-joint.R:4:1',
         'test-tab-coverage-oneway.R:4:1', 'test-tab.R:1351:1', 'test-timer.R:451:1',
         'test-type-conversion.R:459:1', 'test-variables.R:230:1',
         'test-varlist.R:386:1'
       
       ══ Failed tests ════════════════════════════════════════════════════════════════
       ── Failure ('test-row-stats-types.R:294:3'): affine units cannot disguise sums or dispersion as absolute scales ──
       Expected `row_mean(db)` to throw a error.
       
       [ FAIL 1 | WARN 0 | SKIP 55 | PASS 13423 ]
       Error:
       ! Test failures.
       Execution halted
     ```

