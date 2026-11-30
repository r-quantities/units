# PKbioanalysis (0.5.0)

* GitHub: <https://github.com/OmarAshkar/PKbioanalysis>
* Email: <mailto:omar.i.elashkar@gmail.com>
* GitHub mirror: <https://github.com/cran/PKbioanalysis>

Run `revdepcheck::revdep_details(, "PKbioanalysis")` for more info

## Newly broken

*   checking tests ...
     ```
       Running ‘testthat.R’
      ERROR
     Running the tests in ‘tests/testthat.R’ failed.
     Last 13 lines of output:
        26. │                                     │ ├─base::tryCatch(...)
        27. │                                     │ │ └─base (local) tryCatchList(expr, classes, parentenv, handlers)
        28. │                                     │ │   └─base (local) tryCatchOne(expr, names, parentenv, handlers[[1L]])
        29. │                                     │ │     └─base (local) doTryCatch(return(expr), name, parentenv, handler)
        30. │                                     │ └─base::withCallingHandlers(...)
        31. │                                     └─duckdb:::rapi_startup(...)
        32. ├─duckdb (local) `<fn>`(...)
        33. │ └─rlang::abort(error_parts, class = "duckdb_error", !!!fields)
        34. │   └─rlang:::signal_abort(cnd, .file)
        35. │     └─base::signalCondition(cnd)
        36. └─rlang (local) `<fn>`(`<dckdb_rr>`)
        37.   └─handlers[[1L]](cnd)
        38.     └─duckdb:::rethrow_error_from_rapi(e, call)
        39.       └─rlang::abort(msg, class = "duckdb_error", call = call, !!!fields)
       Execution halted
     ```

## In both

*   checking dependencies in R code ... NOTE
     ```
     Namespace in Imports field not imported from: ‘htmlwidgets’
       All declared Imports should be used.
     ```

# WISP.data (1.0.0)

* GitHub: <https://github.com/oggioniale/WISP.data>
* Email: <mailto:alessandro.oggioni@cnr.it>
* GitHub mirror: <https://github.com/cran/WISP.data>

Run `revdepcheck::revdep_details(, "WISP.data")` for more info

## Newly broken

*   checking whether package ‘WISP.data’ can be installed ... ERROR
     ```
     Installation failed.
     See ‘/output/candidate/revdep/checks/WISP.data/new/WISP.data.Rcheck/00install.out’ for details.
     ```

## Installation

### Devel

```
* installing *source* package ‘WISP.data’ ...
** this is package ‘WISP.data’ version ‘1.0.0’
** package ‘WISP.data’ successfully unpacked and MD5 sums checked
** using staged installation
** R
** inst
** byte-compile and prepare package for lazy loading
** help
*** installing help indices
*** copying figures
...
** installing vignettes
** testing if installed package can be loaded from temporary location
Error: package or namespace load failed for ‘WISP.data’:
 .onLoad failed in loadNamespace() for 'WISP.data', details:
  call: NULL
  error: name "Nephelometric Turbidity Unit" cannot be installed: udunits does not read it as this unit
Error: loading failed
Execution halted
ERROR: loading failed
* removing ‘/output/candidate/revdep/checks/WISP.data/new/WISP.data.Rcheck/WISP.data’


```
### CRAN

```
* installing *source* package ‘WISP.data’ ...
** this is package ‘WISP.data’ version ‘1.0.0’
** package ‘WISP.data’ successfully unpacked and MD5 sums checked
** using staged installation
** R
** inst
** byte-compile and prepare package for lazy loading
** help
*** installing help indices
*** copying figures
** building package indices
** installing vignettes
** testing if installed package can be loaded from temporary location
** testing if installed package can be loaded from final location
** testing if installed package keeps a record of temporary installation path
* DONE (WISP.data)


```
