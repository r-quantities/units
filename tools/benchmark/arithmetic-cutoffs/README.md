# Small arithmetic length-cutoff investigation (2026-12-02)

Read-only experiment following the drop-dispatch revision. No package code,
production heuristic, dependency, or representation changed. No full benchmark,
package-check or reverse-dependency rerun was undertaken for this experiment.

## Decision supported by the measurements

Do not add a blanket arithmetic length cutoff above the current empty/scalar
rejection. Grouping already helps homogeneous vectors of length two for six of
the seven measured workloads, and all seven homogeneous workloads at length eight.
Matching-unit addition is the exception at length two. At two elements per unit
pair, matching-unit addition remains slower grouped through length 64, whereas
all six other workloads benefit. A length-only gate does not distinguish these
cost regimes.

Keep the current reuse gate for now: all-distinct inputs favor element-wise
execution, and forced grouping is worse still. The cost of preparing those
inputs before rejection is real, but a blanket cutoff would also remove much
larger savings on few-pair inputs. Changing pair preparation or operation-specific
profitability decisions is a separate investigation, not a result of this one.
Do not introduce a mixed-only matching/conversion policy to decide the path.

An earlier empty/scalar check remains a possible tiny cleanup, not a compelling
performance change based on this prototype. It needs no new numerical cutoff.

## Selected public-method timings

Microseconds per complete call, medians across four timing blocks:

| N | Unit pairs | Operation | Element-wise clone | Current production method |
|---:|---:|---|---:|---:|
| 2 | 1 | matching-unit addition | 33.1 | 48.9 |
| 2 | 1 | addition requiring conversion | 80.3 | 72.8 |
| 2 | 1 | multiply by numeric scalar | 97.3 | 80.0 |
| 8 | 1 | matching-unit addition | 113.3 | 51.7 |
| 8 | 1 | multiply by numeric scalar | 383.2 | 84.3 |
| 8 | 4 | matching-unit addition | 115.3 | 138.4 |
| 8 | 4 | addition requiring conversion | 310.3 | 235.6 |
| 8 | 8 | multiply by numeric scalar | 380.0 | 421.5 |
| 16 | 8 | matching-unit addition | 231.0 | 256.9 |
| 16 | 8 | addition requiring conversion | 634.2 | 461.6 |
| 64 | 32 | matching-unit addition | 906.0 | 973.7 |
| 64 | 32 | addition requiring conversion | 2,578.8 | 1,818.5 |

All-distinct production calls reject grouping after preparation. Their overhead
against the element-wise clone ranges from 4.3–18.5% at length eight and
1.2–7.0% at length 64 across the measured workloads. These fixtures differ from
the earlier standard-unit isolated controls; do not compare session medians as
if they were identical workloads.

### Empty/scalar prototype

The early prototype retains the production operation-selection condition and
adds `max(length(e1), length(e2)) >= 2L` before calling the grouping helper.
It recovers only about 0.02–0.16 microseconds on the empty cases, against roughly
1 microsecond available when the grouping branch is removed altogether.
On scalars its changes range from a 0.10 microsecond loss to a 2.32 microsecond
saving, depending on workload. The simple early length test itself has a cost;
removing the branch entirely is an idealized element-wise control, not a general
replacement method. These are tiny local measurements, not statistically
established improvements. Cheaper guard spellings have not been compared.

## Design and verification

- 112 N/K/workload cases. N=0,1,2,8,16,32,64 with K=1 or N where distinct;
  plus K=N/2 at N=8,16,32,64. K is the actual joint operand-unit pair count,
  also the mixed operand's type count in scalar multiplication.
- Seven workloads: x*2, 2*x, matching-unit addition, addition requiring conversion,
  pair multiplication, pair division and equality requiring conversion.
- Real registered alphabetic unit aliases represent scaled metres. Matching
  operands share symbolic units; converted operands use metres. Scalars are
  doubles, nonempty lists are plain and unnamed. This varies real ordinary
  conversion work without fabricating a separate mixed-unit arithmetic policy.
- Each stage uses a cloned installed public Ops.mixed_units method registered
  only inside its fresh R process. The element-wise clone disables only the
  grouped branch and retains its exact legacy switch, reconstruction and S3
  dispatch. The forced clone removes only the helper's K<=N/2 gate; all ordinary
  operations, input/result guards, warning/error fallbacks and native
  reconstruction are retained. The early clone adds the length condition above.
  The installed namespace and source files are not rewritten.
- Every stage result is checked with identical() against the element-wise
  clone before timing. No result mismatches occurred. This finite plain-input
  check is not a general compatibility claim.
- Four timing blocks with forward/reverse/reverse/forward stage order. Extremes
  use two fresh R processes (blocks 1/2 and 3/4); the supplemental half-reuse
  cases use four blocks in a third fresh process. Execution is sequential,
  with no other checks or timing jobs launched concurrently.
- bench::mark(min_time=.025,min_iterations=8,max_iterations=300,
  filter_gc=FALSE), preceded by GC. The iteration cap can bind on tiny calls;
  this is a small exploratory experiment, not a precision/significance study.
- R 4.5.2, the installed post-drop-dispatch candidate at
  `/tmp/units-drop-dispatch-validation/library`, pinned benchmark dependencies.
  See session files and source-hashes.csv. No quantities/errors arithmetic is
  included; metadata fallback and process-history growth are separate concerns.

[Summary](summary.csv), [all timing observations](all-runs.csv), individual
runs-*.csv and session-*.txt retain unfavorable results, bench-visible allocations
and GC counts. No binary outputs were generated. Component costs are not measured
separately here: the comparison concerns complete dispatched calls.

## Limits and next step

No crossover is established at lengths 3–7, for intermediate reuse beyond the
selected half-reuse cases, or for other dimensions, metadata complexity, names,
recycling, ordinary-units operands, method overrides or uncertainty metadata.
Subtraction, inequality and numeric-left division were not measured. An
operation- or metadata-specific rule cannot be inferred universally from these
fixtures. In particular, do not interpret matching-addition results as evidence
that all addition should bypass grouping on short inputs.

The conservative recommendation is to leave arithmetic gates unchanged for this
PR unless a separately measured small early guard offers a clear worthwhile
improvement. No sophisticated cutoff model is justified by this small study.

## Reproduction

Run sequentially from the repository root, supplying the installed candidate
and pinned dependency libraries:

```sh
Rscript --vanilla tools/benchmark/arithmetic-cutoffs/run.R LIB DEPS tools/benchmark/arithmetic-cutoffs 1 2
Rscript --vanilla tools/benchmark/arithmetic-cutoffs/run.R LIB DEPS tools/benchmark/arithmetic-cutoffs 3 4
Rscript --vanilla tools/benchmark/arithmetic-cutoffs/run.R LIB DEPS tools/benchmark/arithmetic-cutoffs 1 4 middle
Rscript --vanilla tools/benchmark/arithmetic-cutoffs/summarize.R
```
