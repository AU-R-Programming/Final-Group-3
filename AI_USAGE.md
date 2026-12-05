# AI Usage

This file lists every AI tool used in the project, links the chats, and gives examples of how we tested, corrected or rejected what the AI produced.

## AI tools used

| Tool | Used by | What for |
|---|---|---|
| Claude (Anthropic), claude.ai | Camden Awtrey | Talking through the DESIGN.md policy decisions, reviewing our code, tests, DESIGN.md and the report against the spec, and drafting this file |

## Chat links

| Chat | Date | What it covered | Link |
|---|---|---|---|
| Design, code and report review | Nov 30 to Dec 4 | Options for each DESIGN.md policy (we made the choices), reviews of `fit.R`, `retain.R`, `candidates.R`, `spider.R`, the test files and the report, and the first draft of this file | <https://claude.ai/share/557e84b8-1fd9-4292-9317-5951356a30ea> |

## What the AI did and didn't write

- **Code.** Camden wrote `spider.R`, `fit.R`, `candidates.R` and `retain.R`, and the tests in `test-object.R`, `test-fit.R` and `test-edge-cases.R`. In the review chat, the AI was asked not to write code or tests. It explained the spec's requirements and the options, reviewed what we wrote, and ran our code in its own R session to check it.
- **DESIGN.md.** Written by Camden in his own words. The AI laid out the spec's requirements and the options for each policy, and the decisions are ours. It then reviewed the drafts against the spec, and we fixed what it found.
- **Report.** Written by Camden. The AI reviewed the knitted HTML and the `.Rmd`, and some of its findings changed the analysis (see below).
- **This file.** First drafted by the AI from our notes and the chat history, then checked and edited by us.

## Examples where we tested, corrected or rejected AI output

1. **Corrected: the AIC cost of a noise predictor.** While explaining the tie test, the AI said a noise predictor "pays about +2" AIC. Camden pointed out that this is only the penalty, and that adding any term also lowers the RSS. The AI agreed: the net change averages about +1 (2 minus a chi-square with 1 df), and a noise term lowers AIC about 16% of the time.

2. **Corrected: why the broad run's Rashomon subset had only one model.** The AI found the report's original explanation wrong. It fit all 3,003 six-predictor subsets of the broad pool and found six models within 2 AIC of the run's best, only one of them evaluated by SPIDER. It said the `m` cap had left them out. Camden tested this further by rebuilding every dimension-6 candidate before the cap. Only 2 of the 5 missed models had been candidates that the cap dropped. The other 3, including the best one (AIC 922.3), were never candidates, because none of their size-5 parents were kept at dimension 5. The report section "Checking what the broad run missed" and the limitations use Camden's corrected explanation.

3. **Corrected: the shared core of the medium run's Rashomon models.** The AI said all five medium-run Rashomon models contain A1, A4, B3 and C2. Our computed intersection, `Reduce(intersect, ...)`, showed that B2 is in all five too, and the report uses the computed result.

4. **Changed: the tie test.** The AI suggested making an exact tie with two identical columns. Camden pointed out that past dimension 1, the model with both copies is rank-deficient. `lm()` drops one copy, so the test would mix ties with rank deficiency. We split it into separate tests: an exact tie at `p_max = 1`, a tie from a constant `eval_func`, and the tolerance boundary.

5. **Rejected or changed: proposals in the planning notes.**
   - `notes/plan.md` proposed restoring the user's random state when `spider()` exits. We chose to call `set.seed()` once, like the lecture's `mc_int()`, and documented the side effect instead.
   - It proposed a stop reason called "no finite scores". We use "all candidates failed" and keep that dimension's rows with `NA` scores.
   - When talking through failed fits, the AI offered treating rank-deficient fits as failures. We kept them as valid fits, because `lm()` returns a finite AIC, and listed them as a limitation.

6. **Tested before committing.**
   - **Input checks.** After fixing Sam's first version of the input checks, Camden ran `p_max = 0`, `q = 1.5`, `m = 2.5`, an `NA` in `X` and a valid call before committing (commit `0c8b1b8`). These bugs are written up in `BUGS.md` and in the report.
   - **`fit_and_score()`.** Camden checked that a normal fit matches `AIC(lm(...))`, that every failure gives `NA`, that `eval_func` sees `x1`, `x2`, …, and that a duplicated column gives the same AIC as the smaller model.

## AI review findings we checked and applied

- **`fit.R`:** the `tryCatch()` could hide bugs in the calling code and could silently fit a stray `x7` from the global environment. We added a check on predictor positions before the `tryCatch()`.
- **Report:**
  - Mean Jaccard mixed model sizes, so we now report it within each dimension.
  - The medium-run Rashomon subset was overstated, so it's now described as a weak Rashomon effect (shared core, Jaccard 0.24).
  - The bug report's failing example now runs the original loop, because the extra `}` meant `spider()` couldn't run as a whole at the time.
- **`spider.R`:** we added an `@details` section on the random state and failed fits, an example that actually samples, and a short criterion label for long anonymous functions.
- **Tests:**
  - The stray-`x7` test in `test-fit.R` didn't reproduce the real problem.
  - The edge-case tests were missing the spec's "one retained singleton" case.
  - The tie fixture had empty column names.

## Group statement

We used AI as a reviewer and to explain options, not as a substitute for understanding the work. We made every design decision and wrote the package code and tests ourselves. Before applying any AI finding, we checked it by running the code, re-deriving the result, or comparing it with the spec. We rejected or corrected AI output when our checks disagreed with it, as in the examples above. We are responsible for the correctness of everything in this repository and the report.
