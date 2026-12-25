# Evaluating a Business Plan Competition: A Replication of McKenzie (2017)

A reproducible R Markdown replication of the Nigeria **YouWiN!** business plan competition evaluation
(McKenzie, 2017, *American Economic Review*), extended with an attrition analysis, a comparison
of full employment distributions, and a plain-language discussion of what the results mean for a program funder.

**Read the report:** [`analysis.md`](analysis.md) (rendered on GitHub) or `analysis.html` (with collapsible code).

## Visual showcase

All three figures use the experimental sample: 1,841 lottery applicants, of whom 541 already ran a firm
(278 winners, 263 control) and 1,300 did not (451 winners, 849 control). Each is also available as SVG in
[`output/figures/`](output/figures/).

### 1. Did winners' firms grow, and does the answer survive attrition?

![Control and winner shares with 10+ workers, ITT effects with 95% confidence intervals, and Lee bounds](output/figures/fig-itt-levels-bounds.png)

At year 2, winning raised the share with 10+ workers by 21.5 points for existing firms and 28.8 points for new
firms. By year 5 the effects were 13.1 and 11.1 points. Lee bounds, trimmed within strata, stay above zero from year 2
onward; in year 1 they include zero for both groups. Adding sampling error, the existing-firm interval in year 5 also
includes zero.
*N = 421 to 499 (existing) and 987 to 1,159 (new) per wave. Robust standard errors, one row per applicant, no clustering.*

### 2. Can the comparison be trusted?

![Baseline balance and response rates by arm](output/figures/fig-credibility-waves.png)

Existing-firm winners and controls had similar headcounts at baseline. Winners answered more follow-up surveys, by
1 to 12 points depending on the group and wave, which is why the bounds matter.
*Balance: N = 443 of 541 existing-firm applicants, robust standard errors, no clustering. Response rates: all 1,841 applicants.*

### 3. Who grew?

![Empirical CDFs of total employment for winners and control, by firm type and year](output/figures/fig-cdf-employment.png)

The gain is spread across most of the size distribution. It includes applicants who would otherwise have no
firm at all, not only firms near the 10-worker mark.
*N = 422 to 500 (existing) and 987 to 1,159 (new) per wave. Kolmogorov-Smirnov p-values from 1,999 within-strata permutations,
one row per applicant, no clustering; not corrected for attrition.*

**Redraw the figures** from the saved estimates (no raw data needed):

```bash
Rscript scripts/03_figures.R
```

To re-estimate from the raw data, knit `analysis.Rmd` ([steps below](#how-to-reproduce)).

## Why this project

Funders of business support programs (accelerators, grants, training) are usually asked one question:
*did the program actually grow the businesses it served?* This project works through a clean, randomized
answer to that question using public data, and shows the workflow I would apply to an Economic Development
Corporation's own participant data, including firm-level financial statements.

### If you run a program or fund one

- The report is written so the **findings and caveats are readable without the code** (Sections 1, 5, 8).
- Section 9 lists what a program needs to collect (baseline snapshot, a comparison group, consistent P&L
  fields, follow-up consent) so its own results can be evaluated credibly later.

### If you are a researcher

- Outcome variables are rebuilt from the authors' Stata do-files and estimated with `fixest`.
- Extensions beyond the original tables: a response-rate comparison by arm, Lee (2009) trimming bounds on the headline outcome, and employment CDFs with
  stratified permutation tests.
- Everything runs from one document, from raw `.dta` files to figures to prose.

## Key takeaways

- Randomized winners were far more likely to run firms with **10 or more workers**, with effects on the
  order of 20 to 30 percentage points around years 2 to 3.
- The effects **shrink by year 5**, clearly for new firms and less clearly for existing firms. Control means barely
  move, which points to winners' firms contracting, but changes in who answers the survey cannot be ruled out.
- Differential survey response between winners and non-winners is checked and bounded rather than assumed away.
- The treatment is money, so the design cannot separate cash from advice or networks. That distinction
  matters for evaluating accelerators.

## Methods in brief

For applicant type (new / existing), survey wave *k*, and outcome *Y* (operates a firm, total workers,
10+ workers), on the randomized experimental sample:

```
Y_ik = a_k + b_k * Treat_i + g_strata(i) + e_ik
```

`Treat` is random grant assignment, strata are region x existing x female (the randomization strata), and
standard errors are heteroskedasticity-robust. Because assignment is random, `b_k` is the causal intent-to-treat
effect of winning at wave *k*.

## Repository structure

```
.
├── analysis.Rmd             # the full analysis: data build, estimation, figures, write-up
├── analysis.md / .html      # knitted output (created when you knit)
├── scripts/
│   ├── design_system.R      # palette, typography, theme, export helper
│   └── 03_figures.R         # draws the figures from saved estimates; no estimation
├── data/raw/                # place the replication .dta files here (not committed)
│   └── README.md            # which files, and where to get them
├── output/estimates/        # aggregated figure inputs saved by the knit (no applicant-level rows)
├── output/figures/          # figures (300-DPI PNG and SVG)
├── youwin-replication.Rproj
└── README.md
```

## How to reproduce

1. **Get the data.** Follow [`data/raw/README.md`](data/raw/README.md). The raw files are not redistributed here.
2. **Install R (4.1 or later) and the packages:**

   ```r
   install.packages(c("here", "haven", "dplyr", "tidyr", "purrr",
                      "ggplot2", "fixest", "knitr", "rmarkdown",
                      "patchwork", "ragg", "svglite", "systemfonts"))
   ```

3. **Knit.** Open `youwin-replication.Rproj` in RStudio, then:

   ```r
   rmarkdown::render("analysis.Rmd", output_format = "all")
   ```

## Known deviations from the paper

- The authors' round-4 do-file codes gender from a different column than their main do-file (15 lottery applicants
  differ). This report uses one coding throughout, so **year-5 effects differ from Table 7 by up to 0.4 percentage
  points and 0.04 workers**. Years 1 to 3 match to rounding.
- For existing-firm applicants, baseline headcount (from the application) and follow-up headcount (owner plus
  employees) are not measured identically, so baseline headcount is used only for the balance check.
- Lee bounds are reported both pooled and within randomization strata. The authors trim pooled and then control for strata.

Compare the replicated tables against the paper's tables and the authors' do-files; any substantive difference
should be treated as a bug in this repository.

## Reference

McKenzie, David (2017). "Identifying and Spurring High-Growth Entrepreneurship: Experimental Evidence from a
Business Plan Competition." *American Economic Review* 107(8): 2278-2307.

---

*Author: Amir Azlan | mamir3002@gmail.com | www.linkedin.com/in/amirazln/*
