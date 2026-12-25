# Raw data (not committed)

The data come from the public replication package for McKenzie (2017), *Identifying and Spurring
High-Growth Entrepreneurship: Experimental Evidence from a Business Plan Competition*
(American Economic Review). They are not redistributed in this repository, so please download
them from the original source and respect its terms of use (the World Bank Microdata Library
and the AER replication archive both host the YouWiN! survey data).

Place these files in this folder (`data/raw/`):

| File | Used for |
|---|---|
| `BaselineandFirstFollowup.dta` | Baseline characteristics, treatment assignment, year-1 outcomes |
| `SecondFollowup.dta` | Year-2 outcomes |
| `ThirdFollowup.dta` | Year-3 outcomes |
| `ExtraVarsNeeded.dta` | Variables the authors merged back in |
| `NigeriaYouWinR4public.dta` | Year-5 (fourth follow-up) outcomes |

The package also contains `pvaluesdata.dta`, `regionuid.dta`, `validURLr4.dta`,
`WebsiteValidatedOct42015.dta` and the authors' Stata do-files. `analysis.Rmd` does not need
them, but the do-files (`MainAnalysis_AERreplication.do`, `Round4replication.do`) are the
reference for how each variable is constructed, so keep a local copy to compare against.
