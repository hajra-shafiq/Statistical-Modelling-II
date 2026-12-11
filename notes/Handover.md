# Handover for group review

Question A candidate core formula: `injured ~ age + training_load + prev_injuries`, binomial(logit), no club factor in A. All three predictors numeric, 620 rows, no missing values. Coefficients: intercept -5.788607; age .105328; training .320054; prior injuries .511287. This is identical to Question C's existing baseline formula, so compare fixed and random club effects to this baseline. Do not copy A's diagnostics into C unless necessary to explain the comparison. Ask Nathan to include the final script (with relative file paths) in the group code appendix; group members should agree a common figure and table numbering scheme. Question B is match-level and independent of the player file; no merge. The report draft is a proposed working section, not an assertion that Hussain has reviewed or approved it. All Question A model estimates, likelihood ratio tests, diagnostics, and risk predictions have been run and verified in RStudio. Next, we just need to confirm the shared baseline model with Question C, finalise our page limits, and check figure numbering before pulling all sections together into the final report.


## Question A files

- [Technical statistical analysis](Question_A_Technical.md)
- [Group report section](Question_A_Report_Draft.md)
- [Statistical decisions](decision-notes_Hussain_PROPOSED.md)
- [Reproducible R code](../scripts/Question_A_Code.R)
- [Statistical outputs](../outputs/question_A/)
