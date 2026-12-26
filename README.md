# Non-Parametric Analysis of Survey Data

R code for a paper on how students experienced the move to online math classes. The survey uses Likert scale answers, which are ordered categories, so the analysis relies on methods that do not assume normally distributed data.

## Questions

- Do changes in GPA differ with how students felt about support, confidence, exam anxiety and online learning?
- Do changes in study hours differ in the same way?
- Which survey questions group together?

## Methods

- **Group differences:** Kruskal-Wallis tests, Dunn post-hoc tests with Benjamini-Hochberg correction, and effect sizes
- **Relationships between questions:** polychoric correlation
- **Structure:** factor analysis and hierarchical clustering
- **Charts:** waffle charts, correlation plots and dendrograms

## Files

| File | Contents |
| --- | --- |
| `analysis_latest.R` | Full analysis |
| `6460_final_data.csv` | Survey responses |

## Running it

The script reads `final_data.csv`, so rename the data file or edit that line, and set your path in `setwd()`. The sample is small (about 70 responses) and the analysis uses a 0.10 significance level, so treat the results as exploratory.

**Stack:** R, tidyverse, rstatix, FSA, psych
