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

## Findings

After removing one duplicate, there are 71 responses. The typical (median) student reported a GPA drop of 0.25 points and 2.5 fewer study hours after moving online.

- **GPA:** changes in GPA differed by answer for nine of the ten questions tested. The strongest links were with feeling they did better online (effect size 0.55), needing other online tools (0.42) and how much weight the teacher gave to work outside exams (0.40).
- **Study hours:** changes in study hours differed for all four questions tested, most strongly for loss of math support (0.26).
- **No clear link:** GPA change did not differ by whether students disliked online learning (p = 0.15).

Effect sizes are eta squared from the Kruskal-Wallis tests. These are self-reported answers from a small sample, so they show associations and not causes. The p-values are not adjusted for testing several questions.

## Files

| File | Contents |
| --- | --- |
| `analysis_latest.R` | Full analysis |
| `6460_final_data.csv` | Survey responses |

## Running it

The script reads `final_data.csv`, so rename the data file or edit that line, and set your path in `setwd()`. The analysis uses a 0.10 significance level because the sample is small, so treat the results as exploratory.

**Stack:** R, tidyverse, rstatix, FSA, psych
