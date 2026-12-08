# Student verification and AI disclosure checklist

The assignment expressly requires the student to write their own code, report and interpretation, disclose AI use, and check every AI-produced line against R documentation. This package is a draft for review, not a representation that these steps are complete.

- [ ] Obtain and execute the instructor's original workshop and review its debugging handout.
- [ ] Reconcile generator, Rule 1–3, field weights, match scores, assignment method, validation ordering and data dimensions with the course code.
- [ ] Check `?set.seed`, `?sample`, `?as.Date`, `?match`, `?duplicated`, `?sweep`, `?max.col`, `?write.csv`, `?saveRDS`, `?source`, and the remaining base R calls line by line using local help.
- [ ] Check `?stringdist::stringsim` (Jaro–Winkler), `?phonics::soundex`, `?ggplot2::ggsave`, `?tidyr::pivot_longer` and `?knitr::kable`.
- [ ] Verify TP + FN = 100 for every full-key evaluation; combined links = TP + FP; no ID used twice; F1 and net bias independently checked.
- [ ] Confirm blocking exclusion counts using the complete key. Verify first-100 versus full ordering is the actual workshop order, not the demonstration.
- [ ] Verify all displayed error examples are real computed errors and contain no raw names. If fewer than ten errors of a type exist, report all rather than inventing examples.
- [ ] Review the interpretation, rewrite in your own words and state your own error-cost assumptions.
- [ ] Render and inspect report; publish aggregates and code only, keeping data/ ignored.
- [ ] Add your assignment-related ChatGPT exchange (relevant sections highlighted), exact AI tool used, what it wrote and why, according to course policy. Do not include private keys or unrelated personal material.

References for checking key functions:
- https://search.r-project.org/CRAN/refmans/stringdist/html/stringsim.html
- https://cran.rstudio.org/web/packages/phonics/vignettes/phonics.html
- https://ggplot2.tidyverse.org/reference/ggsave.html
- https://tidyr.tidyverse.org/reference/pivot_longer.html
- https://quarto.org/docs/computations/r.html

The author of this draft checked documentation for the main string similarity and phonetic functions, but did not execute R or complete the student's line-by-line verification.
