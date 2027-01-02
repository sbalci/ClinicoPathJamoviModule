# Statistical review: Chen et al. 2026, claudin-9 in colon adenocarcinoma

Reviewed 2027-01-02 with `/review-article-stats`. Sources: the article PDF (15 pages), Supplementary Data 1 (Figs S1–S6) and Supplementary Data 2 (Tables SI–SIV). The main claims were re-tested on the public data the authors used: [chen-2026-cldn9-checks.R](chen-2026-cldn9-checks.R).

## Bottom line

**The prognostic claim in the title is not supported.** CLDN9 mRNA is higher in colon adenocarcinoma (COAD) than in normal colon, and that finding looks solid. The prognostic evidence does not hold up:

1. The "independent prognostic factor" result (HR 2.94) comes from a small subset. The model includes perineural invasion, which is recorded for only 181 of 477 patients. Without that one covariate, the adjusted HR in our reproduction falls from 2.54 to **1.30 (0.82–2.04), p = 0.26**.
2. The external cohort shows no effect: adjusted HR 1.09, p = 0.70.
3. The AUCs reported for the nomogram (0.58, 0.59, 0.54) appear to belong to CLDN9 alone. They show that the marker barely discriminates.
4. Three survival statements in the text are contradicted by the article's own figures (Figs 2E, 2F and S4).

## Article summary

- **Design.** Retrospective analysis of public expression data, plus overexpression experiments in one cell line.
- **Cohorts.** TCGA-COAD (478 tumours; 477 in the Cox analysis), GSE41258 and GSE83889 (expression), GSE39582 (556 patients, external survival), and Kaplan-Meier Plotter (1061 patients).
- **Endpoint.** Overall survival (OS). CLDN9 was split at the median in TCGA.
- **Key analyses.** Tumour vs normal expression, Kaplan-Meier and Cox, nomogram with time-dependent ROC and calibration, methylation, GSEA/GO, immune infiltration, chemical enrichment, and RKO cell assays.

## Citation

| Field | Value |
|---|---|
| Title | Claudin-9 promotes tumor progression and predicts poor prognosis in colon adenocarcinoma |
| Authors | Chen X, Liao H, Luo Q, Jiang X, Chu M, Wang M, Shen S, Xu Y |
| Journal | Oncology Letters |
| Year / Volume / Issue / Article | 2027 / 33 / 2 / 75 (online 30 December 2026) |
| DOI | 10.3892/ol.2026.16010 (confirmed in Crossref) |
| PMID | TODO: not yet in PubMed on 2027-01-02 |
| Publisher / ISSN | Spandidos Publications / 1792-1082 |
| BibTeX | [chen-2026-cldn9-coad.bib](chen-2026-cldn9-coad.bib) |
| Retraction status | Could not be checked in PubMed, because the article is not indexed yet |

No sources were skipped.

## Extracted statistical methods

| Method | Role | Options reported | Assumptions or diagnostics reported | Where |
|---|---|---|---|---|
| Student's t-test, unpaired and paired | Primary (expression) | Two-tailed, on log2(TPM+1) | None | p4, Fig 1 |
| One-way ANOVA + Tukey | Primary (stage groups) | Normal tissue included as a group | None | p4, Fig 2A–D |
| Kaplan-Meier, log-rank | Primary (OS) | Median split in TCGA and GSE39582; cutoff for KM Plotter not stated | None | p2, Figs 2–3, S2 |
| Cox regression, univariable and multivariable | Primary (OS) | T, N, M, perineural invasion, CLDN9 | No PH test, no events count | Fig 3D, Table SII |
| ROC / AUC (`pROC`) | Secondary | Tumour vs normal | DeLong-type CI, method not stated | Fig 3C |
| Nomogram (`rms`), calibration, C-index | Secondary | 1, 3, 5 years | C-index announced, never reported | Fig 4 |
| Time-dependent ROC (`timeROC`) | Secondary | 1, 3, 5 years | No CIs | Fig 4B |
| Spearman correlation | Secondary | ssGSEA, TISIDB, methylation, co-expression | No multiplicity correction stated | Figs 8–9, S3, S6 |
| MethSurv survival analysis | Secondary | "Optimal cutoff" per CpG | None | Fig S4 |
| GSEA, GO/KEGG | Exploratory | FDR < 0.25; logFC > 2 and adjusted p < 0.05 | — | Figs 7, S5, Table SIII |
| DSigDB enrichment (`enrichR`) | Exploratory | Query gene: CLDN9 | — | Table SIV |
| Chi-square (not named in the article) | Descriptive | High vs low CLDN9 | — | Table SI |

## Independent verification

**Reported arithmetic.** All nine HR, CI and p-value sets are internally consistent. The five Table SI p-values are reproduced by chi-square tests on the published counts.

**TCGA-COAD reproduction.** We used cBioPortal GDC TPM values: 434 patients with follow-up and 95 deaths. This is not the authors' exact file, which had 477 patients, so small differences are expected.

| Model for CLDN9 high vs low | Article | Our reproduction |
|---|---|---|
| Univariable | 1.57 (1.06–2.32), p = 0.025 | 1.47 (0.98–2.20), p = 0.066; n = 434, 95 deaths |
| Article's multivariable model (T, N, M, perineural invasion) | 2.94 (1.22–7.12), p = 0.017 | 2.54 (1.05–6.15), p = 0.039; **n = 139, 25 deaths** |
| Same 139 patients, unadjusted | not reported | 2.70 (1.14–6.42), p = 0.024 |
| Without perineural invasion (T, N, M) | not reported | **1.30 (0.82–2.04), p = 0.26**; n = 381, 79 deaths |
| T, N, M, age, sex | not reported | 1.22 (0.77–1.93), p = 0.40 |

The rise from 1.57 to 2.94 is therefore not an effect of adjustment. The same patients give 2.70 with no adjustment at all. It reflects *which patients* had perineural invasion recorded.

**Time-dependent AUC at 1, 3 and 5 years**

| Predictor | 1 y | 3 y | 5 y |
|---|:-:|:-:|:-:|
| Article, labelled as the nomogram | 0.582 | 0.591 | 0.537 |
| CLDN9 alone (ours) | 0.584 | 0.570 | 0.532 |
| T + N + M (ours) | 0.783 | 0.785 | 0.714 |
| T + N + M + CLDN9 (ours) | 0.789 | 0.792 | 0.720 |

The legend in Fig 4B also reads "CLDN9". Adding CLDN9 to T, N and M moves the apparent C-index only from 0.749 to 0.754.

**GSE39582** (573 patients, 190 deaths; the article used 556)

| Model | Result |
|---|---|
| Median split, univariable | HR 1.05 (0.79–1.40), log-rank p = 0.72 |
| Continuous, univariable | HR 1.35 (0.90–2.03), p = 0.15 |
| Median split + age, sex, stage | HR 0.98 (0.74–1.31), p = 0.91 |

The article gives log-rank p = 0.600 but Cox p = 0.287 for what reads as one comparison. Our results suggest why: the Kaplan-Meier plot uses the median split, and the Cox HR of 1.25 is probably per unit of *continuous* expression. The article does not say so.

**Mismatch repair status is an unmeasured confounder.** In TCGA, median CLDN9 was 0.67 TPM in MSI-high tumours and 2.35 in the rest (p = 3 × 10⁻¹¹). MSI-high and mucinous tumours are therefore concentrated in the low-CLDN9 group. MSI affects prognosis and immune infiltration, yet the article never mentions it.

**Best-cutoff searches.** Choosing the best of 11 cutoffs gave p < 0.05 in 23% of 500 permuted datasets with no true association.

## Text that disagrees with the article's own results

| # | The text says | The figure or table shows |
|---|---|---|
| D1 | High CLDN9 is associated "with worse OS in adenocarcinoma cases" (p5) | Fig 2E: HR 1.52 (0.98–2.35), **p = 0.062** |
| D2 | In tumours with lymphatic invasion, CLDN9 "was associated with worse survival outcomes (P<0.001)" (p5) | Fig 2F: with invasion, **HR 0.98, p = 0.948**. The association is in tumours *without* invasion (HR 2.46, p = 0.007). P < 0.001 belongs to the expression comparison. |
| D3 | Higher methylation at six CpG sites "was associated with improved OS" (p7, and the abstract) | Fig S4: **all six log-rank p-values are non-significant** (0.081, 0.44, 0.23, 0.37, 0.46, 0.12), even at the optimal cutoff |
| D4 | The nomogram has AUCs of 0.582, 0.591 and 0.537 (p7) | Fig 4B is labelled CLDN9, and the values match CLDN9 alone |
| D5 | The nomogram uses CLDN9 and factors "including T, N and M" (p7) | Fig 4A also uses perineural invasion and histological type. Histological type is not in the multivariable model. |
| D6 | Correlations are "r² = −0.309" and similar (p8) | A square cannot be negative. Fig 8 shows these are Spearman's rho, so CLDN9 explains 2–12% of rank variance. |
| D7 | Cox analyses covered "sex, age, clinical stage and treatment" (p4) | Table SII contains none of these for TCGA |
| D8 | CLDN9 was the query gene for chemical enrichment (p3) | Table SIV reports odds ratios of 1.6–1.7. A one-gene query cannot produce these, so an undisclosed gene list was probably used. |
| D9 | GO, KEGG and GSEA "indicated a potential role of CLDN9 in immune responses" (p8) | No KEGG result is shown, and no reported GO or GSEA term is an immune pathway |
| D10 | GSEA significance required NES > 1 (p2) | Table SIII: four of six pathways have negative NES (about −1.7). The direction is never discussed. |

## Critical evaluation

**Overall rating: ❌ major concerns.** The expression finding is credible and replicated in two further datasets. The prognostic, methylation and nomogram claims are not supported by the data shown. The authors do state in the Results and Discussion that GSE39582 did not reach significance. The abstract, however, calls it "a similar trend", and the title says "predicts".

| Aspect | Assessment | Evidence | Recommendation |
|---|:-:|---|---|
| Design–method alignment | 🟡 | Student's t-test despite very unequal spread (Fig 1B). Tumour vs normal AUC called "diagnostic". | Use Welch or Wilcoxon tests. Describe the AUC as tissue discrimination, not diagnosis. |
| Assumptions and diagnostics | 🔴 | No PH, normality or variance checks. Curves cross in Fig S2A. | Report Schoenfeld tests and plots. |
| Sample size and power | 🔴 | Deaths never reported. About 3.6 events per coefficient in our reproduction. | Report events for every model and limit covariates to match. |
| Multiplicity | 🔴 | 33 cancers, 24 cell types, 14 CpGs and dozens of immune genes, with no stated correction. Optimal cutoffs in MethSurv. | Apply FDR within each family. Report cutoff-adjusted p-values. |
| Model specification and confounding | 🔴 | No age, sex or MSI in TCGA. CLDN9 split at the median. | Model CLDN9 as continuous, adjusted for age, sex, stage and MSI. |
| Missing data | 🔴 | 62% missing perineural invasion, dropped without comment | State the N for each model, and use multiple imputation or omit the covariate. |
| Effect sizes and CIs | 🟡 | HRs have CIs. Methylation HRs and time-dependent AUCs do not. Rho is labelled r². | Add CIs and correct the notation. |
| Validation and calibration | 🟡 | An external cohort was tested and its null result disclosed. The nomogram itself was not validated, and the C-index is missing. | Report optimism-corrected C-index and the gain over T, N, M. |
| Reproducibility | 🟡 | Public data, versions listed. But two versions of `survival` (3.2-10 and 3.4.0) are cited, no code is shared, and the KM Plotter cutoff is missing. | Share code and sample lists. |

| Aspect | Score (0–2) | Badge |
|---|:-:|:-:|
| Design–method alignment | 1 | 🟡 |
| Assumptions and diagnostics | 0 | 🔴 |
| Sample size and power | 0 | 🔴 |
| Multiplicity control | 0 | 🔴 |
| Model specification and confounding | 0 | 🔴 |
| Missing data handling | 0 | 🔴 |
| Effect sizes and CIs | 1 | 🟡 |
| Validation and calibration | 1 | 🟡 |
| Reproducibility | 1 | 🟡 |
| **Total** | **4/18** | 🔴 Weak |

**Further points**

- **KM Plotter is not independent evidence.** Its colon database includes GSE39582 (Győrffy and colleagues, PMC5111107 and PMC11066458), the same cohort that shows no effect here. The 462/599 split also shows that the cutoff was not the median.
- **Stage association is partial.** Among tumours, Fig 2 marks differences for stage I or II vs IV and for N0 vs N2, but none between T stages or between M0 and M1. Most of the starred comparisons are against normal tissue. Our data agree: rho = 0.17 with stage and 0.03 with T.
- **Subgroup difference.** CLDN9 appears prognostic only without lymphatic invasion. The interaction p is 0.037 from the published HRs and 0.062 in our data. That is hypothesis-generating at most.
- **Immune correlations** come from bulk tissue. Tumour purity and MSI could explain them.
- **Cell experiments.** There is one cell line, about 1000-fold overexpression, no knockdown and no protein confirmation. RKO is an MSI-high line, the group in which TCGA CLDN9 is lowest. Faster proliferation could also explain part of the 48-hour migration and invasion results.

**What the authors could fairly claim:** CLDN9 mRNA is raised in COAD and weakly related to stage. Its prognostic value is unproven and, if present, small beyond TNM.

## ClinicoPath coverage matrix

Coverage counts shipped analyses only. Drafts are named where relevant.

| Article method | Jamovi analysis | Coverage | Notes |
|---|---|:-:|---|
| Two-group and multi-group comparison | `jjbetweenstats` | ✅ | Welch by default; non-parametric option |
| Paired comparison | `jjwithinstats` | ✅ | |
| Kaplan-Meier, log-rank | `survival` | ✅ | |
| Cutoff for a continuous marker | `survivalcont` | ✅ | Reports a search-adjusted p and warns against the naive one |
| Multivariable Cox | `multisurvival` | 🟡 | Warns about low events per variable and counts excluded rows. **Fails if a covariate is named `N`** (see roadmap 1). |
| Subgroup interaction | `multisurvival` (`interactions`) | ✅ | |
| Nomogram | `multisurvival` (`showNomogram`) | ✅ | |
| Time-dependent AUC, Brier, corrected C-index | `multisurvival` | ✅ | AUC without CIs |
| Calibration curve | `survival` (`calibration_curves`) | 🟡 | Not available for the `multisurvival` nomogram model |
| Value added by a marker | `multisurvival` (`compare_models`) | 🟡 | Likelihood-ratio test and AIC, but no change in C-index |
| ROC / AUC | `enhancedROC`, `psychopdaROC` | ✅ | |
| Spearman correlation with adjustment | `jjcorrmat`, `jjscatterstats` | ✅ | |
| Chi-square table | `crosstable` | ✅ | |
| Trend across ordered stage | `jjcorrmat` (Spearman) | 🟡 | Jonckheere–Terpstra exists only in unshipped analyses |
| Multiple imputation | `missingdata`, `advancedimputation` | ❌ | Drafts only |
| Differential expression, GSEA, ssGSEA, MethSurv, DSigDB | none | ❌ | Genomics pipelines, outside the module's scope |

**What a jamovi user would have seen.** We ran the article's model in `multisurvival`. It reported 139 patients, 25 events, 3.6 events per variable, and 295 excluded rows (70 of them deaths). Its univariable column uses the same 139 patients, so the misleading 1.57 vs 2.94 comparison could not arise.

## Gap analysis and roadmap

### 1. Bug: `multisurvival` loses its HR table when a covariate is named `N` (high impact, low effort)

- **Symptom.** The "Model Estimates" table is empty, with the note `'sum' not meaningful for factors`. The rest of the output still appears, including "1 out of 5 factors showed statistically significant associations".
- **Cause.** `janitor::clean_names()` turns `N` into `n`. `finalfit::summary_factorlist()` (finalfit 1.1.0) uses `n` as a working column. Renaming the covariate to `pN` fixes it.
- **Scope.** `N` and `Value` were confirmed to fail in `multisurvival`; `T` works. In finalfit itself, factors named `n`, `t`, `value`, `prop`, `grand_total`, `row_total`, `label` or `all` all fail. A sweep of 28 names found errors only, never wrong numbers.
- **Affected.** The umbrella file is identical to the one in jsurvival, so the shipped module has the bug.

`R/multisurvival.b.R`, `.cleanNames()`: extend the existing `reserved` vector.

```r
reserved <- c("row_names", "mytime", "myoutcome", "fgid",
              "fgstart", "fgstop", "fgstatus", "fgwt",
              # working columns inside finalfit::summary_factorlist()
              "n", "t", "value", "prop", "grand_total", "row_total", "label", "all",
              "if", "else", ...)   # rest unchanged
```

No yaml change is needed. Check the other callers of `finalfit()` and `summary_factorlist()` for the same problem: `survivalcont`, `oddsratio`, `crosstable`.

### 2. Name the covariate that costs the most patients (high impact, low effort)

The exclusion notice gives a total but not the cause. In this example, perineural invasion alone accounts for most of the loss. In `R/multisurvival.b.R`, before `jmvcore::naOmit()`:

```r
n_missing_by_cov <- colSums(is.na(cleanData[, model_cols, drop = FALSE]))
```

Then add one sentence to the existing notice, such as "PNI is missing in {n} rows; without it the model would use {m} patients." No new option or table is needed.

### 3. Show the change in C-index per covariate (medium impact, low effort)

Add one number column, `delta_c`, to the "Covariate Contribution" table in `jamovi/multisurvival.r.yaml`. Fill it with the full-model C-index minus the C-index without that covariate, using `survival::concordance()`. Here it would have shown a gain of only about 0.005 over T, N and M.

### Not recommended

- **Genomics functions** (GSEA, ssGSEA, MethSurv). Mature tools exist, and jamovi is a poor fit for expression matrices.
- **A separate Jonckheere–Terpstra analysis.** Spearman's rho on ordered stage answers the same question.

## Test plan

- **Item 1.** Regression test: fit `multisurvival` with a factor named `N`, then `Value`. Every HR must equal the fit with the covariate renamed `pN`, and the table must keep the label `N`.
- **Item 2.** Use data in which one covariate is 60% missing. The notice must name it and give the correct N without it.
- **Item 3.** `delta_c` must equal the difference between two direct `coxph` concordance values.
- **Edge cases.** Both `N` and `n` in one dataset; a numeric covariate named `n`; a covariate named `N` with interactions.

## Dependencies

None. `finalfit`, `survival` and `jmvcore` are already in use.

## Prioritized backlog

1. Fix the `N` name collision in `multisurvival`, and check the other callers.
2. Name the covariate that causes the most exclusions.
3. Add the change in C-index to the covariate contribution table.

## Caveats

- Our TCGA data come from cBioPortal, with 434 patients against the article's 477. Perineural and lymphatic invasion come from the older Firehose release. The reproduction shows the *mechanism* clearly, but it is not an exact re-run.
- The univariable TCGA result is borderline in our data (p = 0.066) and significant in the article (p = 0.025).
- The AUC mislabelling (D4), the continuous coding in GSE39582 and the undisclosed gene list (D8) are inferences from the numbers. Only the authors can confirm them.
- MSI status uses a MANTIS score above 0.4 from the PanCancer Atlas.
- Brackets and labels in Figs 2, 4 and S4 were read from page images.

## Skills and agents used

- **Skills:** `review-article-stats` only. Text extraction was clean, so the `pdf` and `markitdown` skills were not needed.
- **Agents:** none. This was one article with short supplements.
- **External lookups:** Crossref, PubMed, PMC, cBioPortal and GEO.
