# Statistical review: Wang et al. 2026, occult biliary tract carcinoma in PSC explants

Reviewed 2027-01-02 with `/review-article-stats`. Source: the journal pre-proof PDF (27 pages, 5 tables, 3 figures). The checks are in [wang-2026-occult-btc-psc-checks.R](wang-2026-occult-btc-psc-checks.R).

## Bottom line

**The article supports one of its two main claims.**

- **Supported: occult biliary tract carcinoma (BTC) is more common in PSC explants than in hepatocellular explants.** The figures are 14/274 (5.1%, 95% CI 2.8–8.4) against 12/3629 (0.33%, 0.17–0.58), an odds ratio of about 16 (6.9–39).
- **Not established: detection "is dependent on sampling", as the title says.** This rests on a correlation across five hospitals. "rho = 1.0, p < 0.05" is arithmetically correct, but:
  1. The five hospital rates do not differ detectably from each other (Fisher p = 0.57).
  2. A trend test that uses the patient counts is not significant (OR 1.54 per doubling of sections, 0.91–2.68, p = 0.11).
  3. At four of the five hospitals, sampling was measured only in the patients who turned out to have cancer.
  4. The hospital with the most sections (mean 18.5) found no perihilar cancer.

Thorough sampling of the hilum may still be good practice. This study does not show how much it adds.

## Article summary

- **Design.** Retrospective, explant-based. A single-centre cohort (Utah, 2006–2023) and a five-centre cohort (2005–2025) that includes Utah.
- **Patients.** Utah: 45 PSC and 384 hepatocellular. Five centres: 274 PSC and 3629 hepatocellular. One centre (Montefiore) contributed no controls.
- **Endpoint.** BTC found in the explant without a pre-transplant diagnosis.
- **Key analyses.** Group comparisons, adjusted liver weight, hospital-level correlation between mean hilar sections and occult BTC rate, and survival of the 14 cases.

## Citation

| Field | Value |
|---|---|
| Title | Detection of Occult Biliary Tract Carcinoma in Primary Sclerosing Cholangitis is Dependent on Sampling |
| Authors | Wang CH, Du W, Johnson E, Law T, Ying J, Nelson J, Gilcrease GW III, Baker M, Cizman Z, Bellizzi AM, Bhalla A, Tondon R, Wen KW, Evason KJ |
| Journal | Human Pathology |
| Year / Volume / Issue / Article | 2026 / TODO / TODO / 106341 (pre-proof, online 28 December 2026) |
| DOI | [10.1016/j.humpath.2026.106341](https://doi.org/10.1016/j.humpath.2026.106341) (confirmed in Crossref) |
| PMID | 43250877 (PubMed) |
| Publisher / ISSN | Elsevier / 0046-8177 |
| BibTeX | [wang-2026-occult-btc-psc.bib](wang-2026-occult-btc-psc.bib) |
| Retraction status | No correction or retraction in Crossref or PubMed on 2027-01-02 |

No sources were skipped. The ScienceDirect page was not opened, because the PDF is the same article.

## Extracted statistical methods

| Method | Role | Options reported | Diagnostics reported | Where |
|---|---|---|---|---|
| Fisher's exact test | Primary (occult BTC, PSC vs control) | None | None | p6, p8–9, Table 1 |
| Spearman correlation, 5 hospitals | Primary (sampling claim) | Repeated after two exclusions | None | p7, p9–10, Fig 3 |
| Wilcoxon rank-sum | Secondary (age, liver size) | The text also names Student's t-test; no table uses it | None | Tables 1–3 |
| Linear regression | Secondary (liver weight) | Adjusted for age, sex, height; alpha 0.01 for this test only | None | p6–7 |
| Mean and median survival | Descriptive | Method not stated | None | p7–9, Table 4 |

## Independent verification

### What reproduces

- **Fisher tests.** Six of the seven reported p-values that can be rebuilt from counts match. The seventh (Utah occult BTC) is a rounding-level difference; see D2.
- **Case tables.** Counts for cytology, biopsy, imaging, CA19-9, CEA, mass lesions, treatment and deaths all match Tables 4 and 5.
- **Median survival.** 30 months is the Kaplan-Meier median (95% CI 19–168). The article gives neither the method nor the interval.

### Figure 3, rebuilt

We measured the five points in the embedded figure. Each rate fits only one denominator, and the total comes to exactly 274 patients and 14 cancers. Site letters are ours, and the case assignment is inferred.

| Site | Cases in Table 4 | Occult BTC | Rate (95% CI) | Mean hilar sections |
|:-:|:-:|:-:|---|:-:|
| E | none | 0/21 | 0.0% (0.0–16.1) | 1 |
| C | 9–12 | 4/102 | 3.9% (1.1–9.7) | 2.75 |
| A (Utah) | 1–3 | 3/64 | 4.7% (1.0–13.1) | 6.3 |
| B | 4–8 | 5/63 | 7.9% (2.6–17.6) | 8.0 |
| D | 13–14 | 2/24 | 8.3% (1.0–27.0) | 18.5 |

All five intervals overlap widely. The highest-sampling hospital rests on two cancers.

### Tests of the sampling claim

| Question | Result |
|---|---|
| Spearman, 5 hospitals, exact | rho = 1, p = 0.017 (the smallest p possible with 5 points) |
| Do the hospital rates differ? | Fisher p = 0.57 |
| Trend using patient counts, per extra section | OR 1.07 (0.96–1.17), p = 0.21 |
| Trend, per doubling of sections | OR 1.54 (0.91–2.68), p = 0.11 |
| Same, without the zero-cancer hospital | OR 1.39 (0.76–2.54), p = 0.28 |
| One cancer fewer at site D | rho falls from 1.0 to 0.7 |
| Repeat the study with the Figure 3 rates as the truth | rho = 1 in only 18% of repeats |
| **Perihilar cancers only** (0, 1, 1, 3, 0 cases) | **rho = 0.21, p = 0.73** |

The rank test sees only the order of five numbers. It ignores that each rate comes from 0 to 5 cancers.

**The two sensitivity analyses add little.** Both reproduce rho = 1 in our reconstruction. After removing cases with a mass or enlarged node, the order of sites A and B depends on 2/64 (3.13%) against 2/63 (3.17%).

## Critical evaluation

**Overall rating: ❌ major concerns for the title claim.** The PSC-vs-control comparison is sound in direction and size.

### Main concerns

1. **Sampling was measured in the wrong patients.** At the four hospitals with cancers, "mean hilar sections" is the mean of 2 to 5 cancer cases (p6, p9). At the fifth it is the mean of all PSC patients. Hilar sampling is therefore unreported for the other 239 PSC explants at those four hospitals. A cancer case may get more initial sections because something looked wrong, so the exposure can depend on the outcome.
2. **Hospital-level data cannot show a patient-level effect.** Hospitals also differ in years covered, pre-transplant work-up and referral. Any of these could change the occult rate. Nothing was adjusted for.
3. **Most of these cancers were not hilar.** Only 5 of 14 were perihilar, and only 3 of those had no gross mass. Gallbladder, distal duct, intrahepatic and nodal tumours are not found by adding hilar sections.
4. **There is no evidence for a plateau at 10–15 sections (p11).** No hospital had a mean between 8.0 and 18.5.
5. **The best direct evidence points the other way for carcinoma.** In [Lewis et al. 2010](https://doi.org/10.1097/PAS.0b013e3181bc96f9) (PubMed), 10 extra bile duct cassettes were taken per explant. According to this article, they found no extra cancer in 70 livers (0%, upper limit 5.1%). They did reveal dysplasia, which is a better-supported reason for extra sampling.
6. **The paper's own thesis affects its main comparison.** If detection depends on sampling, controls need comparable sampling, and it is not reported. A 15-fold difference is unlikely to be explained this way entirely.
7. **The "promising" survival with adjuvant treatment (p3) has no support.** There is no comparison group. Eight of the 11 treated patients died. Both patients recorded as untreated were alive at 57 and 197 months.
8. **Means of censored survival times are misleading.** "Over 6 years" (p8) averages 20, 28 and 197 months, and two of those patients were still alive.
9. **The multi-centre cohort is not independent validation.** It contains the Utah cases that prompted the question. Without Utah the PSC rate is 11/210 (5.2%), so the PSC finding does hold up.

### Inconsistencies to correct

| # | The article says | Problem |
|---|---|---|
| D1 | Mean 7.6 hilar sections, range 1–19 (abstract) | Table 5 gives 7.9, range 2–19. The 7.6 matches Figure 3 only if Utah's three cases total 19 sections; Table 5 shows 23. |
| D2 | 3/39 PSC patients had no BTC or HCC before transplant (p8) | 45 − 6 BTC − 1 HCC = 38, unless one patient had both. The reported p = 0.001 also fits 38 (p = 0.0014) better than 39 (p = 0.0015, which rounds to 0.002). |
| D3 | Occult HCC 2.2% vs 5.7% (p8) | The denominators (45 and 384) include patients already known to have HCC. Using 44 and 293 gives 2.3% vs 7.5%, p = 0.33. |
| D4 | Utah occult BTC rate 7.7% (p8) | Figure 3 plots Utah at 4.7%. The years differ, and the denominator apparently does too. |
| D5 | Figure 3 axis "(%)", 0.00–0.10 | These are proportions, not percentages |
| D6 | Liver volume 4221 mL for a 1911 g liver (Table 3) | This implies 0.45 g/mL. It looks like length × width × height, which roughly doubles a real liver volume. The formula is not given. |
| D7 | Adjusted weight difference 480 g, p < 0.01 (p7) | No confidence interval |

### Checklist

| Aspect | Assessment | Evidence | Recommendation |
|---|:-:|---|---|
| Design–method alignment | 🔴 | Patient-level claim from 5 hospital points | Record sections for all 274 PSC explants and model patients |
| Assumptions and diagnostics | 🟡 | Exact and rank tests suit the data. No checks for the regression. | Report residual checks |
| Sample size and power | 🔴 | 14 cancers, 5 points, no justification | State the precision. See the estimate below. |
| Multiplicity | 🟡 | About 20 tests; alpha 0.01 for one of them, unexplained | Name one primary test, label the rest exploratory |
| Model specification and confounding | 🔴 | No adjustment for hospital, year or work-up | Add year and hospital; separate cancer sites |
| Missing data | 🟡 | Unknowns are counted in tables. Bile lakes are missing in 69%. | Say how missing values were handled |
| Effect sizes and CIs | 🔴 | No confidence interval anywhere | Add CIs to rates, odds ratio, weight difference and survival |
| Validation | 🟡 | The five-centre cohort includes the discovery centre | Report the four new centres separately |
| Reproducibility | 🟡 | Good case-level tables. No software named, no site-level counts. | Publish sites, cases, denominators and sections |

| Aspect | Score (0–2) | Badge |
|---|:-:|:-:|
| Design–method alignment | 0 | 🔴 |
| Assumptions and diagnostics | 1 | 🟡 |
| Sample size and power | 0 | 🔴 |
| Multiplicity control | 1 | 🟡 |
| Model specification and confounding | 0 | 🔴 |
| Missing data handling | 1 | 🟡 |
| Effect sizes and CIs | 0 | 🔴 |
| Validation | 1 | 🟡 |
| Reproducibility | 1 | 🟡 |

**Total: 5/18 → 🔴 Weak.** The low score reflects the sampling claim and the reporting, not the PSC-vs-control result.

**Strengths.** Large control group, five centres, slides re-reviewed for the Utah cases, detailed case-level tables, and an important practical question.

### What would answer the question

- **With the existing archive.** Count initial hilar sections for all 274 PSC explants. Fit a logistic model for perihilar cancer with sections, year and hospital.
- **Size needed.** If the observed gradient is real and sections range evenly from 1 to 16, 274 explants give about 50% power and 500 give about 80%. This counts all BTC; perihilar cancers alone would need more.
- **A better design.** Submit the whole hilum, number the cassettes and record the first positive one. Each liver then shows what fewer sections would have missed.

## ClinicoPath coverage

We ran the main analyses through the current working tree, using data rebuilt from the article.

| Article method | Function | Coverage | Result |
|---|---|:-:|---|
| Fisher's exact test | `crosstable` | ✅ | Counts match; switched to Fisher automatically because of low expected counts |
| Odds ratio with CI | `oddsratio` | ✅ | 16.2 (7.4–36.1); also warns about the rare outcome |
| Wilcoxon, median (Q1, Q3) | `crosstable`, `tableone`, `jjbetweenstats` | ✅ | Not run: no patient-level data |
| Spearman correlation | `jjscatterstats`, `jjcorrmat` | ✅ | rho = 1, exact p = 0.017, CI shown as not estimable. Both warn that n = 5 is too small. |
| Patient-level sampling trend | `oddsratio` | ✅ | OR 1.54 per doubling (0.91–2.68), p = 0.12 (Wald) |
| Same, with rare-event correction | `firthregression` (pending, unshipped) | 🟡 | OR 1.51 (0.90–2.62), p = 0.12 |
| Median survival | `survival` | ✅ | 30 months (19–168); hazard ratios withheld because there are fewer than 10 deaths |
| Adjusted linear regression | jamovi core, Linear Regression | ✅ | Not needed in this module |
| Yield per additional section | `pathsampling` (pending, unshipped) | 🟡 | Needs the first positive section for each case, which the article does not report |
| Trend in proportions (Cochran–Armitage) | Only in drafts (`contTables`, `desctools`) | 🟡 | The `oddsratio` route above answers the same question |
| Logistic model with hospital effect | `hierarchicalpathology` (draft) | 🟡 | Five hospitals are too few for a stable random effect |

**To reproduce the review in jamovi:** `crosstable` for the group comparison, `jjscatterstats` for Figure 3, `oddsratio` on patient rows for the trend, then `survival` for the 14 cases.

## Gap analysis and roadmap

**The shipped functions cover every analysis in the article.** There is one small optional addition.

### Optional: trend test for ordered groups in `crosstable`

- **Impact.** Rates across ordered categories (sections, grade, stage) are common in pathology papers.
- **Closest function.** `crosstable`, which tests for any difference but not for a trend.
- **Timing.** `crosstable` has uncommitted changes in the working tree. Wait until they are committed.

`.a.yaml`

```yaml
    - name: trendTest
      title: Trend test for ordered groups (Cochran-Armitage)
      type: Bool
      default: false
```

`.r.yaml`

```yaml
    - name: trendTable
      title: Trend in Proportions
      type: Table
      visible: (trendTest)
      clearWith: [vars, group, excl, trendTest]
      columns:
        - { name: variable, title: Variable, type: text }
        - { name: statistic, title: "χ²", type: number }
        - { name: df, title: df, type: integer }
        - { name: p, title: p, type: number, format: "zto,pvalue" }
```

`.b.R` (only when the group is ordered and the variable has two levels)

```r
tab <- table(data[[group]], data[[var]])
res <- stats::prop.trend.test(tab[, 2], rowSums(tab))
```

`.u.yaml`

```yaml
- type: CheckBox
  name: trendTest
```

**Dependencies:** none. `stats` is enough.

## Test plan

- **Reference values.** Site counts 0/21, 4/102, 3/64, 5/63, 2/24 with equally spaced scores give p = 0.1001. With log2(sections) as scores, p = 0.1139.
- **Edge cases.** An unordered group, a variable with three levels, an empty group and a zero-event group must each give a clear message or a valid result.

## Prioritized backlog

1. Optional trend test in `crosstable` (low effort, medium value).
2. Use this article as a worked example for `pathsampling` when it is prepared for release. It shows why the first positive section must be recorded.

## Caveats

- Site membership is inferred from Table 5 means and Figure 3. It reproduces all three reported correlations, the 274 total and the 7.6 mean, but only the authors can confirm it. The perihilar-only result depends on it.
- We do not know whether the 274 PSC patients include those with a BTC diagnosis before transplant. If they do, the true occult rate is higher than 5.1%.
- A non-significant trend is not evidence that sampling has no effect. Fourteen cancers are too few to tell.
- This is a pre-proof. Some of these errors may be corrected in the final version.

## Skills and agents used

- **Skills:** `review-article-stats` only. Text extraction was clean, and the figures were read from page images.
- **Agents:** none. This was one article with simple methods.
- **External lookups:** Crossref and PubMed.
