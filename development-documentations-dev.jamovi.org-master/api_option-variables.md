<!-- Vendored verbatim from https://github.com/jamovi/dev.jamovi.org/blob/5205396/src/content/docs/reference/api/option-variables.md (fetched 2027-01-01; published at https://dev.jamovi.org). -->

---
layout: ../layouts/BaseLayout.astro
title: Variables Option
description: "Reference for the Variables option, used for multiple column selection from the jamovi dataset."
type: article
---

The `Variables` option allows the user to select multiple variables (columns) from the dataset.

## Description

In the jamovi UI, a `Variables` option is represented as a **Target Drop Box** that accepts multiple items. Users can drag several variables into this slot. It is ideal for multivariate analyses, repeated measures, or specifying multiple covariates.

## YAML Properties

| Property | Type | Description |
|----------|------|-------------|
| `name` | string | The unique name of the option. |
| `type` | string | Must be `Variables`. |
| `title` | string | The label displayed in the UI. |
| `suggested` | array | The measure types the option is intended for: `continuous`, `ordinal`, `nominal`, and/or `id`. A hint for the user; other types can still be assigned. |
| `permitted` | array | The data types the option accepts: `numeric`, `factor`, and/or `id`. Defaults to `[numeric, factor]`. |
| `rejectInf` | boolean | If `true`, errors on infinite values. Defaults to `true`. |

## R Implementation

In R, a `Variables` option is represented as a **character vector**. If no variables are assigned, it is `NULL`, so use `length(self$options$name) == 0` to check for this.

## Examples

### 1. Define in YAML

```yaml
- name: deps
  type: Variables
  title: Dependent Variables
  suggested:
    - continuous
  permitted:
    - numeric
```

### 2. Implementation in R

Access the list of variables using `self$options$name`:

```r
depNames <- self$options$deps

for (depName in depNames) {
    # Perform analysis for each variable
}
```
