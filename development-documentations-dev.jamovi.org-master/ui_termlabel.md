<!-- Vendored verbatim from https://github.com/jamovi/dev.jamovi.org/blob/5205396/src/content/docs/reference/ui/termlabel.md (fetched 2027-01-01; published at https://dev.jamovi.org). -->

---
layout: ../layouts/BaseLayout.astro
title: "TermLabel"
type: article
description: "Technical reference for the jamovi UI TermLabel control, specifically designed for displaying interaction terms."
output: html_document
---
The `TermLabel` control displays a model term, including interactions (e.g., `A * B`). It's typically used as the `template` of a [`ListBox`](/ui/listbox), in analyses with complex models like ANOVA or Regression.

## Properties

| Property | Description |
| :--- | :--- |
| `name` | The name of the option it binds to. Not needed when used as a `template`. |

## Example

```yaml
- type: ListBox
  name: modelTerms
  isTarget: true
  template:
    type: TermLabel
```

