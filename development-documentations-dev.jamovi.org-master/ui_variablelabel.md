<!-- Vendored verbatim from https://github.com/jamovi/dev.jamovi.org/blob/5205396/src/content/docs/reference/ui/variablelabel.md (fetched 2027-01-01; published at https://dev.jamovi.org). -->

---
layout: ../layouts/BaseLayout.astro
title: "VariableLabel"
type: article
description: "Technical reference for the jamovi UI VariableLabel control, used for displaying variable names with their respective icons."
output: html_document
---
The `VariableLabel` control displays a single variable, along with its icon. It's typically used as the `template` of a [`ListBox`](/ui/listbox), where it provides the visual representation of each "dropped" variable.

## Properties

| Property | Description |
| :--- | :--- |
| `name` | The name of the option it binds to. Not needed when used as a `template`. |
| `label` | (Optional) The title of the variable (usually automatically handled). |

## Example

```yaml
- type: ListBox
  name: deps
  isTarget: true
  template:
    type: VariableLabel
```

