<!-- Vendored verbatim from https://github.com/jamovi/dev.jamovi.org/blob/5205396/src/content/docs/reference/ui/variablesupplier.md (fetched 2027-01-01; published at https://dev.jamovi.org). -->

---
layout: ../layouts/BaseLayout.astro
title: "VariableSupplier"
type: article
description: "Technical reference for the jamovi UI VariableSupplier control, the primary source for variables in an analysis UI."
---

The `VariableSupplier` is a foundational component of the jamovi UI. It represents the sidebar on the left of the analysis options that lists all the variables available in the current dataset.

## Properties

| Property | Description |
| :--- | :--- |
| `name` | (Optional) The name of the supplier. |
| `suggested` | (Optional) The measure types that should be highlighted: `continuous`, `ordinal`, and `nominal`. |
| `permitted` | (Optional) The data types allowed to be dragged from here: `numeric`, `factor`, and `id`. |
| `persistentItems` | (Optional) If `true`, variables stay in the supplier after they've been assigned. |
| `children` | **Required.** The controls that variables can be moved to, typically one or more [`TargetLayoutBox`](/ui/targetlayoutbox) controls. |

`suggested` and `permitted` only affect how variables are listed in the supplier. The types an option accepts are set on the option itself, in the `.a.yaml` file (see [Variable](/api/option-variable)).

## Example

```yaml
- type: VariableSupplier
  persistentItems: false
  children:
    - type: TargetLayoutBox
      label: Dependent Variables
      children:
        - type: VariablesListBox
          name: deps
          isTarget: true
```

