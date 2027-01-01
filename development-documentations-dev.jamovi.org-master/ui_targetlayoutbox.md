<!-- Vendored verbatim from https://github.com/jamovi/dev.jamovi.org/blob/5205396/src/content/docs/reference/ui/targetlayoutbox.md (fetched 2027-01-01; published at https://dev.jamovi.org). -->

---
layout: ../layouts/BaseLayout.astro
title: "TargetLayoutBox"
type: article
description: "Technical reference for the jamovi UI TargetLayoutBox control, used to create drop targets for variables."
---

The `TargetLayoutBox` is a container that acts as a destination for items dragged from a `Supplier` or `VariableSupplier`. It is used to define areas where users drop variables to assign them to analysis options.

## Properties

| Property | Description |
| :--- | :--- |
| `label` | The label displayed above the drop target. |
| `children` | **Required.** The controls within the box, typically a `VariablesListBox` or a [`ListBox`](/ui/listbox). |

## Example

```yaml
- type: TargetLayoutBox
  label: Dependent Variables
  children:
    - type: VariablesListBox
      name: deps
      isTarget: true
```

