<!-- Vendored verbatim from https://github.com/jamovi/dev.jamovi.org/blob/5205396/src/content/docs/reference/ui/supplier.md (fetched 2027-01-01; published at https://dev.jamovi.org). -->

---
layout: ../layouts/BaseLayout.astro
title: "Supplier"
type: article
description: "Technical reference for the jamovi UI Supplier control, used as a source for items like variables or levels."
---

The `Supplier` control is a generic list of items from which the user can select and drag to other controls. It is often used for supplying factors or other non-variable items.

## Properties

| Property | Description |
| :--- | :--- |
| `name` | The name of the supplier. |
| `label` | The title displayed at the top of the supplier. |
| `format` | The [format](/ui/standard-formats) of the items, e.g. `term`. |
| `persistentItems` | (Optional) If `true`, items stay in the supplier after they've been assigned. |
| `children` | **Required.** The controls that items can be moved to, typically one or more [`TargetLayoutBox`](/ui/targetlayoutbox) controls. |

## Example

```yaml
- type: Supplier
  name: modelSupplier
  label: Components
  format: term
  persistentItems: true
  children:
    - type: TargetLayoutBox
      label: Model Terms
      children:
        - type: ListBox
          name: modelTerms
          isTarget: true
          template:
            type: TermLabel
```

> [!IMPORTANT]
> A `Supplier` doesn't fill itself. The example above also needs a `modelSupplier_updated` event handler in the analysis' JavaScript file, which calls `ui.modelSupplier.setValue()`. See [Advanced Customisation](/ui/advanced-customisation#suppliers) for how event handlers work, and jmv's [`anova.js`](https://github.com/jamovi/jmv/blob/main/jamovi/js/anova.js) for a complete example.

