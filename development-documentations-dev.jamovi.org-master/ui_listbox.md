<!-- Vendored verbatim from https://github.com/jamovi/dev.jamovi.org/blob/5205396/src/content/docs/reference/ui/listbox.md (fetched 2027-01-01; published at https://dev.jamovi.org). -->

---
layout: ../layouts/BaseLayout.astro
title: "ListBox"
type: article
description: "Technical reference for the jamovi UI ListBox control, used for managing lists of items such as variables or terms."
output: html_document
---

**Inherits from [`OptionControl`](/ui/optioncontrol)**

The `ListBox` control displays the value of an option as a list of items that the user can interact with. You describe what each item looks like by providing either a `template` or `columns`.

> [!TIP]
> For `Variable`, `Variables`, and `Pairs` options, you'll usually want a `VariablesListBox` instead. It's a `ListBox` designed for dragging variables into, and for `Variable` and `Variables` options it doesn't need a `template`. See [Advanced UI Design](/ui/advanced-design) for examples.

## Properties

In addition to any inherited properties, a `ListBox` supports:

| Property | Description |
| :--- | :--- |
| `name` | The name of the option to display, as defined in the `.a.yaml` file. |
| `template` | The control used to display each item. This can be a single control, e.g. a [`TermLabel`](/ui/termlabel), or a [`LayoutBox`](/ui/layoutbox) containing several controls. |
| `columns` | An array of columns, used to display the values that make up each item side by side. Each column requires a `name` and a `template`, and can have a `label`. |
| `isTarget` | (Optional) If `true`, items can be dragged into the list from a supplier. |
| `valueFilter` | (Optional) Set to `unique` to prevent the same item from being added more than once. Defaults to `none`. |
| `maxItemCount` | (Optional) The maximum number of items the list accepts. |
| `showColumnHeaders` | (Optional) If `true`, the column labels are displayed above the list. |
| `addButton` | (Optional) The text of a button that lets the user add items to the list. |
| `height` | (Optional) The height of the list: `smallest`, `small`, `normal`, `large`, `largest`, or `auto`. |

Either `template` or `columns` is required. Without one of them, the module won't compile.

## Supported Option Types

- `Terms`
- `Array`
- `Variable` (with `maxItemCount: 1`), `Variables`, and `Pairs`, although a `VariablesListBox` is usually the better choice for these

## Examples

### A list of single values

The following displays a `Terms` option, with each term shown using a `TermLabel`. To let the user drag terms into it, place it inside a [`TargetLayoutBox`](/ui/targetlayoutbox) within a [`Supplier`](/ui/supplier):

```yaml
- type: ListBox
  name: modelTerms
  valueFilter: unique
  isTarget: true
  template:
    type: TermLabel
```

### A list with several columns

The following displays the `contrasts` option from the [Group option](/api/option-group) page: an `Array` where each item consists of a variable (`var`) and a contrast type (`type`). The column names match the names of the group's elements:

```yaml
- type: ListBox
  name: contrasts
  columns:
    - name: var
      selectable: false
      template:
        type: VariableLabel
    - name: type
      selectable: false
      template:
        type: ComboBox
```

The user can't add rows to this list. Instead, you add one for each variable from JavaScript, by calling `ui.contrasts.setValue()` when the variables change. See [Advanced Customisation](/ui/advanced-customisation) for how to respond to such changes, and jmv's [`anova.js`](https://github.com/jamovi/jmv/blob/main/jamovi/js/anova.js) for a complete example.
