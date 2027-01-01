<!-- Vendored verbatim from https://github.com/jamovi/dev.jamovi.org/blob/5205396/src/content/docs/reference/ui/label.md (fetched 2027-01-01; published at https://dev.jamovi.org). -->

---
layout: ../layouts/BaseLayout.astro
title: "Label"
type: article
description: "Technical reference for the jamovi UI Label control, used for displaying static text or read-only option values."
---

A `Label` is a simple control that displays text. It can take two inheritance forms depending on how it is setup. The first is a *static label* and the second is an *option label*.

## Option Label
**Inherits from [`OptionControl`](/ui/optioncontrol), [`ParentControl`](/ui/parentcontrol)**

A `Label` is by default an *option label* unless the `label` property is defined. An option `Label` will populate its display using the underlying option to which it has been assigned. For further information about option binding see [`OptionControl`](/ui/optioncontrol).

### Properties

When bound to an option, there are no `Label` specific properties. All behavior can be achieved using the inherited properties of [`OptionControl`](/ui/optioncontrol) and [`ParentControl`](/ui/parentcontrol).

-------------

## Static Label
**Inherits from [`BaseControl`](/ui/basecontrol), [`ParentControl`](/ui/parentcontrol)**

A static `Label` is created when the `label` property of the control is defined. In this form the `Label` control acts like any old label.

### Properties

In addition to any inherited properties, a `Label` supports:

Property      | Description                               | Form                 |
------------- | ------------------------------------------| -------------------- |
`label`  | Sets the text to be displayed by the control. | string

### Example

```yaml
- type: Label
  label: Percentile Values
  children:
    - type: CheckBox
      name: quart
```




----------------------------------------

