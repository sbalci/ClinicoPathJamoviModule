<!-- Vendored verbatim from https://github.com/jamovi/dev.jamovi.org/blob/5205396/src/content/docs/reference/ui/textbox.md (fetched 2027-01-01; published at https://dev.jamovi.org). -->

---
layout: ../layouts/BaseLayout.astro
title: "TextBox"
type: article
description: "Technical reference for the jamovi UI TextBox control, used for entering text, numbers, and other formatted data."
---

**Inherits from [`OptionControl`](/ui/optioncontrol)**

A textbox allows for the displaying and editing of the value of an option in text form.

## Properties

In addition to any inherited properties, a `TextBox` supports:

Property      | Description                               | Form
------------- | ------------------------------------------| --------------------
`format` | **Required.** Sets the format definition that the `TextBox` should use to perform string manipulations with, e.g. `number` or `string`. | Name of a [standard format](/ui/standard-formats)<br />or a [custom format](/ui/custom-format) include
`suffix`  | Sets the text to be placed to the right of the textbox.  | string
`alignText`  | Set the horizontal alignment of the text within the `TextBox`. | enum: left, center, right
`borderless`  | Toggles whether the control has a visible border or not. This is mainly used when a `TextBox` is add to the `template` of a `ListBox`. | bool

## Supported Option Types ##

- `String`
- `Integer`
- `Number`
- Any format that has both toString() and parsing capabilities.

## Example

```yaml
  - type: CheckBox
    name: logOdds
    children:
      - type: TextBox
        name: ciWidth
        suffix: '%'
        format: number
        enable: (logOdds)

```

The above example adds a `TextBox` as a child control to a `CheckBox`.

