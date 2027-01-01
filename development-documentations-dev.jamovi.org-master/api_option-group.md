<!-- Vendored verbatim from https://github.com/jamovi/dev.jamovi.org/blob/5205396/src/content/docs/reference/api/option-group.md (fetched 2027-01-01; published at https://dev.jamovi.org). -->

---
layout: ../layouts/BaseLayout.astro
title: Group Option
description: "Documentation for the Group option, used to combine several values into a single analysis option."
type: article
---

The `Group` option combines several values into a single option. Each value is defined as an *element*, with a name and type of its own.

## Description

A `Group` is mostly used as the `template` of an `Array` option (not to be confused with the [Array results element](/api/array)), where each item in the array consists of several values. For example, each item might pair a variable with the contrast to use for it.

> [!NOTE]
> A `Group` option describes the structure of a *value*. It doesn't affect how options are arranged in the UI. To place options together under a heading, use a [Label](/ui/label), [LayoutBox](/ui/layoutbox) or [CollapseBox](/ui/collapsebox) in your `.u.yaml` file. It's also different from the [Group results element](/api/group), which organizes your output.

## YAML Properties

| Property | Type | Description |
|----------|------|-------------|
| `name` | string | The unique name of the option. Not needed when used as a `template`. |
| `type` | string | Must be `Group`. |
| `elements` | array | A list of option definitions that make up the group. Each requires a `name` and a `type`. |

## R Implementation

In R, a `Group` option is represented as a **named list**, with one entry per element. The elements aren't available at the top level of `self$options`; they're accessed through the group.

## Examples

### 1. Define in YAML

The following defines an array, where each item consists of a variable (`var`) and a contrast type (`type`):

```yaml
- name: contrasts
  title: Contrasts
  type: Array
  template:
    type: Group
    elements:
      - name: var
        type: Variable
      - name: type
        type: List
        options:
          - none
          - deviation
          - simple
```

### 2. Implementation in R

Each item in the array is a named list:

```r
for (contrast in self$options$contrasts) {
    if (contrast$type != 'none') {
        # calculate the contrast for the variable contrast$var
    }
}
```
