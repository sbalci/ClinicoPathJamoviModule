<!-- Vendored verbatim from https://github.com/jamovi/dev.jamovi.org/blob/5205396/src/content/docs/reference/api/notice.md (fetched 2027-01-01; published at https://dev.jamovi.org). -->

---
layout: ../layouts/BaseLayout.astro
title: Notice
description: "Documentation for the Notice results element, used for informational messages, warnings, and errors in jamovi."
type: article
---

The `Notice` element is used to display informational messages, warnings, or errors to the user within the jamovi results panel. They are particularly useful for alerting users to issues with their data, violations of assumptions, or providing additional context about the analysis.

![Jamovi screenshot](@assets/reference/api/notices-example-1.png)

![Jamovi screenshot](@assets/reference/api/notices-example-2.png)

## Notice Types

The `jmvcore::NoticeType` object provides the following constants for specifying the notice type. If you don't specify one, `ERROR` is used:

- `jmvcore::NoticeType$INFO`: Blue background, informational icon.
- `jmvcore::NoticeType$WARNING`: Yellow background, warning icon.
- `jmvcore::NoticeType$STRONG_WARNING`: Orange background, strong warning icon.
- `jmvcore::NoticeType$ERROR`: Red background, error icon.

## Methods

### setContent(content)

sets the message of the notice.

### set(type, content)

sets both the type and the message of the notice.

## Example

Notices aren't defined in the `.r.yaml` file. Instead, you create them in R when they're needed, and insert them into the results:

```r
if (violation) {
    notice <- jmvcore::Notice$new(
        options=self$options,
        name='violationNotice',
        type=jmvcore::NoticeType$STRONG_WARNING
    )
    notice$setContent("Assumption of normality was violated.")
    self$results$insert(1, notice)
}
```

`insert()` places the notice at the given position, so `1` places it at the top of the results. Each notice needs a unique `name`.
