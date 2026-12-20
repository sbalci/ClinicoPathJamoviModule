<!-- Vendored verbatim from https://github.com/jamovi/dev.jamovi.org/blob/1ccf514/src/content/docs/reference/api/module-icons.md (fetched 2026-12-20; published at https://dev.jamovi.org). -->

---
layout: ../layouts/BaseLayout.astro
title: "Module Icons"
type: article
description: "Reference for module icons: give your jamovi module its own icon in the Analyses or Plots ribbon, using an SVG file and the menuIcons property."
---

Each menu in jamovi's **Analyses** and **Plots** ribbons is a button with an icon. By default, a module's menu gets a generic icon, but your module can supply its own, making it easier for users to spot.

An icon belongs to a **menu group**, not to an individual analysis. The menu group is the `menuGroup` value in your `.a.yaml` files, and each one becomes a button in the ribbon. Most modules have just one, and so need just one icon.

In the **Plots** ribbon, analyses with a `menuGroup` of `More` are placed in an **Other plots** menu. This menu is shared between modules, so it always has the generic icon.

Module icons appear in jamovi 28.21 and newer. Older versions ignore them and show the generic icon, so you don't need to set a minimum jamovi version (`minApp`) in `0000.yaml`.

## Usage

Place the SVG file in an `icons/` directory inside your module's `jamovi/` directory:

```text
SuperAwesome/
├── DESCRIPTION
├── NAMESPACE
├── R/
└── jamovi/
    ├── 0000.yaml
    ├── ttest.a.yaml
    ├── ttest.r.yaml
    └── icons/
        └── superawesome.svg
```

Then add a top-level `menuIcons` property to `jamovi/0000.yaml`. Each entry maps a menu group to its icon file, with the path given relative to the `jamovi/` directory:

```yaml
menuIcons:
  SuperAwesome: icons/superawesome.svg
```

The name on the left must **exactly** match the `menuGroup` in your `.a.yaml` files, including capitalization and spaces. If your analyses appear under more than one menu group, add an entry for each.

When you run `jmvtools::install()`, the output should include a line such as `copied icons/superawesome.svg`.

## Designing an Icon

An SVG is an image described in text, so you can write one in a text editor, or draw one in a program such as [Inkscape](https://inkscape.org/). Follow these guidelines:

- **Canvas:** Use `viewBox="0 0 74 44"`, which sets the size of the drawing area (74 wide × 44 high). The icon is scaled down to fit the ribbon button, so keep the artwork inside the canvas, with a little padding.
- **Style:** Match jamovi's own icons, which use simple, flat shapes with thick outlines (a `stroke-width` of 2–4) and a white fill.
- **Simplicity:** Avoid text and fine detail, which are unreadable at ribbon size.
- **Plain SVG only:** Don't use scripts, embedded PNG or JPEG images, or anything loaded from elsewhere (fonts, stylesheets, or images). External files won't load, so anything that relies on them will be missing.
- **File size:** Remove the extra metadata that drawing programs add, for example by running the file through [SVGOMG](https://jakearchibald.github.io/svgomg/).

jamovi's icons in the **Analyses** ribbon use this palette:

| Color | Hex code | Used for |
| :--- | :--- | :--- |
| Blue | `#6B9DE8` | Shapes |
| Orange | `#E6AC40` | Shapes |
| Grey | `#9F9F9F` | Axes and lines |
| White | `#FFFFFF` | Fills |

The icons in the **Plots** ribbon use a different palette. If your menu appears there (see [Plot Modules](/tutorial/tuts0304-plot-modules)), use these colors instead:

| Color | Hex code | Used for |
| :--- | :--- | :--- |
| Red | `#DE8787` | Outlines and lines |
| Light red | `#E39A9A` | Fills for red shapes |
| Green | `#8FBC8F` | Outlines and lines |
| Light green | `#ABCCAB` | Fills for green shapes |
| White | `#FFFFFF` | Fills for points |

### Example

Two circles on a pair of axes:

```xml
<svg version="1.1" viewBox="0 0 74 44" xmlns="http://www.w3.org/2000/svg">
  <path d="M14 5 V38 H62" stroke="#9F9F9F" stroke-width="2" fill="none"/>
  <g stroke-width="3" fill="#FFFFFF">
    <circle cx="28" cy="26" r="6" stroke="#6B9DE8"/>
    <circle cx="48" cy="15" r="8" stroke="#E6AC40"/>
  </g>
</svg>
```

## Troubleshooting

| Problem | Likely cause |
| :--- | :--- |
| The build stops with a `menuIcons` error | The file is missing, isn't an `.svg`, or is outside the `jamovi/` directory. The message names the menu group at fault. |
| The generic icon is shown | The name in `menuIcons` doesn't exactly match the `menuGroup`, jamovi is older than 28.21, or your plots are in the shared **Other plots** menu. |

