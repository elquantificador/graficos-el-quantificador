# House Style

This file is the enforceable visual specification for El Quantificador charts.

For Codex or any other agent:

- Follow this house style exactly.
- Do not introduce deviations, optical tweaks, or per-chart exceptions on your own.
- Only the user may authorize an exception.

## Canvas

- Standard export: `4 × 5 inches`
- Resolution: `300 dpi`
- Output format: `PNG`
- Pixel dimensions: `1200 × 1500`
- A script comment does not authorize another canvas size. Fit labels and flows within the standard canvas unless the user explicitly requests another size.

## Typography

- `plot.title`: `12.5 pt`, bold
- `plot.subtitle`: `9 pt`
- `plot.caption`: `6.5 pt`
- `axis.text`: `7.5 pt`
- `axis.title.x`: `7 pt`
- `axis.title.y`: `7 pt`
- Default `geom_text()` / `annotate("text")` size: `3`

## Lineheight

- `plot.title`: default ggplot lineheight unless explicitly overridden
- `plot.subtitle`: `1.1`
- `plot.caption`: `1.1`

## Text Alignment

- Title: left-aligned
- Subtitle: left-aligned
- Caption: left-aligned

## Margins

- Default plot margin: `margin(6, 36, 6, 16)`
- Top: `6`
- Right: `36`
- Bottom: `6`
- Left: `16`

## Colors

- Primary text: `grey20`
- Secondary text: `grey30`
- Axis line: `grey60`

### Data palette

New charts use the palette shared with the website's interactive charts. The
values live in `scripts/utils.R` (`HOUSE_*`) and in `THEME` of
`static/js/observable/observable-viz.js` in the `quantificador` repository,
whose `documentation/design-system.md` explains each rule in detail.

| Use | Constant | Values |
|---|---|---|
| One series | `HOUSE_PRIMARY` | `#146C94` |
| Several unordered series, in this order | `HOUSE_CATEGORICAL` | `#146C94`, `#D95F02`, `#7570B3`, `#1B9E77`, `#A8363D`, `#B8860B`, `#E7298A`, `#A6761D` |
| Context (other countries, the rest, no data) | `HOUSE_CONTEXT` | `#C5CDD5` |
| Ordered classes and maps, light to dark | `HOUSE_SEQUENTIAL` | `#E3EEF5`, `#B5D3E3`, `#7FB0CC`, `#3F86AD`, `#146C94`, `#0B4A66` |
| Scales with a center | `HOUSE_DIVERGING` | `#A8363D`, `#D99A9E`, `#EFEFEF`, `#8FB8CF`, `#146C94` |
| Fixed meaning | `HOUSE_FIXED_COLORS` | Hombre `#146C94`, Mujer `#D95F02`, Ecuador `#146C94` |

- A single series uses `HOUSE_PRIMARY`. Do not give each bar its own color.
- Ordered categories (quintiles, education levels, ranges) use
  `HOUSE_SEQUENTIAL`, not the categorical palette. Lines and bars skip its
  lightest step.
- Before and after of the same indicator: `#7FB0CC` before, `#146C94` after.
- More than 8 series: group the smallest as «Otros» in `HOUSE_CONTEXT`.
- Only the user may authorize other colors, for example when the article text
  names a color.
- Charts published before this palette keep their colors. Do not re-render an
  old chart only to change its colors.

## Line Breaking

Wrap to a fixed visual width anchored on the title width.

- Title wrap width: `38`
- Subtitle wrap width: `60`
- Caption wrap width: `83`

These widths correspond to the shared helpers in `scripts/utils.R`:

- `wrap_title_house()`
- `wrap_subtitle_house()`
- `wrap_caption_house()`

Rules:

- Use the house wrap helpers by default.
- Do not choose ad hoc wrap widths.
- Do not insert manual `\n` line breaks unless the user explicitly requests them.
- Subtitle and caption widths are derived from the title reference width and the house font sizes.

## Captions

Caption content order must be:

1. `Fuente:`
2. `Elaboración:`
3. `Nota:`

Rules:

- Pass the full raw caption as a single string.
- Wrap the full caption once using the house caption helper.
- Do not split captions into separately wrapped paragraphs.
- Keep caption size at `6.5 pt`.
- Name the source and reference period, then credit the author and El Quantificador.
- Use the note to explain the denominator, unfamiliar categories, and calculations behind the headline. Distinguish percentages of the total from percentages of a subgroup.
- Keep source-backed definitions accurate and concise; do not imply that an accounting loss is necessarily physical waste.

## Labels

- Default label size: `3`
- Applies to both `geom_text()` and `annotate("text")` unless the user decides otherwise
- In Sankeys, prefer labels inside broad flows. Thin flows may use adjacent labels in clear space. Do not enlarge the canvas to accommodate outside labels.
- When labels show percentages only, put the denominator in the caption. Do not show a second unit unless it helps the reader or the user requests it.

## Logo

- Default logo placement uses `add_logo()` from `scripts/utils.R`
- Fixed x-position: `x = 0.88`
- Fixed size: `width = 0.09`, `height = 0.09`
- Default y-position in the helper: `y = 0.28`, aligned with the x-axis zone
- Only `y` may vary by chart, and only when the user decides

## Minimum context

- The title may be the insight. The subtitle must say what is measured, where (Ecuador, unless the chart compares countries) and when.
- The `Fuente:` line writes the full name of each survey or registry on first mention, with the acronym in parentheses, and names the reference period. Write `INEC (Ecuador)` when the title does not name the country.
- Never leave a bare acronym (ENEMDU, ENIGHUR, ENSANUT, ENDI) as the only identification of a source.

## Editorial consistency

- Catalog titles, subtitles and descriptions should match the rendered chart and the publication copy.
- Do not leave markdown image syntax, inline links or social-media residue inside catalog descriptions.
- For recurring concepts such as quintiles, keep the explanatory note stable across related charts unless the user decides otherwise.

## Enforcement

- Use the shared utilities in `scripts/utils.R`.
- Keep all charts on the house typography, margins, wrap widths, and logo defaults.
- Do not introduce one-off typography changes, margin changes, or wrapping changes autonomously.
- If a chart appears to need an exception, stop and ask the user.

## Rendered review

Open the final PNG and inspect it both at full resolution and at normal reading width. Check that labels are readable, uncut, and clearly attached to their data; that the chart uses the available area; and that the caption and logo do not overlap. Re-render after a layout change. Successful script execution alone is not visual approval.
