# Choose a generated app's design

Create settings for
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
or
[`design_app()`](https://lukaswallrich.github.io/metaUI/reference/design_app.md).
For `accent`, you can pass one of the curated preset names (`"forest"`,
`"teal"`, `"blue"`, `"navy"`, `"plum"`, `"burgundy"`, `"terracotta"`, or
`"slate"`), an opaque six- or three-digit hex colour (such as
`"#69429A"` or `"#257"`), or any named R colour from
[`grDevices::colors()`](https://rdrr.io/r/grDevices/colors.html) (such
as `"steelblue4"` or `"firebrick"`). `background`, `surface` and `text`
accept opaque hex colours or named R colours.

## Usage

``` r
app_design(
  accent = "#1D5C48",
  background = "#FFFFFF",
  surface = "#FFFFFF",
  text = "#1A2530",
  font = "source",
  text_size = 16,
  spacing = "comfortable",
  radius = 3
)
```

## Arguments

- accent:

  Main colour for actions, links and primary estimates: a preset name
  (`"forest"`, `"teal"`, `"blue"`, `"navy"`, `"plum"`, `"burgundy"`,
  `"terracotta"`, `"slate"`), hex colour (`"#RRGGBB"` or `"#RGB"`), or R
  colour name.

- background:

  Page background colour (hex or R colour name).

- surface:

  Panel background colour (hex or R colour name).

- text:

  Main text colour (hex or R colour name).

- font:

  One of the curated bundled pairings (`"source"`, `"sans"`,
  `"editorial"`) or device fonts (`"system"`, `"arial"`, `"verdana"`,
  `"georgia"`).

- text_size:

  Base interface text size in pixels, from 14 to 20.

- spacing:

  `comfortable` or `compact`.

- radius:

  Corner radius of buttons and fields in pixels, from 0 to 16.

## Value

A named list of validated design settings with normalised uppercase
six-digit hex colours.

## Details

Text and accent colours must have at least 4.5:1 WCAG contrast against
the page, panels and derived tints. When a colour falls short,
`app_design()` stops and suggests the nearest accessible shade of the
same hue. When the default light canvas (`background = "#FFFFFF"`,
`surface = "#FFFFFF"`, `text = "#1A2530"`) is kept, generated apps also
derive a matching WCAG-accessible dark-mode colour ramp so automatic
dark mode continues to work in both the interface and plots.

The three curated typography choices (`"source"`, `"sans"`, and
`"editorial"`) use the open-licensed Source Sans 3 and Source Serif 4
fonts that ship inside each app, keeping controls and numeric tables
compact on phones. The device fonts (`"system"`, `"arial"`, `"verdana"`,
`"georgia"`) come from each visitor's device, use fallbacks and may be
substituted on other platforms.

## Examples

``` r
design <- app_design(accent = "burgundy", font = "georgia", radius = 4)
# Shortcut for changing only the main colour:
# generate_shiny(dataset, "My analysis", design = "plum")
# generate_shiny(dataset, "My analysis", design = "steelblue4")
```
