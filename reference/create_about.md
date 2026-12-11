# Create the about text for the app

This function is generally only called internally by
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md).

## Usage

``` r
create_about(
  dataset_name,
  date = format(Sys.Date(), "%d %b %Y"),
  citation = "",
  osf_link = "",
  contact = "",
  list_packages = TRUE,
  meta = FALSE,
  puniform = FALSE,
  robumeta = FALSE,
  slim = FALSE,
  weightr = FALSE,
  bit64 = FALSE
)
```

## Arguments

- dataset_name:

  Name of the dataset

- date:

  Date of the last update. Defaults to the current date.

- citation:

  Citation requested by the author. Defaults to an empty string.
  Inserted into About as HTML, so it can contain markup such as `<i>`;
  write `&amp;` and `&lt;` for a literal `&` or `<`.

- osf_link:

  Link to the OSF (or similar) project where data and materials are
  available. Defaults to an empty string. Inserted into About as a link
  (HTML).

- contact:

  Contact information, typically email. Defaults to an empty string.
  Inserted into About as HTML.

- list_packages:

  Should all packages used by the app be listed on the About page? If
  TRUE, it lists the packages used in the default configuration. To
  display different packages (e.g., because you added/removed models),
  pass a character vector with all packages to display.

- meta:

  Does author model code use meta? If so, the default list includes it.

- puniform:

  Does author model code use puniform directly? If so, the default list
  includes it.

- robumeta:

  Does author model code use robumeta directly? If so, the default list
  includes it.

- slim:

  Does the app run without the tidyverse (only metaUI's models)? If so,
  the default list leaves those packages out.

- weightr:

  Does author model code use weightr directly? If so, the default list
  includes it (as it does for any app that is not slim).

- bit64:

  Does the dataset contain
  [`bit64::integer64`](https://bit64.r-lib.org/reference/bit64-package.html)
  columns? If so, the default list includes bit64.

## Value

HTML code for the `About` panel of the Shiny app
