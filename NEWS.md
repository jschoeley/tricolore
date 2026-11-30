# tricolore 2.0.0

## Breaking changes

* tricolore no longer depends on ggtern. Color keys are now regular ggplot2
  plots drawn with the new `coord_ternary()`, so you no longer need to load
  ggtern after ggplot2 for keys to render. Code that modified keys with
  ggtern-specific syntax needs updating:

  * `labs(L = , T = , R = )` becomes `labs(x = , y = , z = )`.
  * `tern.*` theme elements become their standard ggplot2 counterparts
    (`panel.background`, `axis.text.x`, `axis.ticks.y`, ...). The z axis uses
    the new `tricolore.axis.*.z` and `tricolore.panel.grid.major.z` elements.
    See `?coord_ternary` for the full list.

* tricolore now requires R >= 4.1 and ggplot2 >= 4.0.0.

* shiny moved from Imports to Suggests. `DemoTricolore()` asks you to install
  it if needed.

## New features

* `coord_ternary()` (and its ggproto class `CoordTernary`) is a new ternary
  coordinate system for ggplot2. Map the three shares of a composition to `x`,
  `y` and `z` and use any standard geom. It supports zooming with `limits`,
  axis breaks and labels via the usual `x` and `y` scales, `labs(z = )`,
  facets and theming via standard theme elements.

* `geom_ternary_intercept()` (and its ggproto class `GeomTernaryIntercept`)
  draws lines of constant share, e.g. to mark a centre composition.

## Minor improvements

* `Tricolore()` and `TricoloreSextant()` give clearer error messages for
  invalid arguments. `center` is now checked with a numerical tolerance, so
  compositions that sum to 1 up to floating point error are accepted.

* `Tricolore()` and `TricoloreSextant()` with `crop = TRUE` now clip the key
  exactly to the cropped triangle.

* `euro_basemap` was rebuilt without stray ggtern theme elements.

# tricolore 1.2.6

* establish compatibility with ggplot/ggtern 4.0.0

# tricolore 1.2.5

* re-export `euro_basemap.RData` to fix (@clementviolet, #24)

# tricolore 1.2.4

* establish compatibility with ggplot/ggtern 3.4.2
* update deprecated ggplot code
* update outdated crs spec in example data
* add Schöley (2021) reference to vignette

# tricolore 1.2.3

* add startup message and citation information
* establish compatibility with ggplot2 3.3.4/3.3.5 (@hhmacedo, #13)

# tricolore 1.2.2

* establish compatibility with ggplot/ggtern 3.3.0
* remove 'caption' labels from example plots as it causes rendering bug

# tricolore 1.2.1

* establish compatibility with ggplot/ggtern 3.2.0
* allow TricoloreDemo() to run as stand-alone shiny-app (i.e. on shinyapps server)

# tricolore 1.2.0

* allow for discrete re-centered scales
* add new discrete scales TricoloreSextant
* reorder Tricolore*() arguments
* rename Tricolore*() list output to `rgb` and `key`
* add new features to shiny app

# tricolore 1.1.1

* make TernaryLimits() internal

# tricolore 1.1.0

* change defaults
* make defaults dynamic
* remove alpha part from rgb codes

# tricolore 1.0.8

* add legend crop option
* update README
* add dependencies to travis recipe

# tricolore 1.0.7

* add dependencies to travis recipe

# tricolore 1.0.6

* provide example data as sf data frame
* use sf in the examples
* add choropleth maps with tricolore vignette featuring leaflets

# tricolore 1.0.5

* add option for percent-point difference labeling in ternary legend
* add tests

# tricolore 1.0.4

* establish compatibility with ggplot/ggtern 3.0.0

# tricolore 1.0.3

* Initial CRAN release
