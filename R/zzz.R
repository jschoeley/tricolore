.onLoad <- function(libname, pkgname) {
  S7::methods_register()
  register_ternary_theme_elements()
}

.onAttach <- function(...) {
  packageStartupMessage('Please cite tricolore. See citation("tricolore").')
}

# Theme elements for the z axis of coord_ternary(). x and y use the standard
# axis elements.
register_ternary_theme_elements <- function() {
  register_theme_elements(
    tricolore.axis.text.z = element_text(),
    tricolore.axis.ticks.z = element_line(),
    tricolore.axis.line.z = element_line(),
    tricolore.axis.title.z = element_text(),
    tricolore.panel.grid.major.z = element_line(),
    element_tree = list(
      tricolore.axis.text.z = el_def("element_text", "axis.text"),
      tricolore.axis.ticks.z = el_def("element_line", "axis.ticks"),
      tricolore.axis.line.z = el_def("element_line", "axis.line"),
      tricolore.axis.title.z = el_def("element_text", "axis.title"),
      tricolore.panel.grid.major.z = el_def("element_line", "panel.grid.major")
    )
  )
}
