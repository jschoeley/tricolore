# Tricolore() checks its arguments

    Code
      Tricolore(p1 = "V1", p2 = "V2", p3 = "V3")
    Condition
      Error in `Tricolore()`:
      ! `df` is absent but must be supplied.

---

    Code
      Tricolore(P, p1 = "V1", p3 = "V3")
    Condition
      Error in `Tricolore()`:
      ! `p2` is absent but must be supplied.

---

    Code
      Tricolore(P, p1 = "Foo1", p2 = "V2", p3 = "V3")
    Condition
      Error in `Tricolore()`:
      ! Can't find variable "Foo1" (`p1`) in `df`.

---

    Code
      Tricolore(as.matrix(P), "V1", "V2", "V3")
    Condition
      Error in `Tricolore()`:
      ! `df` must be a data frame, not a double matrix.

---

    Code
      Tricolore(P, p1 = 1, p2 = 2, p3 = 3)
    Condition
      Error in `Tricolore()`:
      ! `p1` must be a single string, not a number.

---

    Code
      Tricolore(transform(P, V2 = as.character(V2)), "V1", "V2", "V3")
    Condition
      Error in `Tricolore()`:
      ! Variable "V2" (`p2`) must be numeric.
      x It is a character vector.

---

    Code
      Tricolore(transform(P, V3 = -V3), "V1", "V2", "V3")
    Condition
      Error in `Tricolore()`:
      ! Variable "V3" (`p3`) must not contain negative values.

---

    Code
      Tricolore(P, "V1", "V2", "V3", breaks = 1.5)
    Condition
      Error in `Tricolore()`:
      ! `breaks` must be a whole number greater than 1, or `Inf`.

---

    Code
      Tricolore(P, "V1", "V2", "V3", hue = 2)
    Condition
      Error in `Tricolore()`:
      ! `hue` must be a number between 0 and 1.

---

    Code
      Tricolore(P, "V1", "V2", "V3", center = c(1, 1, 1))
    Condition
      Error in `Tricolore()`:
      ! `center` must be `NA` or a numeric vector of three positive values summing to 1.

---

    Code
      Tricolore(P, "V1", "V2", "V3", label_as = "x")
    Condition
      Error in `Tricolore()`:
      ! `label_as` must be "pct" or "pct_diff".

---

    Code
      TricoloreSextant(P, "V1", "V2", "V3", values = "red")
    Condition
      Error in `TricoloreSextant()`:
      ! `values` must be a character vector of 6 colors.

