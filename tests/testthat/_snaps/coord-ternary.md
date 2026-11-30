# invalid compositions are removed with a warning

    Code
      out <- ternary_positions(p)
    Condition
      Warning:
      Removed 3 rows with invalid compositions.
      i Shares must be finite, non-negative, and sum to more than zero.

# coord_ternary() checks its arguments

    Code
      coord_ternary(limits = c(0.1, 0.2))
    Condition
      Error in `coord_ternary()`:
      ! `limits` must be `NULL` or a numeric vector of length 3.

---

    Code
      coord_ternary(limits = c(0.5, 0.5, 0.1))
    Condition
      Error in `coord_ternary()`:
      ! `limits` must be non-negative and sum to less than 1.
      x The limits sum to 1.1.

---

    Code
      coord_ternary(z_breaks = "a")
    Condition
      Error in `coord_ternary()`:
      ! `z_breaks` must be a numeric vector, `NULL` or a waiver.

---

    Code
      coord_ternary(clip = "maybe")
    Condition
      Error in `coord_ternary()`:
      ! `clip` must be one of "off" or "on", not "maybe".

---

    Code
      ggplot2::ggplot_build(p)
    Condition
      Error:
      ! `coord_ternary()` requires continuous x and y.

