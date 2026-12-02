# Shared style helpers used by the plotting and overview modules.

# Point shape choices (R `pch` codes 0-25) for shape pickers.
stk_point_shape_choices <- function() {
  c(
    "0: Square open" = 0,
    "1: Circle open" = 1,
    "2: Triangle up open" = 2,
    "3: Plus" = 3,
    "4: Cross" = 4,
    "5: Diamond open" = 5,
    "6: Triangle down open" = 6,
    "7: Square cross" = 7,
    "8: Star" = 8,
    "9: Diamond plus" = 9,
    "10: Circle plus" = 10,
    "11: Triangles up/down" = 11,
    "12: Square plus" = 12,
    "13: Circle cross" = 13,
    "14: Triangle square" = 14,
    "15: Square filled" = 15,
    "16: Circle solid" = 16,
    "17: Triangle up solid" = 17,
    "18: Diamond solid" = 18,
    "19: Circle solid (small)" = 19,
    "20: Circle dot" = 20,
    "21: Circle filled" = 21,
    "22: Square filled" = 22,
    "23: Diamond filled" = 23,
    "24: Triangle up filled" = 24,
    "25: Triangle down filled" = 25
  )
}

# One colour per group, keyed by group label. Colours picked by the user win;
# groups without a picked colour fall back to the default hue palette.
stk_group_colours <- function(groups, picked = NULL) {
  groups <- as.character(groups)
  palette <- tryCatch(
    scales::hue_pal()(length(groups)),
    error = function(e) rep("#1f77b4", length(groups))
  )
  colours <- stats::setNames(palette, groups)
  if (!is.null(picked)) {
    keep <- intersect(names(picked)[!is.na(picked) & nzchar(picked)], groups)
    colours[keep] <- picked[keep]
  }
  colours
}
