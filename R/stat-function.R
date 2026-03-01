#' @rdname Stat
#' @format NULL
#' @usage NULL
#' @export
StatFunction <- ggproto(
  "StatFunction", Stat,
  default_aes = aes(x = NULL, y = NULL), # mapping derived from fun

  compute_group = function(data, scales, fun, xlim = NULL, n = 101, args = list()) {
    browser()
    if (is.null(scales$x)) {
      range <- xlim %||% c(0, 1)
      xseq <- seq(range[1], range[2], length.out = n)
      x_trans <- xseq
    } else {
      range <- xlim %||% scales$x$dimension()
      xseq <- seq(range[1], range[2], length.out = n)

      if (scales$x$is_discrete()) {
        x_trans <- xseq
      } else {
        # For continuous scales, need to back transform from transformed range
        # to original values
        x_trans <- scales$x$get_transformation()$inverse(xseq)
      }
    }

    if (is_formula(fun)) fun <- as_function(fun)

    y_out <- inject(fun(x_trans, !!!args))
    if (!is.null(scales$y) && !scales$y$is_discrete()) {
      # For continuous scales, need to apply transform
      y_out <- scales$y$get_transformation()$transform(y_out)
    }

    data_frame0(x = xseq, y = y_out)
  }
)

#' @param fun Function to use. Either 1) an anonymous function in the base or
#'   rlang formula syntax (see [rlang::as_function()])
#'   or 2) a quoted or character name referencing a function; see examples. Must
#'   be vectorised.
#' @param n Number of points to interpolate along the x axis.
#' @param args List of additional arguments passed on to the function defined by `fun`.
#' @param xlim Optionally, specify the range of the function.
#' @eval rd_computed_vars(
#'   x = "`x` values along a grid.",
#'   y = "values of the function evaluated at corresponding `x`."
#' )
#' @seealso [rlang::as_function()]
#' @export
#' @rdname geom_function
stat_function <- make_constructor(
  StatFunction, geom = "function", fun = ,
  checks = exprs(
    mapping <- derive_mapping(mapping, fun, call_match()$fun),
    data <- ensure_nonempty_data(data))
)

# Convenience function used by `stat_function()` and
# `geom_function()` to create mappings for x and y based
# on the first argument of the fun and its name
derive_mapping <- function(mapping, fun, fun_name) {

  if (is.null(mapping)) mapping <- aes()

  if (is_formula(fun)) fun_name <- f_rhs(fun)

  if (is.null(mapping$x)) {
    fun <- as_function(fun)
    if (is_function(fun)) {
      # is function a primitive function?
      if(is.primitive(fun)) qu_x <- expr(after_scale(x)) # use default "x"
      else {
        formals <- setdiff(fn_fmls_names(fun), "...") # don't use ...
        if (length(formals) == 0) formals <- "x" # fall back to default
        qu_x <- expr(after_scale( !!sym(formals[1])))
      }
    }
    mapping$x <- qu_x
  }
  if (is.null(mapping$y)) {
    qu_y <- expr(after_scale( !!fun_name))
    mapping$y <- qu_y
  }
  print(mapping)
  mapping
}

# # Convenience function used by `stat_function()` and
# # `geom_function()` to convert empty input data into
# # non-empty input data and adding variables derived
# # from the function to any non-empty
# # input data if needed.
# ensure_mapping_data <- function(data, mapping) {
#   # check existing data for variable names
#
#   # mapped names
#   x_map <- mapping$x |> quo_get_expr() |> expr_text()
#   y_map <- mapping$y |> quo_get_expr() |> expr_text()
#
#   if (empty(data)) {
#     # set up the data, make sure that x and y are there, but don't
#     # inform any typing
#     data <- data_frame0(x = NA, y = NA, .group = 1, .size = 2)
#   }
#
#   if (is.null(data[[x_map]]) | all(is.na(data[[x_map]]))) data[[x_map]] <- seq(0,1, length.out = nrow(data))
#   if (is.null(data[[y_map]])) data[[y_map]] <- 1
#   data
# }

# Convenience function used by `stat_function()` and
# `geom_function()` to convert empty input data into
# non-empty input data without touching any non-empty
# input data that may have been provided.
ensure_nonempty_data <- function(data) {
  if (empty(data)) {
    data_frame0(group = 1, .size = 1)
  } else {
    data
  }
}
