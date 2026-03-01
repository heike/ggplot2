#' @rdname Stat
#' @format NULL
#' @usage NULL
#' @export
StatFunction <- ggproto(
  "StatFunction", Stat,
  default_aes = aes(x = NULL, y = NULL), # mapping derived from function fun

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
    data <- ensure_mapping_data(data, mapping))
)

# Convenience function used by `stat_function()` and
# `geom_function()` to create mappings for x and y based
# on the first argument of the fun and its name
derive_mapping <- function(mapping, fun, fun_name) {

  if (is.null(mapping)) mapping <- aes()
  if (is.null(mapping$x)) {
    if (is_function(fun)) {
      # is function a primitive function?
      if(is.primitive(fun)) qu_x <- expr(x) # use default "x"
      else qu_x <- expr( !!fn_fmls_syms(fun)[[1]])
    }
    if (is_formula(fun)) {
      qu_x <- expr(x) # use default "x"
    }
    mapping$x <- qu_x
  }
  if (is.null(mapping$y)) {
    if (is_formula(fun_name)) qu_y <- expr(y) # use default "y"
    qu_y <- expr( !!fun_name)
    mapping$y <- qu_y
  }
  mapping
}

# Convenience function used by `stat_function()` and
# `geom_function()` to convert empty input data into
# non-empty input data and adding variables derived
# from the function to any non-empty
# input data if needed.
ensure_mapping_data <- function(data, mapping) {
  # check existing data for variable names

  # mapped names
  x_map <- mapping$x |> quo_get_expr() |> expr_text()
  y_map <- mapping$y |> quo_get_expr() |> expr_text()

  if (empty(data)) {
    # set up the data
    # ensure default limits for x to be c(0,1)
    data <- data_frame0( x  = c(0,1), y = 1, .group = 1, .size = 2)
    names(data)[1:2] <- c( x_map, y_map)
    return(data)
  }

  if (is.null(data[[x_map]])) data[[x_map]] <- seq(0,1, length.out = nrow(data))
  if (is.null(data[[y_map]])) data[[y_map]] <- 1
  data
}

# # Convenience function used by `stat_function()` and
# # `geom_function()` to convert empty input data into
# # non-empty input data without touching any non-empty
# # input data that may have been provided.
# ensure_nonempty_data <- function(data) {
#   if (empty(data)) {
#     data_frame0(group = 1, .size = 1)
#   } else {
#     data
#   }
# }
