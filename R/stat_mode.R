#' Auxiliary Internal Functions
#' 
#' @rdname n_elecfuns
#' @param x Numeric vector
#'
#' @return Statistical mode
#'
stat_mode <- function(x) {
  unique(x)[which.max(table(x))]
}
