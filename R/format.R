#' Format numbers the Czech way
#'
#' Decimal comma, a non-breaking space as the thousands separator and
#' optionally an explicit plus sign.
#'
#' @param x Numeric vector.
#' @param digits Number of decimal places.
#' @param sign Prefix positive numbers with `+`.
#' @return Character vector; `NA` stays `NA`.
#' @export
format_cz <- function(x, digits = 1, sign = FALSE) {
  out <- formatC(round(x, digits), format = "f", digits = digits,
                 decimal.mark = ",", big.mark = " ")
  out <- sub("^-(0,?0*)$", "\\1", out)
  if (sign) {
    positive <- !is.na(x) & round(x, digits) > 0
    out[positive] <- paste0("+", out[positive])
  }
  out[is.na(x)] <- NA_character_
  out
}
