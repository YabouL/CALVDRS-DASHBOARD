#' @importFrom systemfonts register_font
#' @export
install_calibri <- function() {
  register_font(
    "Calibri",
    system.file("font", "calibri.ttf", package = "cdphcalvdrs")
  )
}
