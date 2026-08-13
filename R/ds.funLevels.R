#' @title Returns levels of a factor variable with fun message
#' @description Retrieves the number of columns in a dataset and provides a motivational message
#' @param x a character string providing the name of the input data frame or matrix.
#' @param fun_message a character string with the motivational message
#' @param datasources a list of \code{\link[DSI]{DSConnection-class}} objects obtained after login.
#' If the \code{datasources} argument is not specified
#' the default set of connections will be used: see \code{\link[DSI]{datashield.connections_default}}.
#' @return \code{ds.funLevels} returns the levels prefixed by a fun message
#' @author Tim Cadman
#' @importFrom DSI datashield.aggregate datashield.connections_find
#' @examples
#' \dontrun{
#' ds.funLevels(
#'   df.name = "iris$Species",
#'   fun_message = "This is a fun message ,",
#'   dataources = conns
#' )
#' }
#' @export
ds.funLevels <- function(x = NULL, fun_message = NULL, datasources = NULL) {

  if (is.null(datasources)) {
    datasources <- DSI::datashield.connections_find()
  }

  .check_datasources(datasources)
  .check_args(x, fun_message)

  fun_message_no_spaces <- gsub(" ", "", fun_message)
  cally <- call("funLevelsDS", x, fun_message_no_spaces)
  fun_levels <- DSI::datashield.aggregate(datasources, cally)

  return(fun_levels)

}
